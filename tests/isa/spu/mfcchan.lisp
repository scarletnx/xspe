;;;; mfcchan.lisp - MFC channel and atomic command semantics: SPU_EVENT_TG,
;;;; immediate atomics outside the tag queue, eieio/sync barrier queuing,
;;;; SPU_EVENT_LR on lost reservations, and putlluc reservation clear.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.spu)

(defun mfcchan-check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S want ~S" label got want)))

(defun mfcchan-seed-list (cpu ea0 ea1)
  (ls-write 32 #x2000 (logior #x80000000 16))
  (ls-write 32 #x2004 ea0)
  (ls-write 32 #x2008 16)
  (ls-write 32 #x200C ea1))

;;; 1. SPU_EVENT_TG: tag-status update request gating and immediate satisfaction [CBEARCH 9.2]
(mem-write 128 #x50000 #x11111111111111111111111111111111)
(mem-write 128 #x50010 #x22222222222222222222222222222222)
(mem-write 128 #x60000 #xAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA)

;; 1a. WrTagUpdate on already-idle tags immediately raises SPU_EVENT_TG (no rdch 0 deadlock)
(let ((cpu (run-spu
            '((il 1 1) (wrch 1 1)                 ; event mask = TG
              (il 2 8) (wrch 22 2)                ; tag mask = tag 3
              (il 3 2) (wrch 23 3)                ; WrTagUpdate = ALL (idle)
              (rchcnt 20 0) (rdch 21 0) (wrch 2 21) (rdch 22 24)
              (stop #x51)))))
  (mfcchan-check "wrtagupdate on idle tags raises SPU_EVENT_TG"
                 (list (spu-status cpu) (spu-stop-code cpu)
                       (ldb (byte 32 96) (aref (spu-gpr cpu) 20))
                       (ldb (byte 32 96) (aref (spu-gpr cpu) 21))
                       (ldb (byte 32 96) (aref (spu-gpr cpu) 22)))
                 (list +spu-stopped+ #x51 1 1 8)))

;; 1b. DMA completion without a pending WrTagUpdate does not raise SPU_EVENT_TG
(let ((cpu (run-spu
            '((il 1 1) (wrch 1 1)                 ; event mask = TG
              (il 2 8) (wrch 22 2)                ; tag mask = tag 3 (no WrTagUpdate)
              (ila 4 #x3000) (wrch 16 4) (ilhu 5 5) (wrch 18 5)
              (il 6 16) (wrch 19 6) (il 7 3) (wrch 20 7)
              (il 8 #x40) (wrch 21 8)             ; get tag 3
              (rchcnt 20 0) (rchcnt 21 24)
              (stop #x52)))))
  (mfcchan-check "DMA completion without WrTagUpdate does not raise SPU_EVENT_TG"
                 (list (ldb (byte 32 96) (aref (spu-gpr cpu) 20))
                       (ldb (byte 32 96) (aref (spu-gpr cpu) 21)))
                 (list 0 0)))

;; 1c. WrTagUpdate ALL waits until every masked tag completes; ANY fires on partial completion
(let ((cpu (make-spu)))
  (mfcchan-seed-list cpu #x50000 #x50010)
  (run-spu
   '((il 1 1) (wrch 1 1)                          ; event mask = TG
     (ila 2 #x3000) (wrch 16 2) (ila 3 #x2000) (wrch 18 3)
     (il 4 16) (wrch 19 4) (il 5 5) (wrch 20 5)
     (il 6 #x44) (wrch 21 6)                      ; stalled getl tag 5
     (il 7 #x60) (wrch 22 7)                      ; tag mask = {5, 6}
     (il 8 2) (wrch 23 8)                         ; WrTagUpdate = ALL
     (ila 2 #x3100) (wrch 16 2) (ilhu 3 6) (wrch 18 3)
     (il 4 16) (wrch 19 4) (il 5 6) (wrch 20 5)
     (il 6 #x40) (wrch 21 6)                      ; get tag 6 completes while 5 stalled
     (rchcnt 20 0) (rchcnt 21 24)                 ; neither TG nor RdTagStat ready
     (il 5 5) (wrch 26 5)                         ; ack stall on tag 5 -> completes
     (rchcnt 22 0) (rdch 23 0) (wrch 2 23) (rdch 24 24)
     (stop #x53))
   :cpu cpu)
  (mfcchan-check "WrTagUpdate ALL gates SPU_EVENT_TG until stalled tag completes"
                 (list (ldb (byte 32 96) (aref (spu-gpr cpu) 20))
                       (ldb (byte 32 96) (aref (spu-gpr cpu) 21))
                       (ldb (byte 32 96) (aref (spu-gpr cpu) 22))
                       (ldb (byte 32 96) (aref (spu-gpr cpu) 23))
                       (ldb (byte 32 96) (aref (spu-gpr cpu) 24)))
                 (list 0 0 1 1 #x60)))

;; 1d. WrTagUpdate ANY raises SPU_EVENT_TG once tag 6 completes while tag 5 stays stalled
(let ((cpu (make-spu)))
  (mfcchan-seed-list cpu #x50000 #x50010)
  (run-spu
   '((il 1 1) (wrch 1 1)
     (ila 2 #x3000) (wrch 16 2) (ila 3 #x2000) (wrch 18 3)
     (il 4 16) (wrch 19 4) (il 5 5) (wrch 20 5)
     (il 6 #x44) (wrch 21 6)
     (il 7 #x60) (wrch 22 7)
     (il 8 1) (wrch 23 8)                         ; WrTagUpdate = ANY (tag 6 idle -> ready)
     (rchcnt 20 0) (rdch 21 0) (wrch 2 21) (rdch 22 24)
     (stop #x54))
   :cpu cpu)
  (mfcchan-check "WrTagUpdate ANY raises SPU_EVENT_TG when one masked tag is idle"
                 (list (ldb (byte 32 96) (aref (spu-gpr cpu) 20))
                       (ldb (byte 32 96) (aref (spu-gpr cpu) 21))
                       (ldb (byte 32 96) (aref (spu-gpr cpu) 22)))
                 (list 1 1 #x40)))

;;; 2. Immediate atomic commands bypass the tag queue; eieio/sync block behind stalled lists [CBEARCH 7.5.1, CBEHB 20.1.4]
(mem-write 32 #x70000 #xCAFEBABE)
(let ((cpu (make-spu)))
  (mfcchan-seed-list cpu #x50000 #x50010)
  (run-spu
   '((ila 2 #x3000) (wrch 16 2) (ila 3 #x2000) (wrch 18 3)
     (il 4 16) (wrch 19 4) (il 5 5) (wrch 20 5)
     (il 6 #x44) (wrch 21 6)                      ; stalled getl on tag 5
     ;; Issue GETLLAR with MFC_TagID still 5: must execute immediately outside the queue
     (ila 2 #x4000) (wrch 16 2) (ilhu 3 7) (wrch 18 3)
     (il 6 #xD0) (wrch 21 6)
     (rdch 20 27)                                 ; atomic status = 4
     (lqa 21 #x4000)
     (rchcnt 22 21)                               ; queue room still 15 (only stalled list queued)
     ;; PUTLLC also executes immediately behind the stalled list
     (il 6 #xB4) (wrch 21 6) (rdch 23 27)         ; atomic status = 0
     (stop #x61))
   :cpu cpu)
  (mfcchan-check "immediate atomics bypass stalled list on same MFC_TagID"
                 (list (spu-stop-code cpu)
                       (ldb (byte 32 96) (aref (spu-gpr cpu) 20))
                       (ldb (byte 32 96) (aref (spu-gpr cpu) 21))
                       (ldb (byte 32 96) (aref (spu-gpr cpu) 22))
                       (ldb (byte 32 96) (aref (spu-gpr cpu) 23)))
                 (list #x61 4 #xCAFEBABE 15 0)))

;; Immediate atomic executes even when the 16-entry DMA command queue is full
(let ((cpu (make-spu)))
  (setf (spu-mfc-qcount cpu) 16 (spu-status cpu) +spu-running+)
  (spu-chan-write cpu +mfc-lsa+ #x4000)
  (spu-chan-write cpu +mfc-eal+ #x70000)
  (spu-chan-write cpu +mfc-cmd+ +mfc-getllar+)
  (mfcchan-check "immediate getllar succeeds when DMA queue is full"
                 (list (spu-status cpu) (spu-mfc-qcount cpu) (spu-mfc-atomic-count cpu) (spu-mfc-atomic-stat cpu))
                 (list +spu-running+ 16 1 +mfc-getllar-success+)))

;; mfc-eieio (#xC8) and mfc-sync (#xCC) hold later commands behind a stalled list
(dolist (pair (list (cons "mfc-eieio" #xC8) (cons "mfc-sync" #xCC)))
  (let ((cpu (make-spu)))
    (mfcchan-seed-list cpu #x50000 #x50010)
    (run-spu
     `((ila 2 #x3000) (wrch 16 2) (ila 3 #x2000) (wrch 18 3)
       (il 4 16) (wrch 19 4) (il 5 5) (wrch 20 5)
       (il 6 #x44) (wrch 21 6)                    ; stalled getl tag 5
       (il 5 7) (wrch 20 5) (il 6 ,(cdr pair)) (wrch 21 6)
       (ila 2 #x3100) (wrch 16 2) (ilhu 3 6) (wrch 18 3)
       (il 4 16) (wrch 19 4) (il 5 6) (wrch 20 5)
       (il 6 #x40) (wrch 21 6)                    ; get tag 6 must wait behind barrier
       (lqa 25 #x3100)
       (il 5 5) (wrch 26 5)                       ; ack stall -> barrier and tag 6 drain
       (lqa 26 #x3100)
       (stop #x62))
     :cpu cpu)
    (mfcchan-check (format nil "~A holds later tags behind stalled list until ack" (car pair))
                   (list (ldb (byte 32 96) (aref (spu-gpr cpu) 25))
                         (ldb (byte 32 96) (aref (spu-gpr cpu) 26))
                         (spu-mfc-qcount cpu))
                   (list 0 #xAAAAAAAA 0))))

;;; 3. SPU_EVENT_LR: raised on lost reservation before putllc and mid-slice in spu-events [CBEARCH 9.2]
(mem-write 32 #x80000 #x11111111)
(let ((cpu (make-spu)))
  (setf (spu-event-mask cpu) +spu-event-lr+)
  (spu-chan-write cpu +mfc-lsa+ #x4000)
  (spu-chan-write cpu +mfc-eal+ #x80000)
  (spu-chan-write cpu +mfc-cmd+ +mfc-getllar+)
  (spu-rdch cpu +mfc-rdatomicstat+)
  (mem-write 32 #x80000 #x22222222)               ; external store breaks reservation
  (spu-chan-write cpu +mfc-cmd+ +mfc-putllc+)
  (let ((stat (spu-rdch cpu +mfc-rdatomicstat+))
        (cnt (spu-chcnt cpu +spu-rdeventstat+))
        (ev (spu-rdch cpu +spu-rdeventstat+)))
    (mfcchan-check "failed putllc after external store preserves SPU_EVENT_LR"
                   (list stat cnt ev (spu-llr-valid cpu))
                   (list +mfc-putllc-failure+ 1 +spu-event-lr+ 0))))

(let ((cpu (make-spu)))
  (setf (spu-event-mask cpu) +spu-event-lr+)
  (spu-chan-write cpu +mfc-lsa+ #x4000)
  (spu-chan-write cpu +mfc-eal+ #x80000)
  (spu-chan-write cpu +mfc-cmd+ +mfc-getllar+)
  (spu-rdch cpu +mfc-rdatomicstat+)
  (mem-write 32 #x80000 #x33333333)
  (mfcchan-check "spu-events detects lost reservation mid-slice"
                 (list (spu-chcnt cpu +spu-rdeventstat+) (spu-rdch cpu +spu-rdeventstat+) (spu-llr-valid cpu))
                 (list 1 +spu-event-lr+ 0)))

;; Negative guard: putllc without reservation or with mismatched EA (intact reservation) raises no LR
(let ((cpu (make-spu)))
  (setf (spu-event-mask cpu) +spu-event-lr+)
  (spu-chan-write cpu +mfc-lsa+ #x4000)
  (spu-chan-write cpu +mfc-eal+ #x80000)
  (spu-chan-write cpu +mfc-cmd+ +mfc-putllc+)
  (let ((s1 (spu-rdch cpu +mfc-rdatomicstat+)) (e1 (spu-event-stat cpu)))
    (spu-chan-write cpu +mfc-cmd+ +mfc-getllar+)
    (spu-rdch cpu +mfc-rdatomicstat+)
    (spu-chan-write cpu +mfc-eal+ #x80100)
    (spu-chan-write cpu +mfc-cmd+ +mfc-putllc+)
    (let ((s2 (spu-rdch cpu +mfc-rdatomicstat+)) (e2 (spu-event-stat cpu)))
      (mfcchan-check "putllc without lost reservation raises no spurious SPU_EVENT_LR"
                     (list s1 e1 s2 e2 (spu-llr-valid cpu))
                     (list +mfc-putllc-failure+ 0 +mfc-putllc-failure+ 0 0)))))

;;; 4. mfc-list 15-bit LTS 16384 [CBEARCH 7.4] and putlluc unconditional reservation clear [CBEARCH 7.5.1]
(let ((cpu (make-spu)))
  (mem-write 32 #x90000 #x55AA1234)
  (mem-write 32 #x93FFC #x778899AA)
  (ls-write 32 #x2000 16384)
  (ls-write 32 #x2004 #x90000)
  (mfc-execute cpu +mfc-getl+ 0 8 #x10000 #x2000 0)
  (mfcchan-check "mfc-list transfers 16384-byte element (15-bit LTS)"
                 (list (spu-mfc-error cpu) (ls-read 32 #x10000) (ls-read 32 #x13FFC))
                 (list 0 #x55AA1234 #x778899AA)))

(let ((cpu (make-spu)))
  (setf (spu-event-mask cpu) +spu-event-lr+)
  (spu-chan-write cpu +mfc-lsa+ #x4000)
  (spu-chan-write cpu +mfc-eal+ #x80000)
  (spu-chan-write cpu +mfc-cmd+ +mfc-getllar+)
  (spu-rdch cpu +mfc-rdatomicstat+)
  (spu-chan-write cpu +mfc-eal+ #x80100)
  (spu-chan-write cpu +mfc-cmd+ +mfc-putlluc+)
  (let ((st-uc (spu-rdch cpu +mfc-rdatomicstat+))
        (valid-after (spu-llr-valid cpu))
        (ev-after (spu-event-stat cpu)))
    (spu-chan-write cpu +mfc-eal+ #x80000)
    (spu-chan-write cpu +mfc-cmd+ +mfc-putllc+)
    (let ((st-c (spu-rdch cpu +mfc-rdatomicstat+)))
      (mfcchan-check "putlluc unconditionally clears lock-line reservation"
                     (list st-uc valid-after ev-after st-c)
                     (list +mfc-putlluc-success+ 0 0 +mfc-putllc-failure+)))))
