;;;; dgdisk.lisp - Data General Nova / Eclipse DKP, DKC, DP disk & MTA magtape controllers.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Modelled from [SIMH] (NOVA/nova_dkp.c, nova_dsk.c, nova_mta.c) and Data
;;;; General 4046/4231/6060/4019/4030 Technical References *(unverified:
;;;; bit layouts checked from memory and SIMH conventions)*.
;;;;
;;;; Nova/Eclipse I/O model:
;;;;   - Three register pairs (A, B, C) accessed via DIA/DOA/DIB/DOB/DIC/DOC
;;;;   - Four pulse modifiers: N (none), S (Start: Busy=1, Done=0),
;;;;     C (Clear: Busy=0, Done=0), P (Pulse: seek / auxiliary command)
;;;;   - Data Channel (DMA) transfers 16-bit words to/from guest physical
;;;;     memory via DEV-DMA-READ8/WRITE8 (when dma-en is set) or internal buffer.

(in-package :dev.storage.dgdisk)

;; Controller models
(defconstant +dgdisk-dkp+ 0)            ; 4046 / 4231 / 6060 / 6061 Zebra moving-head
(defconstant +dgdisk-dkc+ 1)            ; 4019 fixed-head
(defconstant +dgdisk-dp+ 2)             ; 4047 Diablo moving-head
(defconstant +dgdisk-mta+ 3)            ; 4030 / 6021 magnetic tape

;; Nova / Eclipse PIO opcodes
(defconstant +dg-io-nio+ 0)
(defconstant +dg-io-dia+ 1)
(defconstant +dg-io-doa+ 2)
(defconstant +dg-io-dib+ 3)
(defconstant +dg-io-dob+ 4)
(defconstant +dg-io-dic+ 5)
(defconstant +dg-io-doc+ 6)

;; Pulse modifiers
(defconstant +dg-pulse-n+ 0)            ; None
(defconstant +dg-pulse-s+ 1)            ; Start
(defconstant +dg-pulse-c+ 2)            ; Clear
(defconstant +dg-pulse-p+ 3)            ; Pulse

;; DKP commands (bits 9:8 of DOA in DG MSB-0 = bits 7:6 LSB-0 or high bits)
(defconstant +dkp-cmd-read+ 0)
(defconstant +dkp-cmd-write+ 1)
(defconstant +dkp-cmd-seek+ 2)
(defconstant +dkp-cmd-recal+ 3)

;; MTA commands (bits 5:3 of DOA)
(defconstant +mta-cmd-read+ 0)
(defconstant +mta-cmd-rewind+ 1)
(defconstant +mta-cmd-write+ 2)
(defconstant +mta-cmd-wtm+ 3)
(defconstant +mta-cmd-fsr+ 4)
(defconstant +mta-cmd-bsr+ 5)
(defconstant +mta-cmd-erase+ 6)

(defconstant +dg-sec-words+ 256)        ; 256 x 16-bit words per sector (512 bytes)
(defconstant +dg-disk-slots+ 32)        ; 32 sectors staging = 8192 words
(defconstant +dg-tape-cap+ 4096)        ; 4096 x 16-bit tape words
(defconstant +dg-tape-tm+ #xFFFF)
(defconstant +dg-tape-hdr+ #xFFFE)

(defmacro dg-arr (type n init)
  `(make-array ,n :element-type ',type :initial-element ,init))

(defstruct (dgdisk (:include dev))
  ;; Declared 16-bit register backing slots
  (mode 0 :type u16)                    ; 0=DKP, 1=DKC, 2=DP, 3=MTA
  (reg-a 0 :type u16)                   ; DOA / command / unit
  (reg-b 0 :type u16)                   ; DOB / DMA memory address
  (reg-c 0 :type u16)                   ; DOC / cylinder / sector / word-count
  (ctrl 1 :type u16)                    ; bit 0: DMA enable, bit 1: int-disable
  (buf-idx 0 :type u16)
  ;; Nova/Eclipse Busy / Done / IRQ flags
  (busy 0 :type u8)
  (done 0 :type u8)
  (int-dis 0 :type u8)
  ;; Disk geometry & status
  (unit 0 :type u8)
  (cyl 0 :type u16)
  (surf 0 :type u16)
  (sect 0 :type u16)
  (max-cyl 203 :type u16)
  (max-surf 2 :type u16)
  (max-sect 12 :type u16)
  (status #x8000 :type u16)             ; bit 15 ready, bit 14 seek-done, bits 3:0 error
  (delay 0 :type u32)
  ;; Tape state (MTA)
  (tape-pos 0 :type u32)
  (tape-len 0 :type u32)
  (tape-eof 0 :type u8)
  (tape-err 0 :type u8)
  (tape-wl 0 :type u8)
  ;; Disk staging buffer (32 sectors x 256 words = 8192 words) + sector window
  (disk-mem (dg-arr u16 8192 0) :type (simple-array u16 (8192)))
  (sec-buf (dg-arr u16 256 0) :type (simple-array u16 (256)))
  ;; Tape staging storage (4096 x u16)
  (tape-mem (dg-arr u16 4096 0) :type (simple-array u16 (4096))))

(defun dg-update-irq (d)
  (declare (type dgdisk d))
  (setf (dev-irq d) (if (and (/= (dgdisk-done d) 0) (= (dgdisk-int-dis d) 0)) 1 0))
  nil)

(defun dg-dma-r16 (pa)
  "Read 16-bit big-endian Nova word at byte address PA*2."
  (declare (type u32 pa))
  (let ((ba (ash (logand pa #x7FFF) 1)))
    (declare (type u64 ba))
    (logior (ash (dev-dma-read8 ba) 8) (dev-dma-read8 (+ ba 1)))))

(defun dg-dma-w16 (pa w)
  "Write 16-bit big-endian Nova word W to byte address PA*2."
  (declare (type u32 pa w))
  (let ((ba (ash (logand pa #x7FFF) 1)))
    (declare (type u64 ba))
    (dev-dma-write8 ba (wrap 8 (ash w -8)))
    (dev-dma-write8 (+ ba 1) (wrap 8 w)))
  nil)

(defun dg-disk-slot (d)
  (declare (type dgdisk d))
  (let ((lba (+ (* (+ (* (dgdisk-cyl d) (max 1 (dgdisk-max-surf d))) (dgdisk-surf d))
                   (max 1 (dgdisk-max-sect d)))
                (dgdisk-sect d))))
    (declare (type u32 lba))
    (logand lba (- +dg-disk-slots+ 1))))

(defun dg-exec-disk (d write-p)
  "Transfer one 256-word sector between DISK-MEM and SEC-BUF (and DMA if enabled)."
  (declare (type dgdisk d) (type u32 write-p))
  (let ((base (* (dg-disk-slot d) +dg-sec-words+))
        (ma (dgdisk-reg-b d))
        (dma (logbitp 0 (dgdisk-ctrl d))))
    (declare (type u32 base ma))
    (if (= write-p 0)
        (dotimes (i +dg-sec-words+)
          (let ((w (aref (dgdisk-disk-mem d) (+ base i))))
            (declare (type u32 w))
            (setf (aref (dgdisk-sec-buf d) i) (wrap 16 w))
            (when dma (dg-dma-w16 (logand (+ ma i) #x7FFF) w))))
        (dotimes (i +dg-sec-words+)
          (let ((w (if dma (dg-dma-r16 (logand (+ ma i) #x7FFF)) (aref (dgdisk-sec-buf d) i))))
            (declare (type u32 w))
            (setf (aref (dgdisk-sec-buf d) i) (wrap 16 w)
                  (aref (dgdisk-disk-mem d) (+ base i)) (wrap 16 w)))))
    (setf (dgdisk-reg-b d) (wrap 16 (logand (+ ma +dg-sec-words+) #x7FFF))
          (dgdisk-sect d) (wrap 16 (mod (+ (dgdisk-sect d) 1) (max 1 (dgdisk-max-sect d))))
          (dgdisk-status d) #xC000       ; ready + seek-done, no error
          (dgdisk-busy d) 0
          (dgdisk-done d) 1)
    (dg-update-irq d))
  nil)

(defun dg-exec-mta (d)
  "Execute MTA 4030 magnetic tape command encoded in REG-A/REG-B/REG-C."
  (declare (type dgdisk d))
  (let* ((cmd (logand (ash (dgdisk-reg-a d) -3) #x07))
         (dma (logbitp 0 (dgdisk-ctrl d)))
         (ma (dgdisk-reg-b d))
         ;; Word count is 2's complement negative in REG-C (0 -> 256 words cap)
         (wc-raw (wrap 16 (- 0 (dgdisk-reg-c d))))
         (wc (min (if (= wc-raw 0) 256 wc-raw) 256)))
    (declare (type u32 cmd ma wc-raw wc))
    (setf (dgdisk-tape-eof d) 0 (dgdisk-tape-err d) 0)
    (cond
      ((= cmd +mta-cmd-rewind+)
       (setf (dgdisk-tape-pos d) 0))
      ((= cmd +mta-cmd-read+)
       (let ((pos (dgdisk-tape-pos d))
             (tlen (dgdisk-tape-len d)))
         (declare (type u32 pos tlen))
         (cond
           ((>= pos tlen) (setf (dgdisk-tape-eof d) 1))
           ((= (aref (dgdisk-tape-mem d) pos) +dg-tape-tm+)
            (setf (dgdisk-tape-pos d) (+ pos 1) (dgdisk-tape-eof d) 1))
           ((and (= (aref (dgdisk-tape-mem d) pos) +dg-tape-hdr+) (< (+ pos 1) tlen))
            (let* ((rlen (aref (dgdisk-tape-mem d) (+ pos 1)))
                   (take (min rlen wc)))
              (declare (type u32 rlen take))
              (dotimes (i take)
                (when (< (+ pos 2 i) tlen)
                  (let ((w (aref (dgdisk-tape-mem d) (+ pos 2 i))))
                    (declare (type u32 w))
                    (setf (aref (dgdisk-sec-buf d) i) (wrap 16 w))
                    (when dma (dg-dma-w16 (logand (+ ma i) #x7FFF) w)))))
              (setf (dgdisk-reg-b d) (wrap 16 (logand (+ ma take) #x7FFF))
                    (dgdisk-reg-c d) (wrap 16 (+ (dgdisk-reg-c d) take))
                    (dgdisk-tape-pos d) (min tlen (+ pos 2 rlen 1)))))
           (t (setf (dgdisk-tape-err d) 1)))))
      ((= cmd +mta-cmd-write+)
       (let ((pos (dgdisk-tape-pos d)))
         (declare (type u32 pos))
         (if (or (/= (dgdisk-tape-wl d) 0) (> (+ pos 3 wc) +dg-tape-cap+))
             (setf (dgdisk-tape-err d) 1)
             (progn
               (setf (aref (dgdisk-tape-mem d) pos) +dg-tape-hdr+
                     (aref (dgdisk-tape-mem d) (+ pos 1)) (wrap 16 wc))
               (dotimes (i wc)
                 (let ((w (if dma (dg-dma-r16 (logand (+ ma i) #x7FFF)) (aref (dgdisk-sec-buf d) i))))
                   (declare (type u32 w))
                   (setf (aref (dgdisk-sec-buf d) i) (wrap 16 w)
                         (aref (dgdisk-tape-mem d) (+ pos 2 i)) (wrap 16 w))))
               (setf (aref (dgdisk-tape-mem d) (+ pos 2 wc)) (wrap 16 wc)
                     (dgdisk-tape-pos d) (+ pos 3 wc)
                     (dgdisk-tape-len d) (+ pos 3 wc)
                     (dgdisk-reg-b d) (wrap 16 (logand (+ ma wc) #x7FFF))
                     (dgdisk-reg-c d) 0)))))
      ((= cmd +mta-cmd-wtm+)
       (let ((pos (dgdisk-tape-pos d)))
         (declare (type u32 pos))
         (when (and (= (dgdisk-tape-wl d) 0) (< pos +dg-tape-cap+))
           (setf (aref (dgdisk-tape-mem d) pos) +dg-tape-tm+
                 (dgdisk-tape-pos d) (+ pos 1)
                 (dgdisk-tape-len d) (+ pos 1)
                 (dgdisk-tape-eof d) 1))))
      ((= cmd +mta-cmd-fsr+)
       (let ((pos (dgdisk-tape-pos d))
             (tlen (dgdisk-tape-len d)))
         (declare (type u32 pos tlen))
         (cond
           ((>= pos tlen) (setf (dgdisk-tape-eof d) 1))
           ((= (aref (dgdisk-tape-mem d) pos) +dg-tape-tm+)
            (setf (dgdisk-tape-pos d) (+ pos 1) (dgdisk-tape-eof d) 1))
           ((and (= (aref (dgdisk-tape-mem d) pos) +dg-tape-hdr+) (< (+ pos 1) tlen))
            (let ((rlen (aref (dgdisk-tape-mem d) (+ pos 1))))
              (declare (type u32 rlen))
              (setf (dgdisk-tape-pos d) (min tlen (+ pos 3 rlen))))))))
      ((= cmd +mta-cmd-bsr+)
       (let ((pos (dgdisk-tape-pos d)))
         (declare (type u32 pos))
         (when (> pos 0)
           (let ((prev (aref (dgdisk-tape-mem d) (- pos 1))))
             (declare (type u32 prev))
             (if (= prev +dg-tape-tm+)
                 (setf (dgdisk-tape-pos d) (- pos 1) (dgdisk-tape-eof d) 1)
                 (let ((need (+ prev 3)))
                   (declare (type u32 need))
                   (setf (dgdisk-tape-pos d) (if (>= pos need) (- pos need) 0))))))))
      (t nil))
    (setf (dgdisk-status d)
          (logior #x8000                ; ready
                  (if (= (dgdisk-tape-pos d) 0) #x4000 0) ; BOT
                  (if (/= (dgdisk-tape-eof d) 0) #x2000 0) ; EOF
                  (if (>= (dgdisk-tape-pos d) (- +dg-tape-cap+ 4)) #x1000 0) ; EOT
                  (if (/= (dgdisk-tape-wl d) 0) #x0800 0)
                  (if (/= (dgdisk-tape-err d) 0) #x0001 0))
          (dgdisk-busy d) 0
          (dgdisk-done d) 1)
    (dg-update-irq d))
  nil)

(defun dg-apply-pulse (d pulse)
  "Apply Nova/Eclipse I/O pulse (N=0, S=1, C=2, P=3)."
  (declare (type dgdisk d) (type u32 pulse))
  (let ((mdl (dgdisk-mode d)))
    (declare (type u32 mdl))
    (cond
      ((= pulse +dg-pulse-c+)
       (setf (dgdisk-busy d) 0 (dgdisk-done d) 0)
       (dg-update-irq d))
      ((= pulse +dg-pulse-p+)
       ;; Seek / Recalibrate pulse on DKP / DP
       (when (or (= mdl +dgdisk-dkp+) (= mdl +dgdisk-dp+))
         (let ((cmd (logand (ash (dgdisk-reg-a d) -8) 3)))
           (declare (type u32 cmd))
           (if (= cmd +dkp-cmd-recal+)
               (setf (dgdisk-cyl d) 0 (dgdisk-surf d) 0 (dgdisk-sect d) 0)
               (setf (dgdisk-cyl d) (wrap 16 (logand (dgdisk-reg-c d) #x1FF))))
           (setf (dgdisk-status d) #xC000
                 (dgdisk-busy d) 0
                 (dgdisk-done d) 1)
           (dg-update-irq d))))
      ((= pulse +dg-pulse-s+)
       (setf (dgdisk-busy d) 1 (dgdisk-done d) 0)
       (cond
         ((= mdl +dgdisk-mta+) (dg-exec-mta d))
         ((= mdl +dgdisk-dkc+)
          ;; Fixed-head DKC: REG-A bits 11:0 = linear sector, bit 12 = write
          (setf (dgdisk-cyl d) 0
                (dgdisk-surf d) 0
                (dgdisk-sect d) (wrap 16 (logand (dgdisk-reg-a d) #x1F)))
          (dg-exec-disk d (if (logbitp 12 (dgdisk-reg-a d)) 1 0)))
         (t
          ;; DKP / DP: REG-A bits 9:8 cmd (0=read, 1=write), bits 7:4 surf, bits 3:0 sect
          (let ((cmd (logand (ash (dgdisk-reg-a d) -8) 3)))
            (declare (type u32 cmd))
            (setf (dgdisk-surf d) (wrap 16 (logand (ash (dgdisk-reg-a d) -4) #x0F))
                  (dgdisk-sect d) (wrap 16 (logand (dgdisk-reg-a d) #x0F)))
            (dg-exec-disk d (if (= cmd +dkp-cmd-write+) 1 0))))))))
  nil)

(defun dgdisk-dio (d op pulse val)
  "Execute Nova/Eclipse PIO instruction OP (NIO..DOC) with PULSE (N/S/C/P) and 16-bit VAL."
  (declare (type dgdisk d) (type u32 op pulse val))
  (let ((res 0))
    (declare (type u32 res))
    (cond
      ((= op +dg-io-dia+) (setq res (dgdisk-status d)))
      ((= op +dg-io-doa+)
       (setf (dgdisk-reg-a d) (wrap 16 val)
             (dgdisk-unit d) (wrap 8 (logand (ash val -14) 3))))
      ((= op +dg-io-dib+) (setq res (dgdisk-reg-b d)))
      ((= op +dg-io-dob+) (setf (dgdisk-reg-b d) (wrap 16 val)))
      ((= op +dg-io-dic+) (setq res (dgdisk-reg-c d)))
      ((= op +dg-io-doc+)
       (setf (dgdisk-reg-c d) (wrap 16 val))
       (when (or (= (dgdisk-mode d) +dgdisk-dkp+) (= (dgdisk-mode d) +dgdisk-dp+))
         (setf (dgdisk-cyl d) (wrap 16 (logand val #x1FF)))))
      (t nil))
    (when (/= pulse +dg-pulse-n+)
      (dg-apply-pulse d pulse))
    (wrap 16 res)))

(defun dgdisk-set-mode (d mode)
  (declare (type dgdisk d) (type u32 mode))
  (setf (dgdisk-mode d) (wrap 16 (logand mode 3)))
  nil)

(defun dgdisk-set-int-disable (d dis)
  (declare (type dgdisk d) (type u32 dis))
  (setf (dgdisk-int-dis d) (if (/= dis 0) 1 0))
  (dg-update-irq d)
  nil)

(defun dgdisk-set-dma-en (d en)
  (declare (type dgdisk d) (type u32 en))
  (setf (dgdisk-ctrl d)
        (if (/= en 0)
            (logior (dgdisk-ctrl d) 1)
            (logand (dgdisk-ctrl d) #xFFFE)))
  nil)

(defun dgdisk-busy-p (d) (declare (type dgdisk d)) (dgdisk-busy d))
(defun dgdisk-done-p (d) (declare (type dgdisk d)) (dgdisk-done d))

(defun dgdisk-buf-get (d idx)
  (declare (type dgdisk d) (type u32 idx))
  (aref (dgdisk-sec-buf d) (logand idx 255)))

(defun dgdisk-buf-set (d idx w)
  (declare (type dgdisk d) (type u32 idx w))
  (setf (aref (dgdisk-sec-buf d) (logand idx 255)) (wrap 16 w))
  nil)

(defun dgdisk-tape-get (d idx)
  (declare (type dgdisk d) (type u32 idx))
  (if (< idx +dg-tape-cap+) (aref (dgdisk-tape-mem d) idx) 0))

(defun dgdisk-tape-set (d idx w)
  (declare (type dgdisk d) (type u32 idx w))
  (when (< idx +dg-tape-cap+)
    (setf (aref (dgdisk-tape-mem d) idx) (wrap 16 w)))
  nil)

;;; ---- Declared 16-bit register interface -----------------------------------

(defun dg-buf-pop (d)
  (declare (type dgdisk d))
  (let* ((idx (logand (dgdisk-buf-idx d) 255))
         (w (aref (dgdisk-sec-buf d) idx)))
    (declare (type u32 idx w))
    (setf (dgdisk-buf-idx d) (wrap 16 (logand (+ idx 1) 255)))
    w))

(defun dg-buf-push (d v)
  (declare (type dgdisk d) (type u32 v))
  (let ((idx (logand (dgdisk-buf-idx d) 255)))
    (declare (type u32 idx))
    (setf (aref (dgdisk-sec-buf d) idx) (wrap 16 v)
          (dgdisk-buf-idx d) (wrap 16 (logand (+ idx 1) 255))))
  nil)

(defdevice dgdisk :size 32 :width 16 :state (dgdisk d :declared t))

(defdevreg dgdisk mode    #x00 :keep #x0003)
(defdevreg dgdisk reg-a   #x02 :write ((setf (dgdisk-unit d) (wrap 8 (logand (ash v -14) 3)))))
(defdevreg dgdisk reg-b   #x04)
(defdevreg dgdisk reg-c   #x06)
(defdevreg dgdisk pulse   #x08 :access :wo :keep 0 :write ((dg-apply-pulse d (logand v 3))))
(defdevreg dgdisk status  #x0A :access :ro :read (dgdisk-status d))
(defdevreg dgdisk flags   #x0C :access :ro
  :read (logior (dgdisk-busy d) (ash (dgdisk-done d) 1) (ash (dgdisk-int-dis d) 2) (ash (dgdisk-unit d) 4)))
(defdevreg dgdisk ctrl    #x0E :reset 1 :keep #x0003
  :write ((setf (dgdisk-int-dis d) (if (logbitp 1 v) 1 0)) (dg-update-irq d)))
(defdevreg dgdisk cyl-r   #x10 :access :ro :read (dgdisk-cyl d))
(defdevreg dgdisk chs-r   #x12 :access :ro :read (logior (ash (dgdisk-surf d) 8) (dgdisk-sect d)))
(defdevreg dgdisk tpos    #x14 :access :ro :read (wrap 16 (dgdisk-tape-pos d)))
(defdevreg dgdisk buf-idx #x16 :keep #x00FF)
(defdevreg dgdisk buf-in  #x18 :access :ro :read (dg-buf-pop d) :read-acts t)
(defdevreg dgdisk buf-out #x18 :access :wo :keep 0 :write ((dg-buf-push d v)))

(define-device-access dgdisk)

(defun dgdisk-reset (d)
  (declare (type dgdisk d))
  (dev-reset d)
  (dgdisk-registers-reset d)
  (setf (dgdisk-busy d) 0 (dgdisk-done d) 0 (dgdisk-int-dis d) 0
        (dgdisk-unit d) 0 (dgdisk-cyl d) 0 (dgdisk-surf d) 0 (dgdisk-sect d) 0
        (dgdisk-status d) #x8000 (dgdisk-delay d) 0
        (dgdisk-tape-pos d) 0 (dgdisk-tape-eof d) 0 (dgdisk-tape-err d) 0)
  nil)

(defun dgdisk-tick (d cycles)
  (declare (type dgdisk d) (type u32 cycles))
  (let ((rem (dgdisk-delay d)))
    (declare (type u32 rem))
    (when (> rem 0)
      (if (<= rem cycles)
          (progn
            (setf (dgdisk-delay d) 0 (dgdisk-busy d) 0 (dgdisk-done d) 1)
            (dg-update-irq d))
          (setf (dgdisk-delay d) (- rem cycles)))))
  nil)

(defun dgdisk-irq-p (d)
  (declare (type dgdisk d))
  (if (/= (dev-irq d) 0) 1 0))
