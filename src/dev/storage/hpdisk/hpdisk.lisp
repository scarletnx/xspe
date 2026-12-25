;;;; hpdisk.lisp - HP 2100 / 2116 / 1000 / 3000 13037 MAC, 13210, CS/80 & 13181/13183 controllers.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Modelled from [SIMH] (HP2100/hp2100_ds.c, hp2100_dq.c, hp2100_ms.c;
;;;; HP3000/hp3000_ds.c) and HP 13037 / 13210 / CS/80 / 13181 Manuals
;;;; *(unverified: command opcodes and status fields from memory and SIMH)*.
;;;;
;;;; HP 2100 / 1000 I/O Backplane select-code signals:
;;;;   - CTL (Control flip-flop), FLG (Flag flip-flop), FBF (Flag Buffer),
;;;;     SRQ (Service Request for DCPC/DMA), IRQ = (CTL and FLG).
;;;;   - Operations: STC, CLC, STF, CLF, SFS, SFC, OTA/OTB, LIA/LIB, MIA/MIB.

(in-package :dev.storage.hpdisk)

;; Controller models
(defconstant +hpdisk-13037+ 0)          ; 13037 MAC (7905/7906/7920/7925)
(defconstant +hpdisk-13210+ 1)          ; 13210 (7900A)
(defconstant +hpdisk-cs80+ 2)           ; CS/80 / SS/80 HP-IB disk
(defconstant +hpdisk-13181+ 3)          ; 13181 / 13183 (7970B/E magtape)

;; HP 2100/1000 Backplane I/O instructions
(defconstant +hp-io-stc+ 0)             ; Set Control
(defconstant +hp-io-clc+ 1)             ; Clear Control
(defconstant +hp-io-stf+ 2)             ; Set Flag
(defconstant +hp-io-clf+ 3)             ; Clear Flag
(defconstant +hp-io-sfs+ 4)             ; Skip if Flag Set (returns 1/0)
(defconstant +hp-io-sfc+ 5)             ; Skip if Flag Clear (returns 1/0)
(defconstant +hp-io-ota+ 6)             ; Output A/B to device
(defconstant +hp-io-lia+ 7)             ; Load Input from device
(defconstant +hp-io-mia+ 8)             ; Merge Input (OR with val)

;; 13037 MAC opcodes (high byte bits 12:8)
(defconstant +mac-cold-load+ #x00)
(defconstant +mac-recal+ #x01)
(defconstant +mac-seek+ #x02)
(defconstant +mac-req-stat+ #x03)
(defconstant +mac-req-addr+ #x04)
(defconstant +mac-read+ #x05)
(defconstant +mac-verify+ #x07)
(defconstant +mac-write+ #x08)
(defconstant +mac-addr-rec+ #x0C)
(defconstant +mac-end+ #x0F)
(defconstant +mac-clear+ #x12)

;; CS/80 opcodes
(defconstant +cs80-read+ #x00)
(defconstant +cs80-write+ #x02)
(defconstant +cs80-clear+ #x08)
(defconstant +cs80-req-stat+ #x0D)
(defconstant +cs80-set-addr+ #x10)
(defconstant +cs80-set-len+ #x18)
(defconstant +cs80-set-unit+ #x20)
(defconstant +cs80-describe+ #x35)

;; 13181 / 13183 (7970) tape commands
(defconstant +hp-mt-read+ 1)
(defconstant +hp-mt-write+ 2)
(defconstant +hp-mt-wtm+ 3)
(defconstant +hp-mt-fsr+ 4)
(defconstant +hp-mt-bsr+ 5)
(defconstant +hp-mt-rewind+ 6)
(defconstant +hp-mt-offline+ 7)

;; Transfer phases
(defconstant +hp-ph-idle+ 0)
(defconstant +hp-ph-seek-cyl+ 1)
(defconstant +hp-ph-seek-hs+ 2)
(defconstant +hp-ph-read+ 3)
(defconstant +hp-ph-write+ 4)
(defconstant +hp-ph-status+ 5)
(defconstant +hp-ph-addr+ 6)
(defconstant +hp-ph-tape-rd+ 7)
(defconstant +hp-ph-tape-wr+ 8)

(defconstant +hp-sec-words+ 128)        ; 128 x 16-bit words (256 bytes/sector)
(defconstant +hp-disk-slots+ 32)        ; 32 staging sectors = 4096 words
(defconstant +hp-tape-cap+ 4096)
(defconstant +hp-tape-tm+ #xFFFF)
(defconstant +hp-tape-hdr+ #xFFFE)

(defmacro hp-arr (type n init)
  `(make-array ,n :element-type ',type :initial-element ,init))

(defstruct (hpdisk (:include dev))
  ;; Declared 16-bit register backing slots
  (model 0 :type u16)                   ; 0=13037, 1=13210, 2=CS/80, 3=13181
  (select-code #o20 :type u16)          ; HP I/O backplane select code (octal 10..77)
  (cmd-reg 0 :type u16)
  (cyl 0 :type u16)
  (head 0 :type u16)
  (sect 0 :type u16)
  (lba 0 :type u16)                     ; CS/80 linear block address
  (xfer-len 128 :type u16)
  (buf-idx 0 :type u16)
  ;; HP I/O backplane flip-flops
  (ctl 0 :type u8)                      ; Control flip-flop
  (flg 0 :type u8)                      ; Flag flip-flop
  (fbf 0 :type u8)                      ; Flag Buffer flip-flop
  (srq 0 :type u8)                      ; Service Request (DCPC DMA)
  ;; Unit & status
  (unit 0 :type u8)
  (status1 0 :type u16)                 ; status word 1 (0 = normal)
  (status2 #x0001 :type u16)            ; status word 2 (ready/drive id)
  (phase 0 :type u8)
  (xfer-idx 0 :type u32)
  ;; Tape state (13181/13183)
  (tape-pos 0 :type u32)
  (tape-len 0 :type u32)
  (tape-eof 0 :type u8)
  (tape-online 1 :type u8)
  (tape-wr-start 0 :type u32)
  (tape-wr-cnt 0 :type u32)
  (tape-rd-rem 0 :type u32)
  ;; Staging disk (32 x 128 words = 4096) + sector buffer + tape image
  (disk-mem (hp-arr u16 4096 0) :type (simple-array u16 (4096)))
  (sec-buf (hp-arr u16 128 0) :type (simple-array u16 (128)))
  (tape-mem (hp-arr u16 4096 0) :type (simple-array u16 (4096))))

(defun hp-update-irq (d)
  (declare (type hpdisk d))
  (setf (dev-irq d) (if (and (/= (hpdisk-ctl d) 0) (/= (hpdisk-flg d) 0)) 1 0))
  nil)

(defun hp-set-flag (d)
  (declare (type hpdisk d))
  (setf (hpdisk-flg d) 1 (hpdisk-fbf d) 1)
  (hp-update-irq d)
  nil)

(defun hp-clear-flag (d)
  (declare (type hpdisk d))
  (setf (hpdisk-flg d) 0 (hpdisk-fbf d) 0)
  (hp-update-irq d)
  nil)

(defun hp-disk-slot (d)
  (declare (type hpdisk d))
  (let ((b (if (= (hpdisk-model d) +hpdisk-cs80+)
               (hpdisk-lba d)
               (+ (* (+ (* (hpdisk-cyl d) 4) (hpdisk-head d)) 48) (hpdisk-sect d)))))
    (declare (type u32 b))
    (logand b (- +hp-disk-slots+ 1))))

(defun hp-load-sector (d)
  (declare (type hpdisk d))
  (let ((base (* (hp-disk-slot d) +hp-sec-words+)))
    (declare (type u32 base))
    (dotimes (i +hp-sec-words+)
      (setf (aref (hpdisk-sec-buf d) i) (aref (hpdisk-disk-mem d) (+ base i)))))
  nil)

(defun hp-store-sector (d)
  (declare (type hpdisk d))
  (let ((base (* (hp-disk-slot d) +hp-sec-words+)))
    (declare (type u32 base))
    (dotimes (i +hp-sec-words+)
      (setf (aref (hpdisk-disk-mem d) (+ base i)) (aref (hpdisk-sec-buf d) i))))
  nil)

(defun hp-finish-tape-write (d)
  (declare (type hpdisk d))
  (when (= (hpdisk-phase d) +hp-ph-tape-wr+)
    (let ((start (hpdisk-tape-wr-start d))
          (cnt (hpdisk-tape-wr-cnt d))
          (pos (hpdisk-tape-pos d)))
      (declare (type u32 start cnt pos))
      (when (< (+ start 1) +hp-tape-cap+)
        (setf (aref (hpdisk-tape-mem d) (+ start 1)) (wrap 16 cnt)))
      (when (< pos +hp-tape-cap+)
        (setf (aref (hpdisk-tape-mem d) pos) (wrap 16 cnt)
              pos (+ pos 1)))
      (setf (hpdisk-tape-pos d) pos
            (hpdisk-tape-len d) pos
            (hpdisk-phase d) +hp-ph-idle+
            (hpdisk-srq d) 0)))
  nil)

(defun hp-exec-command (d word)
  "Dispatch a 16-bit command word according to the active controller model."
  (declare (type hpdisk d) (type u32 word))
  (hp-finish-tape-write d)
  (let ((mdl (hpdisk-model d)))
    (declare (type u32 mdl))
    (setf (hpdisk-cmd-reg d) (wrap 16 word)
          (hpdisk-xfer-idx d) 0)
    (cond
      ;; 13037 MAC / 13210 disk controller
      ((or (= mdl +hpdisk-13037+) (= mdl +hpdisk-13210+))
       (let ((op (logand (ash word -8) #x1F))
             (u (logand word #x07)))
         (declare (type u32 op u))
         (setf (hpdisk-unit d) (wrap 8 u))
         (cond
           ((= op +mac-cold-load+)
            (setf (hpdisk-cyl d) 0 (hpdisk-head d) 0 (hpdisk-sect d) 0)
            (hp-load-sector d)
            (setf (hpdisk-phase d) +hp-ph-read+ (hpdisk-srq d) 1))
           ((= op +mac-recal+)
            (setf (hpdisk-cyl d) 0 (hpdisk-head d) 0 (hpdisk-sect d) 0
                  (hpdisk-status1 d) 0 (hpdisk-phase d) +hp-ph-idle+))
           ((= op +mac-seek+)
            (setf (hpdisk-phase d) +hp-ph-seek-cyl+))
           ((= op +mac-req-stat+)
            (setf (hpdisk-phase d) +hp-ph-status+))
           ((= op +mac-req-addr+)
            (setf (hpdisk-phase d) +hp-ph-addr+))
           ((or (= op +mac-read+) (= op +mac-verify+))
            (hp-load-sector d)
            (setf (hpdisk-phase d) +hp-ph-read+ (hpdisk-srq d) 1))
           ((= op +mac-write+)
            (setf (hpdisk-phase d) +hp-ph-write+ (hpdisk-srq d) 1))
           ((or (= op +mac-end+) (= op +mac-clear+))
            (setf (hpdisk-status1 d) 0 (hpdisk-phase d) +hp-ph-idle+ (hpdisk-srq d) 0))
           (t
            (setf (hpdisk-phase d) +hp-ph-idle+))))
       (hp-set-flag d))
      ;; CS/80 / SS/80 HP-IB disk
      ((= mdl +hpdisk-cs80+)
       (let ((op (logand word #xFF))
             (arg (logand (ash word -8) #xFF)))
         (declare (type u32 op arg))
         (cond
           ((= op +cs80-set-unit+) (setf (hpdisk-unit d) (wrap 8 (logand arg 7))))
           ((= op +cs80-set-addr+) (setf (hpdisk-lba d) (wrap 16 arg)))
           ((= op +cs80-set-len+)  (setf (hpdisk-xfer-len d) (wrap 16 (min (max 1 arg) +hp-sec-words+))))
           ((= op +cs80-read+)
            (hp-load-sector d)
            (setf (hpdisk-phase d) +hp-ph-read+ (hpdisk-srq d) 1))
           ((= op +cs80-write+)
            (setf (hpdisk-phase d) +hp-ph-write+ (hpdisk-srq d) 1))
           ((or (= op +cs80-req-stat+) (= op +cs80-describe+))
            (setf (hpdisk-phase d) +hp-ph-status+))
           ((= op +cs80-clear+)
            (setf (hpdisk-status1 d) 0 (hpdisk-phase d) +hp-ph-idle+ (hpdisk-srq d) 0))))
       (hp-set-flag d))
      ;; 13181 / 13183 (7970B/E) magnetic tape
      (t
       (let ((op (logand word #x0F)))
         (declare (type u32 op))
         (setf (hpdisk-tape-eof d) 0)
         (cond
           ((= op +hp-mt-rewind+)
            (setf (hpdisk-tape-pos d) 0 (hpdisk-phase d) +hp-ph-idle+))
           ((= op +hp-mt-offline+)
            (setf (hpdisk-tape-pos d) 0 (hpdisk-tape-online d) 0 (hpdisk-phase d) +hp-ph-idle+))
           ((= op +hp-mt-wtm+)
            (let ((pos (hpdisk-tape-pos d)))
              (declare (type u32 pos))
              (when (< pos +hp-tape-cap+)
                (setf (aref (hpdisk-tape-mem d) pos) +hp-tape-tm+
                      (hpdisk-tape-pos d) (+ pos 1)
                      (hpdisk-tape-len d) (+ pos 1)
                      (hpdisk-tape-eof d) 1)))
            (setf (hpdisk-phase d) +hp-ph-idle+))
           ((= op +hp-mt-read+)
            (let ((pos (hpdisk-tape-pos d))
                  (tlen (hpdisk-tape-len d)))
              (declare (type u32 pos tlen))
              (cond
                ((>= pos tlen) (setf (hpdisk-tape-eof d) 1 (hpdisk-phase d) +hp-ph-idle+))
                ((= (aref (hpdisk-tape-mem d) pos) +hp-tape-tm+)
                 (setf (hpdisk-tape-pos d) (+ pos 1) (hpdisk-tape-eof d) 1 (hpdisk-phase d) +hp-ph-idle+))
                ((and (= (aref (hpdisk-tape-mem d) pos) +hp-tape-hdr+) (< (+ pos 1) tlen))
                 (setf (hpdisk-tape-rd-rem d) (aref (hpdisk-tape-mem d) (+ pos 1))
                       (hpdisk-tape-pos d) (+ pos 2)
                       (hpdisk-phase d) +hp-ph-tape-rd+
                       (hpdisk-srq d) 1))
                (t (setf (hpdisk-phase d) +hp-ph-idle+)))))
           ((= op +hp-mt-write+)
            (let ((pos (hpdisk-tape-pos d)))
              (declare (type u32 pos))
              (when (< (+ pos 3) +hp-tape-cap+)
                (setf (aref (hpdisk-tape-mem d) pos) +hp-tape-hdr+
                      (aref (hpdisk-tape-mem d) (+ pos 1)) 0
                      (hpdisk-tape-wr-start d) pos
                      (hpdisk-tape-wr-cnt d) 0
                      (hpdisk-tape-pos d) (+ pos 2)
                      (hpdisk-phase d) +hp-ph-tape-wr+
                      (hpdisk-srq d) 1))))
           ((= op +hp-mt-fsr+)
            (let ((pos (hpdisk-tape-pos d))
                  (tlen (hpdisk-tape-len d)))
              (declare (type u32 pos tlen))
              (cond
                ((>= pos tlen) (setf (hpdisk-tape-eof d) 1))
                ((= (aref (hpdisk-tape-mem d) pos) +hp-tape-tm+)
                 (setf (hpdisk-tape-pos d) (+ pos 1) (hpdisk-tape-eof d) 1))
                ((and (= (aref (hpdisk-tape-mem d) pos) +hp-tape-hdr+) (< (+ pos 1) tlen))
                 (setf (hpdisk-tape-pos d) (min tlen (+ pos 3 (aref (hpdisk-tape-mem d) (+ pos 1))))))))
            (setf (hpdisk-phase d) +hp-ph-idle+))
           ((= op +hp-mt-bsr+)
            (let ((pos (hpdisk-tape-pos d)))
              (declare (type u32 pos))
              (when (> pos 0)
                (let ((prev (aref (hpdisk-tape-mem d) (- pos 1))))
                  (declare (type u32 prev))
                  (if (= prev +hp-tape-tm+)
                      (setf (hpdisk-tape-pos d) (- pos 1) (hpdisk-tape-eof d) 1)
                      (let ((need (+ prev 3)))
                        (declare (type u32 need))
                        (setf (hpdisk-tape-pos d) (if (>= pos need) (- pos need) 0)))))))
            (setf (hpdisk-phase d) +hp-ph-idle+))
           (t (setf (hpdisk-phase d) +hp-ph-status+))))
       (hp-set-flag d))))
  nil)

(defun hp-data-in (d)
  (declare (type hpdisk d))
  (let ((ph (hpdisk-phase d)))
    (declare (type u32 ph))
    (cond
      ((= ph +hp-ph-status+)
       (setf (hpdisk-phase d) +hp-ph-idle+)
       (if (= (hpdisk-model d) +hpdisk-13181+)
           (logior (if (/= (hpdisk-tape-online d) 0) #x8000 0)
                   (if (= (hpdisk-tape-pos d) 0) #x4000 0)
                   (if (/= (hpdisk-tape-eof d) 0) #x2000 0))
           (logior (ash (hpdisk-status1 d) 8) (logand (hpdisk-status2 d) #xFF))))
      ((= ph +hp-ph-addr+)
       (setf (hpdisk-phase d) +hp-ph-idle+)
       (logior (ash (logand (hpdisk-head d) #x1F) 8) (logand (hpdisk-sect d) #xFF)))
      ((= ph +hp-ph-read+)
       (let* ((idx (hpdisk-xfer-idx d))
              (w (if (< idx +hp-sec-words+) (aref (hpdisk-sec-buf d) idx) 0)))
         (declare (type u32 idx w))
         (if (< (+ idx 1) (min +hp-sec-words+ (max 1 (hpdisk-xfer-len d))))
             (setf (hpdisk-xfer-idx d) (+ idx 1))
             (progn
               (setf (hpdisk-xfer-idx d) 0
                     (hpdisk-sect d) (wrap 16 (mod (+ (hpdisk-sect d) 1) 48))
                     (hpdisk-lba d) (wrap 16 (+ (hpdisk-lba d) 1))
                     (hpdisk-phase d) +hp-ph-idle+
                     (hpdisk-srq d) 0)
               (hp-set-flag d)))
         w))
      ((= ph +hp-ph-tape-rd+)
       (let ((rem (hpdisk-tape-rd-rem d))
             (pos (hpdisk-tape-pos d)))
         (declare (type u32 rem pos))
         (if (and (> rem 0) (< pos +hp-tape-cap+))
             (let ((w (aref (hpdisk-tape-mem d) pos)))
               (declare (type u32 w))
               (setf (hpdisk-tape-pos d) (+ pos 1)
                     (hpdisk-tape-rd-rem d) (- rem 1))
               (when (= (- rem 1) 0)
                 (when (< (+ pos 1) +hp-tape-cap+)
                   (setf (hpdisk-tape-pos d) (+ pos 2)))
                 (setf (hpdisk-phase d) +hp-ph-idle+ (hpdisk-srq d) 0)
                 (hp-set-flag d))
               w)
             (progn (setf (hpdisk-phase d) +hp-ph-idle+ (hpdisk-srq d) 0) 0))))
      (t (hpdisk-status2 d)))))

(defun hp-data-out (d word)
  (declare (type hpdisk d) (type u32 word))
  (let ((ph (hpdisk-phase d)))
    (declare (type u32 ph))
    (cond
      ((= ph +hp-ph-seek-cyl+)
       (setf (hpdisk-cyl d) (wrap 16 (logand word #x3FF))
             (hpdisk-phase d) +hp-ph-seek-hs+))
      ((= ph +hp-ph-seek-hs+)
       (setf (hpdisk-head d) (wrap 16 (logand (ash word -8) #x1F))
             (hpdisk-sect d) (wrap 16 (logand word #xFF))
             (hpdisk-phase d) +hp-ph-idle+)
       (hp-set-flag d))
      ((= ph +hp-ph-write+)
       (let ((idx (hpdisk-xfer-idx d)))
         (declare (type u32 idx))
         (when (< idx +hp-sec-words+)
           (setf (aref (hpdisk-sec-buf d) idx) (wrap 16 word)))
         (if (< (+ idx 1) (min +hp-sec-words+ (max 1 (hpdisk-xfer-len d))))
             (setf (hpdisk-xfer-idx d) (+ idx 1))
             (progn
               (hp-store-sector d)
               (setf (hpdisk-xfer-idx d) 0
                     (hpdisk-sect d) (wrap 16 (mod (+ (hpdisk-sect d) 1) 48))
                     (hpdisk-lba d) (wrap 16 (+ (hpdisk-lba d) 1))
                     (hpdisk-phase d) +hp-ph-idle+
                     (hpdisk-srq d) 0)
               (hp-set-flag d)))))
      ((= ph +hp-ph-tape-wr+)
       (let ((pos (hpdisk-tape-pos d)))
         (declare (type u32 pos))
         (when (< (+ pos 1) +hp-tape-cap+)
           (setf (aref (hpdisk-tape-mem d) pos) (wrap 16 word)
                 (hpdisk-tape-pos d) (+ pos 1)
                 (hpdisk-tape-wr-cnt d) (+ (hpdisk-tape-wr-cnt d) 1)))))
      (t
       (hp-exec-command d word))))
  nil)

(defun hpdisk-io-op (d op val)
  "Execute HP 2100/1000 backplane I/O op (STC/CLC/STF/CLF/SFS/SFC/OTA/LIA/MIA)."
  (declare (type hpdisk d) (type u32 op val))
  (cond
    ((= op +hp-io-stc+) (setf (hpdisk-ctl d) 1) (hp-update-irq d) 0)
    ((= op +hp-io-clc+) (setf (hpdisk-ctl d) 0) (hp-update-irq d) 0)
    ((= op +hp-io-stf+) (hp-set-flag d) 0)
    ((= op +hp-io-clf+) (hp-clear-flag d) 0)
    ((= op +hp-io-sfs+) (if (/= (hpdisk-flg d) 0) 1 0))
    ((= op +hp-io-sfc+) (if (= (hpdisk-flg d) 0) 1 0))
    ((= op +hp-io-ota+) (hp-data-out d val) 0)
    ((= op +hp-io-lia+) (hp-data-in d))
    ((= op +hp-io-mia+) (wrap 16 (logior val (hp-data-in d))))
    (t 0)))

(defun hpdisk-set-model (d model)
  (declare (type hpdisk d) (type u32 model))
  (setf (hpdisk-model d) (wrap 16 (logand model 3)))
  nil)

(defun hpdisk-set-select-code (d sc)
  (declare (type hpdisk d) (type u32 sc))
  (setf (hpdisk-select-code d) (wrap 16 (logand sc #x3F)))
  nil)

(defun hpdisk-ctl-p (d) (declare (type hpdisk d)) (hpdisk-ctl d))
(defun hpdisk-flg-p (d) (declare (type hpdisk d)) (hpdisk-flg d))
(defun hpdisk-srq-p (d) (declare (type hpdisk d)) (hpdisk-srq d))

(defun hpdisk-buf-get (d idx)
  (declare (type hpdisk d) (type u32 idx))
  (aref (hpdisk-sec-buf d) (logand idx 127)))

(defun hpdisk-buf-set (d idx w)
  (declare (type hpdisk d) (type u32 idx w))
  (setf (aref (hpdisk-sec-buf d) (logand idx 127)) (wrap 16 w))
  nil)

(defun hpdisk-tape-get (d idx)
  (declare (type hpdisk d) (type u32 idx))
  (if (< idx +hp-tape-cap+) (aref (hpdisk-tape-mem d) idx) 0))

(defun hpdisk-tape-set (d idx w)
  (declare (type hpdisk d) (type u32 idx w))
  (when (< idx +hp-tape-cap+)
    (setf (aref (hpdisk-tape-mem d) idx) (wrap 16 w)))
  nil)

;;; ---- Declared 16-bit register interface -----------------------------------

(defun hp-io-ctrl-write (d v)
  "Write backplane control bits: bit 0 STC, bit 1 CLC, bit 2 STF, bit 3 CLF."
  (declare (type hpdisk d) (type u32 v))
  (when (logbitp 0 v) (setf (hpdisk-ctl d) 1))
  (when (logbitp 1 v) (setf (hpdisk-ctl d) 0))
  (when (logbitp 2 v) (hp-set-flag d))
  (when (logbitp 3 v) (hp-clear-flag d))
  (hp-update-irq d)
  nil)

(defdevice hpdisk :size 32 :width 16 :state (hpdisk d :declared t))

(defdevreg hpdisk model       #x00 :keep #x0003)
(defdevreg hpdisk select-code #x02 :reset #o20 :keep #x003F)
(defdevreg hpdisk cmd-reg     #x04 :write ((hp-exec-command d v)))
(defdevreg hpdisk data-in     #x06 :access :ro :read (hp-data-in d) :read-acts t)
(defdevreg hpdisk data-out    #x06 :access :wo :keep 0 :write ((hp-data-out d v)))
(defdevreg hpdisk bp-flags    #x08 :access :ro
  :read (logior (hpdisk-ctl d) (ash (hpdisk-flg d) 1) (ash (hpdisk-fbf d) 2)
                (ash (hpdisk-srq d) 3) (ash (hpdisk-phase d) 4)))
(defdevreg hpdisk bp-ctrl     #x08 :access :wo :keep 0 :write ((hp-io-ctrl-write d v)))
(defdevreg hpdisk cyl         #x0A :keep #x03FF)
(defdevreg hpdisk head        #x0C :keep #x001F)
(defdevreg hpdisk sect        #x0E :keep #x00FF)
(defdevreg hpdisk lba         #x10)
(defdevreg hpdisk xfer-len    #x12 :reset 128 :keep #x00FF)
(defdevreg hpdisk status-r    #x14 :access :ro :read (logior (ash (hpdisk-status1 d) 8) (logand (hpdisk-status2 d) #xFF)))
(defdevreg hpdisk buf-idx     #x16 :keep #x007F)
(defdevreg hpdisk buf-in      #x18 :access :ro :read (aref (hpdisk-sec-buf d) (logand (hpdisk-buf-idx d) 127)))
(defdevreg hpdisk buf-out     #x18 :access :wo :keep 0
  :write ((setf (aref (hpdisk-sec-buf d) (logand (hpdisk-buf-idx d) 127)) (wrap 16 v))))
(defdevreg hpdisk tape-p      #x1A :access :ro :read (wrap 16 (hpdisk-tape-pos d)))

(define-device-access hpdisk)

(defun hpdisk-reset (d)
  (declare (type hpdisk d))
  (dev-reset d)
  (hpdisk-registers-reset d)
  (setf (hpdisk-ctl d) 0 (hpdisk-flg d) 0 (hpdisk-fbf d) 0 (hpdisk-srq d) 0
        (hpdisk-unit d) 0 (hpdisk-status1 d) 0 (hpdisk-status2 d) #x0001
        (hpdisk-phase d) +hp-ph-idle+ (hpdisk-xfer-idx d) 0
        (hpdisk-tape-pos d) 0 (hpdisk-tape-eof d) 0 (hpdisk-tape-online d) 1)
  nil)

(defun hpdisk-tick (d cycles)
  (declare (type hpdisk d) (type u32 cycles))
  (declare (ignore d cycles))
  nil)

(defun hpdisk-irq-p (d)
  (declare (type hpdisk d))
  (if (/= (dev-irq d) 0) 1 0))
