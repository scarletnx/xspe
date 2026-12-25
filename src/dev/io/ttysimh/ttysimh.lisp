;;;; ttysimh.lisp - classic minicomputer Teletype ASR-33, PTR/PTP, LPT & CDR flag/done/IE/buffer block.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Modelled from [SIMH] (PDP8/pdp8_tt.c, pdp8_pt.c, pdp8_lp.c, NOVA/nova_tt.c,
;;;; HP2100/hp2100_stddev.c) *(unverified: generic register map and channel
;;;; layout designed for shared minicomputer attachment)*.
;;;;
;;;; 6 unit channels (0=TTI, 1=TTO, 2=PTR, 3=PTP, 4=LPT, 5=CDR):
;;;;   - Input channels (TTI, PTR, CDR): external feed pushes bytes into a
;;;;     256-byte FIFO; Start (or auto-pull when idle) moves next byte into
;;;;     channel buffer and raises DONE (immediately when delay=0, or after
;;;;     DELAY ticks).
;;;;   - Output channels (TTO, PTP, LPT): writing a byte sets BUSY, clears
;;;;     DONE, pushes to the 256-byte output FIFO, and raises DONE (immediately
;;;;     or after DELAY ticks).
;;;;   - Register map (16-bit words, 32 bytes):
;;;;       0x00 + 4*ch : Status/Control (RO: bit 0 DONE, 1 BUSY, 2 IE, 3 FIFO-nonempty;
;;;;                                     WO: bit 0 Clear DONE, 1 Start, 2 Set IE, 3 Clear IE, 4 Set DONE)
;;;;       0x02 + 4*ch : Data (RO: read byte & clear DONE; WO: write byte & start)
;;;;       0x18        : Global IRQ pending bitmask (bits 5:0)
;;;;       0x1A        : Global IRQ enable mask (bits 5:0, reset 0x3F)

(in-package :dev.io.ttysimh)

(defconstant +ttysimh-channels+ 6)
(defconstant +ttysimh-tti+ 0)           ; Console Keyboard (ASR-33/KSR-33)
(defconstant +ttysimh-tto+ 1)           ; Console Teleprinter
(defconstant +ttysimh-ptr+ 2)           ; High-Speed Paper-Tape Reader
(defconstant +ttysimh-ptp+ 3)           ; High-Speed Paper-Tape Punch
(defconstant +ttysimh-lpt+ 4)           ; Line Printer
(defconstant +ttysimh-cdr+ 5)           ; Card Reader

(defconstant +tty-st-done+ #x01)
(defconstant +tty-st-busy+ #x02)
(defconstant +tty-st-ie+ #x04)
(defconstant +tty-st-avail+ #x08)

(defmacro tty-arr (type n init)
  `(make-array ,n :element-type ',type :initial-element ,init))

(defstruct (ttysimh (:include dev))
  ;; Declared global IRQ enable register
  (irq-mask #x3F :type u16)
  ;; Per-channel flags & latches (6 channels)
  (done (tty-arr u8 6 0) :type (simple-array u8 (6)))
  (busy (tty-arr u8 6 0) :type (simple-array u8 (6)))
  (ie (tty-arr u8 6 1) :type (simple-array u8 (6)))
  (buf (tty-arr u16 6 0) :type (simple-array u16 (6)))
  (delay-cfg (tty-arr u32 6 0) :type (simple-array u32 (6)))
  (delay-rem (tty-arr u32 6 0) :type (simple-array u32 (6)))
  ;; Per-channel 256-byte FIFOs (6 * 256 = 1536 bytes)
  (fifo (tty-arr u8 1536 0) :type (simple-array u8 (1536)))
  (fifo-h (tty-arr u32 6 0) :type (simple-array u32 (6)))
  (fifo-n (tty-arr u32 6 0) :type (simple-array u32 (6))))

(defun tty-is-input-p (ch)
  (declare (type u32 ch))
  (or (= ch +ttysimh-tti+) (= ch +ttysimh-ptr+) (= ch +ttysimh-cdr+)))

(defun tty-clamp-ch (ch)
  (declare (type u32 ch))
  (if (< ch +ttysimh-channels+) ch 0))

(defun tty-update-irq (d)
  (declare (type ttysimh d))
  (let ((bits 0)
        (gmask (ttysimh-irq-mask d)))
    (declare (type u32 bits gmask))
    (dotimes (ch +ttysimh-channels+)
      (when (and (/= (aref (ttysimh-done d) ch) 0)
                 (/= (aref (ttysimh-ie d) ch) 0)
                 (logbitp ch gmask))
        (setq bits (logior bits (ash 1 ch)))))
    (setf (dev-irq d) bits))
  nil)

(defun tty-fifo-push (d ch byte)
  (declare (type ttysimh d) (type u32 ch byte))
  (let ((c (tty-clamp-ch ch)))
    (declare (type u32 c))
    (if (>= (aref (ttysimh-fifo-n d) c) 256)
        0
        (let* ((pos (logand (+ (aref (ttysimh-fifo-h d) c) (aref (ttysimh-fifo-n d) c)) 255))
               (idx (+ (* c 256) pos)))
          (declare (type u32 pos idx))
          (setf (aref (ttysimh-fifo d) idx) (wrap 8 byte)
                (aref (ttysimh-fifo-n d) c) (+ (aref (ttysimh-fifo-n d) c) 1))
          1))))

(defun tty-fifo-pop (d ch)
  "Pop oldest byte from channel CH FIFO -> byte + 256, or 0 if empty."
  (declare (type ttysimh d) (type u32 ch))
  (let ((c (tty-clamp-ch ch)))
    (declare (type u32 c))
    (if (= (aref (ttysimh-fifo-n d) c) 0)
        0
        (let* ((h (aref (ttysimh-fifo-h d) c))
               (b (aref (ttysimh-fifo d) (+ (* c 256) h))))
          (declare (type u32 h b))
          (setf (aref (ttysimh-fifo-h d) c) (logand (+ h 1) 255)
                (aref (ttysimh-fifo-n d) c) (- (aref (ttysimh-fifo-n d) c) 1))
          (+ b 256)))))

(defun tty-complete-ch (d ch)
  (declare (type ttysimh d) (type u32 ch))
  (let ((c (tty-clamp-ch ch)))
    (declare (type u32 c))
    (if (tty-is-input-p c)
        (let ((v (tty-fifo-pop d c)))
          (declare (type u32 v))
          (when (/= v 0)
            (setf (aref (ttysimh-buf d) c) (wrap 16 (logand v #xFF))
                  (aref (ttysimh-busy d) c) 0
                  (aref (ttysimh-done d) c) 1)
            (tty-update-irq d)))
        (progn
          (setf (aref (ttysimh-busy d) c) 0
                (aref (ttysimh-done d) c) 1)
          (tty-update-irq d))))
  nil)

(defun ttysimh-start (d ch)
  "Start channel CH operation (clears DONE, sets BUSY, completes immediately or after delay)."
  (declare (type ttysimh d) (type u32 ch))
  (let* ((c (tty-clamp-ch ch))
         (dly (aref (ttysimh-delay-cfg d) c)))
    (declare (type u32 c dly))
    (setf (aref (ttysimh-done d) c) 0
          (aref (ttysimh-busy d) c) 1)
    (tty-update-irq d)
    (if (= dly 0)
        (tty-complete-ch d c)
        (setf (aref (ttysimh-delay-rem d) c) dly)))
  nil)

(defun ttysimh-clear-flag (d ch)
  (declare (type ttysimh d) (type u32 ch))
  (setf (aref (ttysimh-done d) (tty-clamp-ch ch)) 0)
  (tty-update-irq d)
  nil)

(defun ttysimh-set-flag (d ch)
  (declare (type ttysimh d) (type u32 ch))
  (setf (aref (ttysimh-done d) (tty-clamp-ch ch)) 1)
  (tty-update-irq d)
  nil)

(defun ttysimh-set-ie (d ch en)
  (declare (type ttysimh d) (type u32 ch en))
  (setf (aref (ttysimh-ie d) (tty-clamp-ch ch)) (if (/= en 0) 1 0))
  (tty-update-irq d)
  nil)

(defun ttysimh-set-delay (d ch cycles)
  (declare (type ttysimh d) (type u32 ch cycles))
  (setf (aref (ttysimh-delay-cfg d) (tty-clamp-ch ch)) cycles)
  nil)

(defun ttysimh-skip-flag-p (d ch)
  (declare (type ttysimh d) (type u32 ch))
  (if (/= (aref (ttysimh-done d) (tty-clamp-ch ch)) 0) 1 0))

(defun ttysimh-busy-p (d ch)
  (declare (type ttysimh d) (type u32 ch))
  (if (/= (aref (ttysimh-busy d) (tty-clamp-ch ch)) 0) 1 0))

(defun ttysimh-in-byte (d ch)
  "Read input buffer of channel CH and clear its DONE flag (KRB/RRB/etc.)."
  (declare (type ttysimh d) (type u32 ch))
  (let* ((c (tty-clamp-ch ch))
         (v (aref (ttysimh-buf d) c)))
    (declare (type u32 c v))
    (setf (aref (ttysimh-done d) c) 0)
    (tty-update-irq d)
    v))

(defun ttysimh-out-byte (d ch byte)
  "Write BYTE to output channel CH, push to output FIFO, and start transmit (TLS/PLS/etc.)."
  (declare (type ttysimh d) (type u32 ch byte))
  (let ((c (tty-clamp-ch ch))
        (b (logand byte #xFF)))
    (declare (type u32 c b))
    (setf (aref (ttysimh-buf d) c) (wrap 16 b))
    (tty-fifo-push d c b)
    (ttysimh-start d c))
  nil)

(defun ttysimh-feed-input (d ch byte)
  "Host/machine feeds BYTE into an input channel (TTI, PTR, CDR). Auto-latches if TTI idle."
  (declare (type ttysimh d) (type u32 ch byte))
  (let* ((c (tty-clamp-ch ch))
         (ok (tty-fifo-push d c byte)))
    (declare (type u32 c ok))
    ;; TTI raises DONE automatically on arrival if not already holding an unread key;
    ;; PTR/CDR complete if a Start was already waiting (busy=1).
    (when (and (/= ok 0)
               (or (and (= c +ttysimh-tti+) (= (aref (ttysimh-done d) c) 0))
                   (/= (aref (ttysimh-busy d) c) 0)))
      (if (= (aref (ttysimh-delay-cfg d) c) 0)
          (tty-complete-ch d c)
          (when (= (aref (ttysimh-delay-rem d) c) 0)
            (setf (aref (ttysimh-delay-rem d) c) (aref (ttysimh-delay-cfg d) c)))))
    ok))

(defun ttysimh-take-output (d ch)
  "Host/machine pops oldest byte emitted by output channel (TTO, PTP, LPT) -> byte + 256, or 0."
  (declare (type ttysimh d) (type u32 ch))
  (tty-fifo-pop d ch))

(defun ttysimh-queue-count (d ch)
  (declare (type ttysimh d) (type u32 ch))
  (aref (ttysimh-fifo-n d) (tty-clamp-ch ch)))

;;; ---- Declared 16-bit register interface -----------------------------------

(defun tty-ch-status (d ch)
  (declare (type ttysimh d) (type u32 ch))
  (let ((c (tty-clamp-ch ch)))
    (declare (type u32 c))
    (logior (if (/= (aref (ttysimh-done d) c) 0) +tty-st-done+ 0)
            (if (/= (aref (ttysimh-busy d) c) 0) +tty-st-busy+ 0)
            (if (/= (aref (ttysimh-ie d) c) 0) +tty-st-ie+ 0)
            (if (> (aref (ttysimh-fifo-n d) c) 0) +tty-st-avail+ 0))))

(defun tty-ch-ctrl (d ch v)
  (declare (type ttysimh d) (type u32 ch v))
  (let ((c (tty-clamp-ch ch)))
    (declare (type u32 c))
    (when (logbitp 0 v) (ttysimh-clear-flag d c))
    (when (logbitp 2 v) (ttysimh-set-ie d c 1))
    (when (logbitp 3 v) (ttysimh-set-ie d c 0))
    (when (logbitp 4 v) (ttysimh-set-flag d c))
    (when (logbitp 1 v) (ttysimh-start d c)))
  nil)

(defdevice ttysimh :size 32 :width 16 :state (ttysimh d :declared t))

(defdevreg ttysimh ch-stat (#x00 :count 6 :stride 4) :access :ro :read (tty-ch-status d i))
(defdevreg ttysimh ch-ctrl (#x00 :count 6 :stride 4) :access :wo :keep 0 :write ((tty-ch-ctrl d i v)))
(defdevreg ttysimh ch-din  (#x02 :count 6 :stride 4) :access :ro :read (ttysimh-in-byte d i) :read-acts t)
(defdevreg ttysimh ch-dout (#x02 :count 6 :stride 4) :access :wo :keep 0 :write ((ttysimh-out-byte d i v)))
(defdevreg ttysimh irq-sts #x18 :access :ro :read (wrap 16 (dev-irq d)))
(defdevreg ttysimh irq-mask #x1A :reset #x003F :keep #x003F :write ((tty-update-irq d)))

(define-device-access ttysimh)

(defun ttysimh-reset (d)
  (declare (type ttysimh d))
  (dev-reset d)
  (ttysimh-registers-reset d)
  (dotimes (c +ttysimh-channels+)
    (setf (aref (ttysimh-done d) c) 0
          (aref (ttysimh-busy d) c) 0
          (aref (ttysimh-ie d) c) 1
          (aref (ttysimh-buf d) c) 0
          (aref (ttysimh-delay-rem d) c) 0
          (aref (ttysimh-fifo-h d) c) 0
          (aref (ttysimh-fifo-n d) c) 0))
  nil)

(defun ttysimh-tick (d cycles)
  (declare (type ttysimh d) (type u32 cycles))
  (dotimes (c +ttysimh-channels+)
    (let ((rem (aref (ttysimh-delay-rem d) c)))
      (declare (type u32 rem))
      (when (> rem 0)
        (if (<= rem cycles)
            (progn (setf (aref (ttysimh-delay-rem d) c) 0)
                   (tty-complete-ch d c))
            (setf (aref (ttysimh-delay-rem d) c) (- rem cycles))))))
  nil)

(defun ttysimh-irq-p (d)
  (declare (type ttysimh d))
  (if (/= (dev-irq d) 0) 1 0))
