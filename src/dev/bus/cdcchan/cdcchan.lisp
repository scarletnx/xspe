;;;; cdcchan.lisp - CDC 6000 / Cyber 170 / 180 12-bit PPU I/O channel controller & 3000/1604 multiplexer.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Modelled from [SIMH] and Control Data 6000 / Cyber 170 Hardware Reference
;;;; Manual (60420000) & CDC 3000 / 1604 I/O Channel Reference *(unverified:
;;;; details from memory)*.
;;;;
;;;; Channels 00..37 octal (0..31):
;;;;   - ACN: Activate channel (sets ACTIVE, clears ERROR)
;;;;   - DCN: Disconnect channel (clears ACTIVE and FULL)
;;;;   - FAN: Function word out (sets ACTIVE, loads 12-bit FUNC, sets FLAG)
;;;;   - IAN: Input word from channel (reads DATA, clears FULL)
;;;;   - OAN: Output word to channel (loads DATA masked to channel width, sets FULL)
;;;;   - AJM / IJM / FJM / EJM: test ACTIVE / FULL flags.

(in-package :dev.bus.cdcchan)

(defconstant +cdcchan-count+ 32)        ; channels 00..37 octal

;; Channel widths
(defconstant +cdcchan-w12+ 12)
(defconstant +cdcchan-w24+ 24)
(defconstant +cdcchan-w48+ 48)

;; Channel status bit flags
(defconstant +cdcchan-st-active+ #x01)
(defconstant +cdcchan-st-full+ #x02)
(defconstant +cdcchan-st-flag+ #x04)
(defconstant +cdcchan-st-error+ #x08)
(defconstant +cdcchan-st-parity+ #x10)
(defconstant +cdcchan-st-irq+ #x20)

(defmacro cdc-arr (type n init)
  `(make-array ,n :element-type ',type :initial-element ,init))

(defstruct (cdcchan (:include dev))
  ;; Declared register backing slots (for selected channel)
  (sel 0 :type u32)                     ; selected channel 0..31 (00..37 octal)
  (ctrl 0 :type u32)                    ; bit 0: global IRQ enable, bit 1: odd-parity check enable
  (irq-mask #xFFFFFFFF :type u32)       ; per-channel IRQ enable mask
  ;; Per-channel arrays (32 channels)
  (active (cdc-arr u8 32 0) :type (simple-array u8 (32)))
  (full (cdc-arr u8 32 0) :type (simple-array u8 (32)))
  (flag (cdc-arr u8 32 0) :type (simple-array u8 (32)))
  (err (cdc-arr u8 32 0) :type (simple-array u8 (32)))
  (width (cdc-arr u8 32 12) :type (simple-array u8 (32)))
  (equip (cdc-arr u8 32 0) :type (simple-array u8 (32)))
  (irq-pend (cdc-arr u8 32 0) :type (simple-array u8 (32)))
  (func (cdc-arr u16 32 0) :type (simple-array u16 (32)))
  (data (cdc-arr u64 32 0) :type (simple-array u64 (32)))
  (timeout (cdc-arr u32 32 0) :type (simple-array u32 (32))))

(declaim (type cdcchan *cdcchan*))
(defparameter *cdcchan* (make-cdcchan))

(defun cdcchan-mask-for (w)
  (declare (type u32 w))
  (cond ((= w +cdcchan-w48+) #xFFFFFFFFFFFF)
        ((= w +cdcchan-w24+) #xFFFFFF)
        (t #xFFF)))

(defun cdcchan-parity (word)
  "Compute odd parity bit (1 if popcount of WORD is even, 0 if odd) for 48-bit CDC channel check."
  (declare (type u64 word))
  (let ((x word)
        (p 0))
    (declare (type u64 x) (type u32 p))
    (dotimes (i 48)
      (setq p (logxor p (logand x 1))
            x (ash x -1)))
    (logxor p 1)))

(defun cdcchan-update-irq (c)
  (declare (type cdcchan c))
  (let ((bits 0)
        (mask (cdcchan-irq-mask c)))
    (declare (type u32 bits mask))
    (when (logbitp 0 (cdcchan-ctrl c))
      (dotimes (ch +cdcchan-count+)
        (when (and (/= (aref (cdcchan-irq-pend c) ch) 0) (logbitp ch mask))
          (setq bits (logior bits (ash 1 ch))))))
    (setf (dev-irq c) bits))
  nil)

(defun cdcchan-set-width (c ch width)
  "Configure channel CH width (12, 24, or 48 bits)."
  (declare (type cdcchan c) (type u32 ch width))
  (let ((k (logand ch 31))
        (w (cond ((= width 48) +cdcchan-w48+)
                 ((= width 24) +cdcchan-w24+)
                 (t +cdcchan-w12+))))
    (declare (type u32 k w))
    (setf (aref (cdcchan-width c) k) (wrap 8 w)))
  nil)

(defun cdcchan-set-equip (c ch equip-id)
  (declare (type cdcchan c) (type u32 ch equip-id))
  (setf (aref (cdcchan-equip c) (logand ch 31)) (wrap 8 equip-id))
  nil)

(defun cdcchan-set-flag (c ch val)
  (declare (type cdcchan c) (type u32 ch val))
  (let ((k (logand ch 31)))
    (declare (type u32 k))
    (setf (aref (cdcchan-flag c) k) (if (/= val 0) 1 0))
    (when (/= val 0)
      (setf (aref (cdcchan-irq-pend c) k) 1)
      (cdcchan-update-irq c)))
  nil)

(defun cdcchan-set-irq-en (c ch en)
  (declare (type cdcchan c) (type u32 ch en))
  (let ((k (logand ch 31)))
    (declare (type u32 k))
    (if (/= en 0)
        (setf (cdcchan-irq-mask c) (logior (cdcchan-irq-mask c) (ash 1 k)))
        (setf (cdcchan-irq-mask c) (logand (cdcchan-irq-mask c) (wrap 32 (lognot (ash 1 k))))))
    (cdcchan-update-irq c))
  nil)

;;; ---- PPU / 3000 / 1604 Channel Operations ---------------------------------

(defun cdcchan-acn (c ch)
  "Activate channel CH (PPU ACN)."
  (declare (type cdcchan c) (type u32 ch))
  (let ((k (logand ch 31)))
    (declare (type u32 k))
    (setf (aref (cdcchan-active c) k) 1
          (aref (cdcchan-err c) k) 0))
  nil)

(defun cdcchan-dcn (c ch)
  "Disconnect channel CH (PPU DCN)."
  (declare (type cdcchan c) (type u32 ch))
  (let ((k (logand ch 31)))
    (declare (type u32 k))
    (setf (aref (cdcchan-active c) k) 0
          (aref (cdcchan-full c) k) 0
          (aref (cdcchan-irq-pend c) k) 0)
    (cdcchan-update-irq c))
  nil)

(defun cdcchan-fan (c ch func-word)
  "Send 12-bit function word FUNC-WORD on channel CH (PPU FAN): activates channel and latches function."
  (declare (type cdcchan c) (type u32 ch func-word))
  (let ((k (logand ch 31))
        (fw (logand func-word #xFFF)))
    (declare (type u32 k fw))
    (setf (aref (cdcchan-active c) k) 1
          (aref (cdcchan-func c) k) (wrap 16 fw)
          (aref (cdcchan-flag c) k) 1
          (aref (cdcchan-err c) k) 0
          (aref (cdcchan-irq-pend c) k) 1)
    (cdcchan-update-irq c))
  nil)

(defun cdcchan-oan (c ch word)
  "PPU/CPU outputs WORD to channel CH (OAN): masks to channel width and sets FULL."
  (declare (type cdcchan c) (type u32 ch) (type u64 word))
  (let* ((k (logand ch 31))
         (mask (cdcchan-mask-for (aref (cdcchan-width c) k)))
         (val (logand word mask)))
    (declare (type u32 k) (type u64 mask val))
    (setf (aref (cdcchan-data c) k) val
          (aref (cdcchan-full c) k) 1)
    (when (= (aref (cdcchan-active c) k) 0)
      (setf (aref (cdcchan-err c) k) 1)))
  nil)

(defun cdcchan-ian (c ch)
  "PPU/CPU inputs word from channel CH (IAN): returns DATA masked to width and clears FULL."
  (declare (type cdcchan c) (type u32 ch))
  (let* ((k (logand ch 31))
         (mask (cdcchan-mask-for (aref (cdcchan-width c) k)))
         (val (logand (aref (cdcchan-data c) k) mask)))
    (declare (type u32 k) (type u64 mask val))
    (setf (aref (cdcchan-full c) k) 0
          (aref (cdcchan-irq-pend c) k) 0)
    (cdcchan-update-irq c)
    val))

(defun cdcchan-dev-put (c ch word)
  "External peripheral places WORD on channel CH and sets FULL (ready for PPU IAN)."
  (declare (type cdcchan c) (type u32 ch) (type u64 word))
  (let* ((k (logand ch 31))
         (mask (cdcchan-mask-for (aref (cdcchan-width c) k))))
    (declare (type u32 k) (type u64 mask))
    (setf (aref (cdcchan-data c) k) (logand word mask)
          (aref (cdcchan-full c) k) 1
          (aref (cdcchan-irq-pend c) k) 1)
    (cdcchan-update-irq c))
  nil)

(defun cdcchan-dev-take (c ch)
  "External peripheral takes WORD from channel CH and clears FULL (ready for next PPU OAN)."
  (declare (type cdcchan c) (type u32 ch))
  (let* ((k (logand ch 31))
         (mask (cdcchan-mask-for (aref (cdcchan-width c) k)))
         (val (logand (aref (cdcchan-data c) k) mask)))
    (declare (type u32 k) (type u64 mask val))
    (setf (aref (cdcchan-full c) k) 0)
    val))

(defun cdcchan-active-p (c ch)
  (declare (type cdcchan c) (type u32 ch))
  (aref (cdcchan-active c) (logand ch 31)))

(defun cdcchan-full-p (c ch)
  (declare (type cdcchan c) (type u32 ch))
  (aref (cdcchan-full c) (logand ch 31)))

(defun cdcchan-empty-p (c ch)
  (declare (type cdcchan c) (type u32 ch))
  (if (= (aref (cdcchan-full c) (logand ch 31)) 0) 1 0))

(defun cdcchan-func-word (c ch)
  (declare (type cdcchan c) (type u32 ch))
  (aref (cdcchan-func c) (logand ch 31)))

(defun cdcchan-status (c ch)
  "Packed status word for channel CH (active/full/flag/error/parity/irq/width/equip)."
  (declare (type cdcchan c) (type u32 ch))
  (let* ((k (logand ch 31))
         (par (cdcchan-parity (aref (cdcchan-data c) k))))
    (declare (type u32 k par))
    (logior (if (/= (aref (cdcchan-active c) k) 0) +cdcchan-st-active+ 0)
            (if (/= (aref (cdcchan-full c) k) 0) +cdcchan-st-full+ 0)
            (if (/= (aref (cdcchan-flag c) k) 0) +cdcchan-st-flag+ 0)
            (if (/= (aref (cdcchan-err c) k) 0) +cdcchan-st-error+ 0)
            (if (/= par 0) +cdcchan-st-parity+ 0)
            (if (/= (aref (cdcchan-irq-pend c) k) 0) +cdcchan-st-irq+ 0)
            (ash (aref (cdcchan-width c) k) 8)
            (ash (aref (cdcchan-equip c) k) 16))))

;;; ---- Declared register interface ------------------------------------------

(defun cdcchan-sel-ch (c)
  (declare (type cdcchan c))
  (logand (cdcchan-sel c) 31))

(defun cdcchan-cmd-exec (c v)
  "Command register on selected channel: 1=ACN, 2=DCN, 3=FAN (bits 15:4), 4=clear flag/err."
  (declare (type cdcchan c) (type u32 v))
  (let ((ch (cdcchan-sel-ch c))
        (op (logand v #x0F)))
    (declare (type u32 ch op))
    (cond ((= op 1) (cdcchan-acn c ch))
          ((= op 2) (cdcchan-dcn c ch))
          ((= op 3) (cdcchan-fan c ch (logand (ash v -4) #xFFF)))
          ((= op 4) (setf (aref (cdcchan-flag c) ch) 0 (aref (cdcchan-err c) ch) 0))))
  nil)

(defun cdcchan-active-mask (c)
  (declare (type cdcchan c))
  (let ((m 0))
    (declare (type u32 m))
    (dotimes (i +cdcchan-count+)
      (when (/= (aref (cdcchan-active c) i) 0) (setq m (logior m (ash 1 i)))))
    m))

(defun cdcchan-full-mask (c)
  (declare (type cdcchan c))
  (let ((m 0))
    (declare (type u32 m))
    (dotimes (i +cdcchan-count+)
      (when (/= (aref (cdcchan-full c) i) 0) (setq m (logior m (ash 1 i)))))
    m))

(defdevice cdcchan :size 64 :width 32 :state (cdcchan c :declared t))

(defdevreg cdcchan sel      #x00 :keep #x1F)
(defdevreg cdcchan status   #x04 :access :ro :read (cdcchan-status c (cdcchan-sel-ch c)))
(defdevreg cdcchan func-in  #x08 :access :ro :read (cdcchan-func-word c (cdcchan-sel-ch c)))
(defdevreg cdcchan func-out #x08 :access :wo :keep 0 :write ((cdcchan-fan c (cdcchan-sel-ch c) v)))
(defdevreg cdcchan data-lo  #x0C :access :ro :read (wrap 32 (cdcchan-ian c (cdcchan-sel-ch c))) :read-acts t)
(defdevreg cdcchan data-wr  #x0C :access :wo :keep 0
  :write ((cdcchan-oan c (cdcchan-sel-ch c) (logior (logand (aref (cdcchan-data c) (cdcchan-sel-ch c)) #xFFFF00000000) v))))
(defdevreg cdcchan data-hi  #x10 :access :ro :read (wrap 32 (ash (aref (cdcchan-data c) (cdcchan-sel-ch c)) -32)))
(defdevreg cdcchan data-whi #x10 :access :wo :keep 0
  :write ((let ((k (cdcchan-sel-ch c)))
            (declare (type u32 k))
            (setf (aref (cdcchan-data c) k)
                  (logior (logand (aref (cdcchan-data c) k) #xFFFFFFFF)
                          (ash (logand v #xFFFF) 32))))))
(defdevreg cdcchan cmd      #x14 :access :wo :keep 0 :write ((cdcchan-cmd-exec c v)))
(defdevreg cdcchan ctrl     #x18 :keep #x03 :write ((cdcchan-update-irq c)))
(defdevreg cdcchan irq-mask #x1C :reset #xFFFFFFFF :write ((cdcchan-update-irq c)))
(defdevreg cdcchan act-bits #x20 :access :ro :read (cdcchan-active-mask c))
(defdevreg cdcchan ful-bits #x24 :access :ro :read (cdcchan-full-mask c))

(define-device-access cdcchan)

;;; ---- Bus adapter map (DEFBUSMAP) for 32 channel slots + ctrl regs ---------

(defun cdcchan-slot-read (c ch off)
  "Read register OFF (0=data-lo, 4=data-hi, 8=func, 12=status) of channel CH."
  (declare (type cdcchan c) (type u32 ch off))
  (let ((r (logand (ash off -2) 3)))
    (declare (type u32 r))
    (cond ((= r 0) (wrap 32 (cdcchan-ian c ch)))
          ((= r 1) (wrap 32 (ash (aref (cdcchan-data c) (logand ch 31)) -32)))
          ((= r 2) (cdcchan-func-word c ch))
          (t (cdcchan-status c ch)))))

(defun cdcchan-slot-write (c ch off v)
  "Write register OFF (0=data-lo/OAN, 4=data-hi, 8=FAN, 12=ACN/DCN) of channel CH."
  (declare (type cdcchan c) (type u32 ch off v))
  (let ((r (logand (ash off -2) 3))
        (k (logand ch 31)))
    (declare (type u32 r k))
    (cond ((= r 0) (cdcchan-oan c k v))
          ((= r 1) (setf (aref (cdcchan-data c) k)
                         (logior (logand (aref (cdcchan-data c) k) #xFFFFFFFF)
                                 (ash (logand v #xFFFF) 32))))
          ((= r 2) (cdcchan-fan c k v))
          (t (if (logbitp 0 v) (cdcchan-acn c k) (cdcchan-dcn c k)))))
  nil)

(defbusmap cdcchan-bus (:bits 12 :sizes (8 16 32) :order :le :open 0)
  (chan 0 16 :count 32 :stride 16
        :read (cdcchan-slot-read *cdcchan* i off)
        :write (cdcchan-slot-write *cdcchan* i off v))
  (ctrl #x200 64
        :read (cdcchan-read *cdcchan* off)
        :write (cdcchan-write *cdcchan* off v)))

(defun cdcchan-reset (c)
  (declare (type cdcchan c))
  (dev-reset c)
  (cdcchan-registers-reset c)
  (dotimes (i +cdcchan-count+)
    (setf (aref (cdcchan-active c) i) 0
          (aref (cdcchan-full c) i) 0
          (aref (cdcchan-flag c) i) 0
          (aref (cdcchan-err c) i) 0
          (aref (cdcchan-width c) i) +cdcchan-w12+
          (aref (cdcchan-equip c) i) 0
          (aref (cdcchan-irq-pend c) i) 0
          (aref (cdcchan-func c) i) 0
          (aref (cdcchan-data c) i) 0
          (aref (cdcchan-timeout c) i) 0))
  nil)

(defun cdcchan-tick (c cycles)
  (declare (type cdcchan c) (type u32 cycles))
  (dotimes (i +cdcchan-count+)
    (let ((tmo (aref (cdcchan-timeout c) i)))
      (declare (type u32 tmo))
      (when (> tmo 0)
        (if (<= tmo cycles)
            (progn
              (setf (aref (cdcchan-timeout c) i) 0
                    (aref (cdcchan-err c) i) 1)
              (cdcchan-update-irq c))
            (setf (aref (cdcchan-timeout c) i) (- tmo cycles))))))
  nil)

(defun cdcchan-irq-p (c)
  (declare (type cdcchan c))
  (if (/= (dev-irq c) 0) 1 0))
