;;;; dev.lisp - LatticeMico32 and Milkymist One SoC peripherals: UART, Timers, SysCtl & CFI Flash.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Described from [LM32SYS] and [MILKYMIST].

(in-package :sys.lm32b)

(defconstant +flash-backing+ #x00000000) ; 32 MiB CFI Flash backing
(defconstant +ram-backing+   #x04000000) ; 64 MiB SDRAM backing
(defconstant +flash-size+    #x02000000)

(declaim (type lm32 *cpu*)
         (type pflash *lm-flash*)
         (type u64 *lm-cycles* *lm-insns* *lm-frames* *lm-tx-chars*)
         (type u32 *lm-status* *lm-unmapped* *lm-entry*)
         (type u8 *lm-stop*))

(defparameter *cpu* (make-lm32))
(defparameter *lm-flash* (make-pflash))
(defparameter *lm-cycles* 0)
(defparameter *lm-insns* 0)
(defparameter *lm-frames* 0)
(defparameter *lm-tx-chars* 0)
(defparameter *lm-status* 0)
(defparameter *lm-unmapped* 0)
(defparameter *lm-entry* #x08000000)
(defparameter *lm-stop* 0)

;;; ---- LatticeMico32 UART (16550-style word-aligned regs) [LM32SYS] ----------

(declaim (type u32 *lu-ier* *lu-lcr* *lu-mcr* *lu-div*))
(defparameter *lu-ier* 0)
(defparameter *lu-lcr* 0)
(defparameter *lu-mcr* 0)
(defparameter *lu-div* 0)

(defun lu-sync-irq ()
  (let ((irq (with-machine-model (lm32b) (model-value :uart-irq))))
    (if (logbitp 1 *lu-ier*)
        (lm32-raise-irq *cpu* irq)
        (lm32-clear-irq *cpu* irq)))
  nil)

(defun lmuart-read (off bytes)
  (declare (type u32 off bytes) (ignorable bytes))
  (case (logand off #x1C)
    (#x00 0)        ; RBR
    (#x04 *lu-ier*)
    (#x08 (if (logbitp 1 *lu-ier*) #x02 #x01)) ; IIR
    (#x0C *lu-lcr*)
    (#x10 *lu-mcr*)
    (#x14 #x60)     ; LSR: THRE | TEMT
    (#x18 #xB0)     ; MSR
    (#x1C *lu-div*)
    (t 0)))

(defun lmuart-write (off bytes v)
  (declare (type u32 off bytes v) (ignorable bytes))
  (case (logand off #x1C)
    (#x00 (host-write-char (logand v #xFF))
          (setq *lm-tx-chars* (wrap 64 (+ *lm-tx-chars* 1)))
          (lu-sync-irq))
    (#x04 (setq *lu-ier* (logand v #x0F)) (lu-sync-irq))
    (#x0C (setq *lu-lcr* (logand v #xFF)))
    (#x10 (setq *lu-mcr* (logand v #xFF)))
    (#x1C (setq *lu-div* (logand v #xFFFF)))
    (t nil))
  nil)

;;; ---- LatticeMico32 Timer (3 instances: Timer0..2) [LM32SYS] ----------------

(declaim (type (simple-array u32 (3)) *lt-sr* *lt-cr* *lt-period* *lt-snap*))
(defparameter *lt-sr*     (make-array 3 :element-type 'u32 :initial-element 0))
(defparameter *lt-cr*     (make-array 3 :element-type 'u32 :initial-element 0))
(defparameter *lt-period* (make-array 3 :element-type 'u32 :initial-element #xFFFF))
(defparameter *lt-snap*   (make-array 3 :element-type 'u32 :initial-element #xFFFF))

(defun lt-irq-num (idx)
  (declare (type u8 idx))
  (case idx
    (0 (with-machine-model (lm32b) (model-value :timer0-irq)))
    (1 (with-machine-model (lm32b) (model-value :timer1-irq)))
    (t (with-machine-model (lm32b) (model-value :timer2-irq)))))

(defun lt-sync-irq (idx)
  (declare (type u8 idx))
  (let ((irq (lt-irq-num idx)))
    (if (and (logbitp 0 (aref *lt-sr* idx)) (logbitp 0 (aref *lt-cr* idx)))
        (lm32-raise-irq *cpu* irq)
        (lm32-clear-irq *cpu* irq)))
  nil)

(defun lmtmr-read (idx off bytes)
  (declare (type u8 idx) (type u32 off bytes) (ignorable bytes))
  (case (logand off #x0C)
    (#x00 (aref *lt-sr* idx))
    (#x04 (aref *lt-cr* idx))
    (#x08 (aref *lt-period* idx))
    (#x0C (aref *lt-snap* idx))
    (t 0)))

(defun lmtmr-write (idx off bytes v)
  (declare (type u8 idx) (type u32 off bytes v) (ignorable bytes))
  (case (logand off #x0C)
    (#x00 (when (= (logand v 1) 0)
            (setf (aref *lt-sr* idx) (logandc2 (aref *lt-sr* idx) 1))
            (lt-sync-irq idx)))
    (#x04 (setf (aref *lt-cr* idx) (logand v 3))
          (when (logbitp 3 v) (setf (aref *lt-sr* idx) (logandc2 (aref *lt-sr* idx) 2)))
          (when (logbitp 2 v) (setf (aref *lt-sr* idx) (logior (aref *lt-sr* idx) 2)))
          (lt-sync-irq idx))
    (#x08 (setf (aref *lt-period* idx) v (aref *lt-snap* idx) v))
    (t nil))
  nil)

(defun lmtmr-tick (cycles)
  (declare (type u32 cycles))
  (dotimes (i 3)
    (when (logbitp 1 (aref *lt-sr* i)) ; RUN
      (let ((cur (aref *lt-snap* i)))
        (declare (type u32 cur))
        (if (<= cur cycles)
            (progn
              (setf (aref *lt-sr* i) (logior (aref *lt-sr* i) 1)) ; TO
              (if (logbitp 1 (aref *lt-cr* i)) ; CONT
                  (setf (aref *lt-snap* i) (aref *lt-period* i))
                  (setf (aref *lt-snap* i) 0
                        (aref *lt-sr* i) (logandc2 (aref *lt-sr* i) 2)))
              (lt-sync-irq i))
            (setf (aref *lt-snap* i) (wrap 32 (- cur cycles)))))))
  nil)

;;; ---- LatticeMico32 SysCtl (test/shutdown register) -------------------------

(defun lmsys-read (off bytes)
  (declare (type u32 off bytes) (ignore off bytes))
  0)

(defun lmsys-write (off bytes v)
  (declare (type u32 off bytes v) (ignorable bytes))
  (when (= (logand off #x0C) 0)
    (setq *lm-stop* 1 *lm-status* v))
  nil)

;;; ---- Milkymist One UART (#x60000000) & SysCtl (#x60001000) [MILKYMIST] -----

(declaim (type u32 *mm-u-div* *mm-u-stat* *mm-u-ctrl*
               *mm-gpio-in* *mm-gpio-out* *mm-gpio-ien*)
         (type (simple-array u32 (2)) *mm-t-ctrl* *mm-t-cmp* *mm-t-cnt*))
(defparameter *mm-u-div* 0)
(defparameter *mm-u-stat* #x01) ; THRE
(defparameter *mm-u-ctrl* 0)
(defparameter *mm-gpio-in* 0)
(defparameter *mm-gpio-out* 0)
(defparameter *mm-gpio-ien* 0)
(defparameter *mm-t-ctrl* (make-array 2 :element-type 'u32 :initial-element 0))
(defparameter *mm-t-cmp*  (make-array 2 :element-type 'u32 :initial-element 0))
(defparameter *mm-t-cnt*  (make-array 2 :element-type 'u32 :initial-element 0))

(defun mmuart-read (off bytes)
  (declare (type u32 off bytes) (ignorable bytes))
  (case (logand off #x0C)
    (#x00 0) ; RXTX
    (#x04 *mm-u-div*)
    (#x08 *mm-u-stat*)
    (#x0C *mm-u-ctrl*)
    (t 0)))

(defun mmuart-write (off bytes v)
  (declare (type u32 off bytes v) (ignorable bytes))
  (case (logand off #x0C)
    (#x00 (host-write-char (logand v #xFF))
          (setq *lm-tx-chars* (wrap 64 (+ *lm-tx-chars* 1))
                *mm-u-stat* (logior *mm-u-stat* #x03)) ; THRE | TX_EVT
          (lm32-raise-irq *cpu* 1))
    (#x04 (setq *mm-u-div* (logand v #xFFFF)))
    (#x08 (setq *mm-u-stat* (logior #x01 (logandc2 *mm-u-stat* (logand v #x06)))))
    (#x0C (setq *mm-u-ctrl* v))
    (t nil))
  nil)

(defun mmsys-read (off bytes)
  (declare (type u32 off bytes) (ignorable bytes))
  (case (logand off #x7C)
    (#x00 *mm-gpio-in*)
    (#x04 *mm-gpio-out*)
    (#x08 *mm-gpio-ien*)
    (#x10 (aref *mm-t-ctrl* 0))
    (#x14 (aref *mm-t-cmp* 0))
    (#x18 (aref *mm-t-cnt* 0))
    (#x20 (aref *mm-t-ctrl* 1))
    (#x24 (aref *mm-t-cmp* 1))
    (#x28 (aref *mm-t-cnt* 1))
    (#x3C #x10014D31) ; Milkymist One System ID [MILKYMIST]
    (#x40 #x000000FF) ; Capabilities
    (t 0)))

(defun mmsys-write (off bytes v)
  (declare (type u32 off bytes v) (ignorable bytes))
  (case (logand off #x7C)
    (#x04 (setq *mm-gpio-out* v))
    (#x08 (setq *mm-gpio-ien* v))
    (#x10 (setf (aref *mm-t-ctrl* 0) (logand v 3)))
    (#x14 (setf (aref *mm-t-cmp* 0) v))
    (#x18 (setf (aref *mm-t-cnt* 0) v))
    (#x20 (setf (aref *mm-t-ctrl* 1) (logand v 3)))
    (#x24 (setf (aref *mm-t-cmp* 1) v))
    (#x28 (setf (aref *mm-t-cnt* 1) v))
    (#x3C (when (= v #x00000001) (setq *lm-stop* 1))) ; System reset
    (t nil))
  nil)

(defun mmsys-tick (cycles)
  (declare (type u32 cycles))
  (dotimes (i 2)
    (let ((ctrl (aref *mm-t-ctrl* i)))
      (declare (type u32 ctrl))
      (when (logbitp 0 ctrl) ; EN
        (let ((nxt (wrap 32 (+ (aref *mm-t-cnt* i) cycles)))
              (cmp (aref *mm-t-cmp* i)))
          (declare (type u32 nxt cmp))
          (if (and (> cmp 0) (>= nxt cmp))
              (progn
                (setf (aref *mm-t-cnt* i) 0)
                (unless (logbitp 1 ctrl) ; AUTORESTART=0 -> stop
                  (setf (aref *mm-t-ctrl* i) (logandc2 ctrl 1)))
                (lm32-raise-irq *cpu* (+ 2 i)))
              (setf (aref *mm-t-cnt* i) nxt))))))
  nil)

;;; ---- CFI Flash wrapper (dev.storage.pflash) --------------------------------

(defun lmflash-read (off bytes)
  (declare (type u32 off bytes))
  (pflash-read *lm-flash* off bytes))

(defun lmflash-write (off bytes v)
  (declare (type u32 off bytes v))
  (pflash-write *lm-flash* off bytes v)
  nil)

(defun lmb-dev-reset ()
  (setq *lu-ier* 0 *lu-lcr* 0 *lu-mcr* 0 *lu-div* 0
        *mm-u-div* 0 *mm-u-stat* #x01 *mm-u-ctrl* 0
        *mm-gpio-in* 0 *mm-gpio-out* 0 *mm-gpio-ien* 0
        *lm-tx-chars* 0 *lm-unmapped* 0)
  (dotimes (i 3)
    (setf (aref *lt-sr* i) 0 (aref *lt-cr* i) 0
          (aref *lt-period* i) #xFFFF (aref *lt-snap* i) #xFFFF))
  (dotimes (i 2)
    (setf (aref *mm-t-ctrl* i) 0 (aref *mm-t-cmp* i) 0 (aref *mm-t-cnt* i) 0))
  (pflash-attach *lm-flash* +flash-backing+ +flash-size+ 0)
  (pflash-reset *lm-flash*)
  nil)
