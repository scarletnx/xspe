;;;; dev.lisp - Nios II board peripherals: Altera Interval Timer, JTAG UART, Avalon UART, 16550A & SysID.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Described from [ALTERAIP] (Ch. 13 JTAG UART, Ch. 14 UART, Ch. 27 Interval
;;;; Timer, Ch. 29 System ID) and [PC16550D].

(in-package :sys.nios2b)

(defconstant +tcm-backing+ #x00000000) ; 64 KiB on-chip TCM backing
(defconstant +ram-backing+ #x08000000) ; 64 MiB DDR3/SDRAM backing

(declaim (type nios2 *cpu*)
         (type uart *n2-16550*)
         (type u64 *n2-cycles* *n2-insns* *n2-frames* *n2-tx-chars*)
         (type u32 *n2-status* *n2-unmapped* *n2-entry*)
         (type u8 *n2-stop*))

(defparameter *cpu* (make-nios2))
(defparameter *n2-16550* (make-uart))
(defparameter *n2-cycles* 0)
(defparameter *n2-insns* 0)
(defparameter *n2-frames* 0)
(defparameter *n2-tx-chars* 0)
(defparameter *n2-status* 0)
(defparameter *n2-unmapped* 0)
(defparameter *n2-entry* 0)
(defparameter *n2-stop* 0)

;;; ---- Altera Interval Timer ([ALTERAIP] Ch. 27) -----------------------------

(declaim (type u32 *at-status* *at-ctrl* *at-period* *at-cnt* *at-snap*))
(defparameter *at-status* 0) ; bit 0 = TO, bit 1 = RUN
(defparameter *at-ctrl* 0)   ; bit 0 = ITO, bit 1 = CONT, bit 2 = START, bit 3 = STOP
(defparameter *at-period* #xFFFF)
(defparameter *at-cnt* #xFFFF)
(defparameter *at-snap* 0)

(defun atmr-sync-irq ()
  (let ((irq (with-machine-model (nios2b) (model-value :timer-irq))))
    (declare (type u8 irq))
    (if (and (logbitp 0 *at-status*) (logbitp 0 *at-ctrl*))
        (n2-raise-irq *cpu* irq)
        (n2-clear-irq *cpu* irq)))
  nil)

(defun atmr-read (off bytes)
  (declare (type u32 off bytes) (ignorable bytes))
  (case (logand off #x1C)
    (#x00 *at-status*)
    (#x04 *at-ctrl*)
    (#x08 (ldb (byte 16 0) *at-period*))
    (#x0C (ldb (byte 16 16) *at-period*))
    (#x10 (ldb (byte 16 0) *at-snap*))
    (#x14 (ldb (byte 16 16) *at-snap*))
    (t 0)))

(defun atmr-write (off bytes v)
  (declare (type u32 off bytes v) (ignorable bytes))
  (case (logand off #x1C)
    (#x00 ; Writing 0 to STATUS.TO clears timeout flag
     (when (= (logand v 1) 0)
       (setq *at-status* (logandc2 *at-status* 1))
       (atmr-sync-irq)))
    (#x04
     (setq *at-ctrl* (logand v 3))
     (when (logbitp 3 v) (setq *at-status* (logandc2 *at-status* 2))) ; STOP
     (when (logbitp 2 v) (setq *at-status* (logior *at-status* 2)))   ; START
     (atmr-sync-irq))
    (#x08 (setq *at-period* (dpb (logand v #xFFFF) (byte 16 0) *at-period*)
                *at-cnt* *at-period*))
    (#x0C (setq *at-period* (dpb (logand v #xFFFF) (byte 16 16) *at-period*)
                *at-cnt* *at-period*))
    ((#x10 #x14) (setq *at-snap* *at-cnt*))
    (t nil))
  nil)

(defun atmr-tick (cycles)
  (declare (type u32 cycles))
  (when (logbitp 1 *at-status*) ; RUN
    (if (<= *at-cnt* cycles)
        (progn
          (setq *at-status* (logior *at-status* 1)) ; TO
          (if (logbitp 1 *at-ctrl*) ; CONT
              (setq *at-cnt* *at-period*)
              (setq *at-cnt* 0 *at-status* (logandc2 *at-status* 2)))
          (atmr-sync-irq))
        (setq *at-cnt* (wrap 32 (- *at-cnt* cycles)))))
  nil)

;;; ---- Altera JTAG UART ([ALTERAIP] Ch. 13) ----------------------------------

(declaim (type u32 *jtag-ctrl*)
         (type (simple-array u8 (64)) *jtag-rx*)
         (type u8 *jtag-rxh* *jtag-rxn*))
(defparameter *jtag-ctrl* 0)
(defparameter *jtag-rx* (make-array 64 :element-type 'u8 :initial-element 0))
(defparameter *jtag-rxh* 0)
(defparameter *jtag-rxn* 0)

(defun jtag-sync-irq ()
  (let ((irq (with-machine-model (nios2b) (model-value :jtag-irq)))
        (ri (and (logbitp 0 *jtag-ctrl*) (> *jtag-rxn* 0)))
        (wi (logbitp 1 *jtag-ctrl*)))
    (declare (type u8 irq))
    (if (or ri wi)
        (n2-raise-irq *cpu* irq)
        (n2-clear-irq *cpu* irq)))
  nil)

(defun jtag-read (off bytes)
  (declare (type u32 off bytes) (ignorable bytes))
  (case (logand off #x04)
    (#x00 (if (= *jtag-rxn* 0)
              0
              (let ((b (aref *jtag-rx* *jtag-rxh*))
                    (rem (- *jtag-rxn* 1)))
                (setq *jtag-rxh* (logand (+ *jtag-rxh* 1) 63)
                      *jtag-rxn* rem)
                (jtag-sync-irq)
                (logior b #x8000 (ash rem 16))))) ; RVALID=bit 15, RAVAIL=bits 31:16
    (t (logior (ash 64 16)                        ; WSPACE=64
               (logand *jtag-ctrl* #x0403)
               (if (and (logbitp 0 *jtag-ctrl*) (> *jtag-rxn* 0)) #x100 0)
               (if (logbitp 1 *jtag-ctrl*) #x200 0)))))

(defun jtag-write (off bytes v)
  (declare (type u32 off bytes v) (ignorable bytes))
  (case (logand off #x04)
    (#x00 (host-write-char (logand v #xFF))
          (setq *n2-tx-chars* (wrap 64 (+ *n2-tx-chars* 1))
                *jtag-ctrl* (logior *jtag-ctrl* #x400)) ; AC bit 10
          (jtag-sync-irq))
    (t (let ((ac (if (logbitp 10 v) 0 (logand *jtag-ctrl* #x400))))
         (setq *jtag-ctrl* (logior (logand v 3) ac))
         (jtag-sync-irq))))
  nil)

;;; ---- Altera 16550A UART (10m50-ghrd, stride 4 over dev.io.uart) ------------

(defun n2-16550-read (off bytes)
  (declare (type u32 off bytes) (ignorable bytes))
  (uart-read *n2-16550* (logand (ash off -2) 7)))

(defun n2-16550-write (off bytes v)
  (declare (type u32 off bytes v) (ignorable bytes))
  (uart-write *n2-16550* (logand (ash off -2) 7) (logand v #xFF))
  (let ((sent (uart-take-sent *n2-16550*)))
    (declare (type u32 sent))
    (when (/= sent 0)
      (host-write-char (logand sent #xFF))
      (setq *n2-tx-chars* (wrap 64 (+ *n2-tx-chars* 1)))))
  (let ((irq (with-machine-model (nios2b) (model-value :uart-irq))))
    (if (/= (uart-line *n2-16550*) 0)
        (n2-raise-irq *cpu* irq)
        (n2-clear-irq *cpu* irq)))
  nil)

;;; ---- Altera Avalon UART (nommu, [ALTERAIP] Ch. 14) -------------------------

(declaim (type u32 *au-ctrl* *au-div*))
(defparameter *au-ctrl* 0)
(defparameter *au-div* 0)

(defun auart-read (off bytes)
  (declare (type u32 off bytes) (ignorable bytes))
  (case (logand off #x1C)
    (#x00 0)        ; RXDATA
    (#x08 #x0060)   ; STATUS: TRDY (bit 6) | TMT (bit 5)
    (#x0C *au-ctrl*)
    (#x10 *au-div*)
    (t 0)))

(defun auart-write (off bytes v)
  (declare (type u32 off bytes v) (ignorable bytes))
  (case (logand off #x1C)
    (#x04 (host-write-char (logand v #xFF))
          (setq *n2-tx-chars* (wrap 64 (+ *n2-tx-chars* 1))))
    (#x0C (setq *au-ctrl* v))
    (#x10 (setq *au-div* v))
    (t nil))
  nil)

;;; ---- Altera System ID ([ALTERAIP] Ch. 29) ----------------------------------

(defun sysid-read (off bytes)
  (declare (type u32 off bytes) (ignorable bytes))
  (if (= (logand off 4) 0) #x00000000 #x57000000))

(defun sysid-write (off bytes v)
  (declare (type u32 off bytes v) (ignore off bytes v))
  nil)

(defun n2b-dev-reset ()
  (setq *at-status* 0 *at-ctrl* 0 *at-period* #xFFFF *at-cnt* #xFFFF *at-snap* 0
        *jtag-ctrl* 0 *jtag-rxh* 0 *jtag-rxn* 0
        *au-ctrl* 0 *au-div* 0
        *n2-tx-chars* 0 *n2-unmapped* 0)
  (uart-reset *n2-16550*)
  nil)
