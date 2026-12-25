;;;; dev.lisp - Axis ETRAX FS peripherals: PIC, Timer0/1, SER0 UART, NAND/GPIO and Ethernet MAC.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Described from [ETRAXFS]. QEMU axis-dev88 peripheral register offsets and
;;;; IRQ routing *(unverified)* ([QEMU]).

(in-package :sys.axisb)

(defconstant +flash-backing+ #x00000000) ; 8 MiB NOR Flash backing
(defconstant +sram-backing+  #x01000000) ; 128 KiB internal SRAM backing
(defconstant +ram-backing+   #x04000000) ; 64 MiB DDR SDRAM backing

(declaim (type cris *cpu*)
         (type u64 *ax-cycles* *ax-insns* *ax-frames* *ax-tx-chars*)
         (type u32 *ax-status* *ax-unmapped* *ax-entry*)
         (type u8 *ax-stop*))

(defparameter *cpu* (make-cris))
(defparameter *ax-cycles* 0)
(defparameter *ax-insns* 0)
(defparameter *ax-frames* 0)
(defparameter *ax-tx-chars* 0)
(defparameter *ax-status* 0)
(defparameter *ax-unmapped* 0)
(defparameter *ax-entry* #x40000000)
(defparameter *ax-stop* 0)

;;; ---- ETRAX FS Vectored Interrupt Controller (PIC #xB001C000) [ETRAXFS] ----

(declaim (type u32 *pic-mask* *pic-vect* *pic-nmi* *pic-guru*))
(defparameter *pic-mask* 0)
(defparameter *pic-vect* 0)
(defparameter *pic-nmi* 0)
(defparameter *pic-guru* 0)

(defun pic-update ()
  (let ((masked (logand *pic-vect* *pic-mask*)))
    (declare (type u32 masked))
    (if (/= masked 0)
        (let ((irq (ctz 32 masked)))
          (declare (type u8 irq))
          (setf (cris-irq-pending *cpu*) 1
                (cris-irq-vec *cpu*) (wrap 8 (+ 32 irq))))
        (setf (cris-irq-pending *cpu*) 0)))
  nil)

(defun pic-set-irq (irq level)
  (declare (type u8 irq level))
  (let ((m (wrap 32 (ash 1 (logand irq 31)))))
    (declare (type u32 m))
    (setq *pic-vect* (if (/= level 0) (logior *pic-vect* m) (logandc2 *pic-vect* m)))
    (pic-update))
  nil)

(defun pic-read (off bytes)
  (declare (type u32 off bytes) (ignorable bytes))
  (case (logand off #x1C)
    (#x00 *pic-mask*)
    (#x04 *pic-vect*)
    (#x08 (logand *pic-vect* *pic-mask*))
    (#x0C *pic-nmi*)
    (#x10 *pic-guru*)
    (t 0)))

(defun pic-write (off bytes v)
  (declare (type u32 off bytes v) (ignorable bytes))
  (case (logand off #x1C)
    (#x00 (setq *pic-mask* v) (pic-update))
    (#x0C (setq *pic-nmi* v))
    (t nil))
  nil)

;;; ---- ETRAX FS Timer0/Timer1 & Watchdog (#xB001E000) [ETRAXFS] --------------

(declaim (type (simple-array u32 (2)) *et-div* *et-data* *et-ctrl*)
         (type u32 *et-wd* *et-imask* *et-intr*))
(defparameter *et-div*  (make-array 2 :element-type 'u32 :initial-element 0))
(defparameter *et-data* (make-array 2 :element-type 'u32 :initial-element 0))
(defparameter *et-ctrl* (make-array 2 :element-type 'u32 :initial-element 0))
(defparameter *et-wd* 0)
(defparameter *et-imask* 0)
(defparameter *et-intr* 0)

(defun etmr-sync-irq ()
  (let ((irq (with-machine-model (axisb) (model-value :timer-irq))))
    (pic-set-irq irq (if (/= (logand *et-intr* *et-imask*) 0) 1 0)))
  nil)

(defun etmr-read (off bytes)
  (declare (type u32 off bytes) (ignorable bytes))
  (case (logand off #x7C)
    (#x00 (aref *et-div* 0))
    (#x04 (aref *et-data* 0))
    (#x08 (aref *et-ctrl* 0))
    (#x10 (aref *et-div* 1))
    (#x14 (aref *et-data* 1))
    (#x18 (aref *et-ctrl* 1))
    (#x38 (ldb (byte 32 0) *ax-cycles*)) ; R_TIME
    (#x40 *et-wd*)
    (#x44 *et-imask*)
    (#x4C *et-intr*)
    (#x50 (logand *et-intr* *et-imask*))
    (t 0)))

(defun etmr-write (off bytes v)
  (declare (type u32 off bytes v) (ignorable bytes))
  (case (logand off #x7C)
    (#x00 (setf (aref *et-div* 0) v))
    (#x08 (setf (aref *et-ctrl* 0) v)
          (when (= (logand v 3) 2) ; op=load
            (setf (aref *et-data* 0) (aref *et-div* 0))))
    (#x10 (setf (aref *et-div* 1) v))
    (#x18 (setf (aref *et-ctrl* 1) v)
          (when (= (logand v 3) 2)
            (setf (aref *et-data* 1) (aref *et-div* 1))))
    (#x40 (setq *et-wd* v))
    (#x44 (setq *et-imask* v) (etmr-sync-irq))
    (#x48 (setq *et-intr* (logandc2 *et-intr* v)) (etmr-sync-irq))
    (t nil))
  nil)

(defun etmr-tick (cycles)
  (declare (type u32 cycles))
  (dotimes (i 2)
    (let ((ctrl (aref *et-ctrl* i)))
      (declare (type u32 ctrl))
      ;; op bits [1:0] == 1 (run)
      (when (= (logand ctrl 3) 1)
        (let ((d (aref *et-data* i)))
          (declare (type u32 d))
          (if (<= d cycles)
              (progn
                (setf (aref *et-data* i) (aref *et-div* i))
                (setq *et-intr* (logior *et-intr* (ash 1 i)))
                (etmr-sync-irq))
              (setf (aref *et-data* i) (wrap 32 (- d cycles))))))))
  nil)

;;; ---- ETRAX FS Serial Port SER0 (#xB0026000) [ETRAXFS] ----------------------

(declaim (type u32 *ser-tr-ctrl* *ser-rec-ctrl* *ser-imask* *ser-intr*))
(defparameter *ser-tr-ctrl* 0)
(defparameter *ser-rec-ctrl* 0)
(defparameter *ser-imask* 0)
(defparameter *ser-intr* #x01) ; tr_rdy

(defun ser0-sync-irq ()
  (let ((irq (with-machine-model (axisb) (model-value :ser0-irq))))
    (pic-set-irq irq (if (/= (logand *ser-intr* *ser-imask*) 0) 1 0)))
  nil)

(defun ser0-read (off bytes)
  (declare (type u32 off bytes) (ignorable bytes))
  (case (logand off #x3C)
    (#x00 *ser-tr-ctrl*)
    (#x08 *ser-rec-ctrl*)
    (#x20 #x00030000) ; R_STAT_DIN: TR_RDY(16) | TR_EMPTY(17)
    (#x28 *ser-imask*)
    (#x30 *ser-intr*)
    (#x34 (logand *ser-intr* *ser-imask*))
    (t 0)))

(defun ser0-write (off bytes v)
  (declare (type u32 off bytes v) (ignorable bytes))
  (case (logand off #x3C)
    (#x00 (setq *ser-tr-ctrl* v))
    (#x08 (setq *ser-rec-ctrl* v))
    (#x1C (host-write-char (logand v #xFF)) ; RW_DOUT
          (setq *ax-tx-chars* (wrap 64 (+ *ax-tx-chars* 1))
                *ser-intr* (logior *ser-intr* #x01))
          (ser0-sync-irq))
    (#x28 (setq *ser-imask* v) (ser0-sync-irq))
    (#x2C (setq *ser-intr* (logandc2 *ser-intr* v)) (ser0-sync-irq))
    (t nil))
  nil)

;;; ---- ETRAX FS GPIO / NAND Control (#xB001A000) & NAND Window (#x10000000) --

(declaim (type (simple-array u32 (16)) *gpio-regs*)
         (type u8 *nand-cmd*))
(defparameter *gpio-regs* (make-array 16 :element-type 'u32 :initial-element 0))
(defparameter *nand-cmd* 0)

(defun axis-gpio-read (off bytes)
  (declare (type u32 off bytes) (ignorable bytes))
  (let ((idx (ash (logand off #x3C) -2)))
    (if (< idx 16) (aref *gpio-regs* idx) 0)))

(defun axis-gpio-write (off bytes v)
  (declare (type u32 off bytes v) (ignorable bytes))
  (let ((idx (ash (logand off #x3C) -2)))
    (when (< idx 16) (setf (aref *gpio-regs* idx) v)))
  nil)

(defun nand-read (off bytes)
  (declare (type u32 off bytes) (ignore off bytes))
  (cond
    ((= *nand-cmd* #x70) #xC0) ; Ready / not write-protected status
    ((= *nand-cmd* #x90) #xEC) ; Manufacturer ID stub
    (t #xFF)))

(defun nand-write (off bytes v)
  (declare (type u32 off bytes v) (ignore off bytes))
  (setq *nand-cmd* (logand v #xFF))
  nil)

;;; ---- ETRAX FS Ethernet MAC (#xB0034000) [ETRAXFS] --------------------------

(declaim (type (simple-array u32 (32)) *eth-regs*))
(defparameter *eth-regs* (make-array 32 :element-type 'u32 :initial-element 0))

(defun eth-read (off bytes)
  (declare (type u32 off bytes) (ignorable bytes))
  (let ((idx (ash (logand off #x7C) -2)))
    (if (< idx 32) (aref *eth-regs* idx) 0)))

(defun eth-write (off bytes v)
  (declare (type u32 off bytes v) (ignorable bytes))
  (let ((idx (ash (logand off #x7C) -2)))
    (when (< idx 32) (setf (aref *eth-regs* idx) v)))
  nil)

(defun ax-dev-reset ()
  (setq *pic-mask* 0 *pic-vect* 0 *pic-nmi* 0 *pic-guru* 0
        *et-wd* 0 *et-imask* 0 *et-intr* 0
        *ser-tr-ctrl* 0 *ser-rec-ctrl* 0 *ser-imask* 0 *ser-intr* #x01
        *nand-cmd* 0 *ax-tx-chars* 0 *ax-unmapped* 0)
  (dotimes (i 2)
    (setf (aref *et-div* i) 0 (aref *et-data* i) 0 (aref *et-ctrl* i) 0))
  (dotimes (i 16) (setf (aref *gpio-regs* i) 0))
  (dotimes (i 32) (setf (aref *eth-regs* i) 0))
  nil)
