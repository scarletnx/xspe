;;;; opal.lisp - PowerNV (POWER8/9/10) bare-metal hardware: XSCOM PCB, PSI, LPC UART, PNOR flash, XIVE TIMA, PHB.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware description from [OPAL-SPEC] and [POWER9-UM]; QEMU PowerNV PCB
;;;; register offsets and LPC/PSI/TIMA windows *(unverified)* from [QEMU].

(in-package :sys.pseries)

(declaim (type uart *lpc-uart*)
         (type pflash *pnor*)
         (type ata *ata0*)
         (type u64 *psi-bar* *psi-cr* *psi-irr* *psi-xivr* *lpc-err-status* *tod-ctrl*)
         (type (simple-array u64 (32)) *xscom-scratch*)
         (type (simple-array u32 (16)) *tima-words*))
(defvar *lpc-uart* (make-uart))
(defvar *pnor* (make-pflash))
(defvar *ata0* (make-ata))
(defparameter *psi-bar* 0)
(defparameter *psi-cr* 0)
(defparameter *psi-irr* 0)
(defparameter *psi-xivr* 0)
(defparameter *lpc-err-status* 0)
(defparameter *tod-ctrl* 0)
(defparameter *xscom-scratch* (make-array 32 :element-type 'u64 :initial-element 0))
(defparameter *tima-words* (make-array 16 :element-type 'u32 :initial-element 0))

(defun opal-reset ()
  "Reset PowerNV XSCOM, PSI, LPC UART, PNOR flash, and XIVE TIMA state."
  (uart-reset *lpc-uart*)
  (pflash-reset *pnor*)
  (ata-reset *ata0*)
  (setq *psi-bar* 0 *psi-cr* 0 *psi-irr* 0 *psi-xivr* 0
        *lpc-err-status* 0 *tod-ctrl* 0)
  (dotimes (i 32) (setf (aref *xscom-scratch* i) 0))
  (dotimes (i 16) (setf (aref *tima-words* i) 0))
  nil)

(defun opal-uart-drain ()
  "Emit any pending character transmitted by the PowerNV LPC NS16550A UART."
  (let ((c (uart-take-sent *lpc-uart*)))
    (declare (type u32 c))
    (when (/= c 0)
      (host-write-char (wrap 8 (- c 256)))))
  nil)

(defun opal-lpc-irq-p ()
  "Non-zero when LPC UART asserts its interrupt line."
  (uart-line *lpc-uart*))

;;; ---- XSCOM PCB fabric ([POWER9-UM], [OPAL-SPEC]) ---------------------------

(defun xscom-read64 (pcb-addr)
  "Read 64-bit SCOM register at PCB-ADDR."
  (declare (type u32 pcb-addr))
  (setq *xscom-ops* (+ *xscom-ops* 1))
  (with-machine-model (pseries)
    (case pcb-addr
      (#x000F000F (model-value :chip-id))               ; CFAM Chip ID
      (#x000B0020 *lpc-err-status*)                     ; LPC error status
      (#x00040000 *tod-ctrl*)                           ; TOD control
      (#x05010900 *psi-bar*)                            ; PSI Host Bridge BAR
      (t (aref *xscom-scratch* (logand pcb-addr 31))))))

(defun xscom-write64 (pcb-addr val)
  "Write 64-bit SCOM register at PCB-ADDR."
  (declare (type u32 pcb-addr) (type u64 val))
  (setq *xscom-ops* (+ *xscom-ops* 1))
  (case pcb-addr
    (#x000B0020 (setq *lpc-err-status* val))
    (#x00040000 (setq *tod-ctrl* val))
    (#x05010900 (setq *psi-bar* val))
    (t (setf (aref *xscom-scratch* (logand pcb-addr 31)) val)))
  nil)

;;; ---- PSI Host Bridge & LPC I/O / FW space ([OPAL-SPEC], [QEMU] *(unverified)*)

(defun psi-read64 (off)
  (declare (type u32 off))
  (case (logand off #xFF)
    (#x00 *psi-bar*)
    (#x20 *psi-cr*)
    (#x30 *psi-irr*)
    (#x60 *psi-xivr*)
    (t 0)))

(defun psi-write64 (off val)
  (declare (type u32 off) (type u64 val))
  (case (logand off #xFF)
    (#x00 (setq *psi-bar* val))
    (#x20 (setq *psi-cr* val))
    (#x30 (setq *psi-irr* (logandc2 *psi-irr* val)))
    (#x60 (setq *psi-xivr* val))
    (t nil))
  nil)

(defun lpc-read (off size)
  "PowerNV LPC window: I/O space (0xD0010000 + port) -> NS16550A COM1 0x3F8; FW space (0xF0000000) -> PNOR."
  (declare (type u32 off size))
  (cond
    ;; LPC ISA I/O space: COM1 UART at 0x3F8..0x3FF
    ((and (>= off #xD00103F8) (<= off #xD00103FF))
     (uart-read *lpc-uart* (- off #xD00103F8)))
    ;; LPC Firmware space: PNOR CFI flash
    ((>= off #xF0000000)
     (pflash-read *pnor* (- off #xF0000000) (min size 4)))
    (t 0)))

(defun lpc-write (off size val)
  (declare (type u32 off size) (type u64 val))
  (cond
    ((and (>= off #xD00103F8) (<= off #xD00103FF))
     (uart-write *lpc-uart* (- off #xD00103F8) (wrap 8 val))
     (opal-uart-drain))
    ((>= off #xF0000000)
     (pflash-write *pnor* (- off #xF0000000) (min size 4) (wrap 32 val)))
    (t nil))
  nil)

;;; ---- XIVE TIMA (Thread Interrupt Management Area, POWER9/10) ---------------

(defun tima-read (off size)
  (declare (type u32 off size))
  (let ((w (aref *tima-words* (logand (ash off -2) 15))))
    (declare (type u32 w))
    (cond ((= size 1) (ldb (byte 8 (* 8 (- 3 (logand off 3)))) w))
          ((= size 2) (ldb (byte 16 (* 8 (- 2 (logand off 2)))) w))
          (t w))))

(defun tima-write (off size val)
  (declare (type u32 off size) (type u64 val))
  (let ((idx (logand (ash off -2) 15)))
    (declare (type u32 idx))
    (setf (aref *tima-words* idx)
          (if (= size 4) (wrap 32 val) (logand (wrap 32 val) #xFFFF)))
    ;; Word 0..3 byte 11 (offset 0x0B): OS CPPR
    (when (= (logand off #xFF) #x0B)
      (setq *xive-cppr* (wrap 8 val))))
  nil)
