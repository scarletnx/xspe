;;;; dev.lisp - MicroBlaze board peripherals: Xilinx INTC, Timer, UARTLite, AXI 16550A, CFI Flash & ZynqMP PMU IOM.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Described from [XILINTC], [XILTMR], [XILUARTL], [PC16550D] and [ZYNQMPTRM].
;;;; QEMU board-specific IRQ assignments and PMU IOM layout *(unverified)* ([QEMU]).

(in-package :sys.mblaze)

(defconstant +bram-backing+  #x00000000) ; 128 KiB LMB BRAM / PMU RAM backing
(defconstant +ddr-backing+   #x10000000) ; 64 MiB DDR2/DDR3 backing
(defconstant +flash-backing+ #x14000000) ; 16 MiB CFI Flash backing
(defconstant +rom-backing+   #x15000000) ; 128 KiB PMU ROM backing
(defconstant +flash-size+    #x01000000)

(declaim (type microblaze *cpu*)
         (type uart *axi-uart*)
         (type pflash *cfi-flash*)
         (type u64 *mbz-cycles* *mbz-insns* *mbz-frames* *mbz-tx-chars*)
         (type u32 *mbz-status* *mbz-unmapped* *mbz-entry*)
         (type u8 *mbz-stop*))

(defparameter *cpu* (make-microblaze))
(defparameter *axi-uart* (make-uart))
(defparameter *cfi-flash* (make-pflash))
(defparameter *mbz-cycles* 0)
(defparameter *mbz-insns* 0)
(defparameter *mbz-frames* 0)
(defparameter *mbz-tx-chars* 0)
(defparameter *mbz-status* 0)
(defparameter *mbz-unmapped* 0)
(defparameter *mbz-entry* 0)
(defparameter *mbz-stop* 0)

;;; ---- Xilinx XPS / AXI Interrupt Controller (INTC) [XILINTC] ----------------

(declaim (type u32 *intc-isr* *intc-ier* *intc-mer*))
(defparameter *intc-isr* 0)
(defparameter *intc-ier* 0)
(defparameter *intc-mer* 0)

(defun xintc-update ()
  (let ((pend (logand *intc-isr* *intc-ier*)))
    (declare (type u32 pend))
    ;; MER bit 0 = Master Enable (ME)
    (setf (mb-irq-pending *cpu*)
          (if (and (logbitp 0 *intc-mer*) (/= pend 0)) 1 0)))
  nil)

(defun xintc-raise (irq)
  (declare (type u8 irq))
  (setq *intc-isr* (logior *intc-isr* (wrap 32 (ash 1 (logand irq 31)))))
  (xintc-update)
  nil)

(defun xintc-ivr ()
  (let ((pend (logand *intc-isr* *intc-ier*)))
    (declare (type u32 pend))
    (if (= pend 0) #xFFFFFFFF (ctz 32 pend))))

(defun xintc-read (off bytes)
  (declare (type u32 off bytes) (ignorable bytes))
  (case (logand off #x1C)
    (#x00 *intc-isr*)
    (#x04 (logand *intc-isr* *intc-ier*)) ; IPR
    (#x08 *intc-ier*)
    (#x18 (xintc-ivr))                    ; IVR
    (#x1C *intc-mer*)
    (t 0)))

(defun xintc-write (off bytes v)
  (declare (type u32 off bytes v) (ignorable bytes))
  (case (logand off #x1C)
    (#x00 (when (= (logand *intc-mer* 2) 0) ; HIE=0 allows SW writes to ISR
            (setq *intc-isr* v)))
    (#x08 (setq *intc-ier* v))
    (#x0C (setq *intc-isr* (logandc2 *intc-isr* v))) ; IAR (W1C)
    (#x10 (setq *intc-ier* (logior *intc-ier* v)))   ; SIE
    (#x14 (setq *intc-ier* (logandc2 *intc-ier* v))) ; CIE
    (#x1C (setq *intc-mer* (logior (logand v 3) (logand *intc-mer* 2)))) ; HIE sticky once set
    (t nil))
  (xintc-update)
  nil)

;;; ---- Xilinx XPS / AXI Timer (2 channels) [XILTMR] --------------------------

(declaim (type (simple-array u32 (2)) *xt-tcsr* *xt-tlr* *xt-tcr*))
(defparameter *xt-tcsr* (make-array 2 :element-type 'u32 :initial-element 0))
(defparameter *xt-tlr*  (make-array 2 :element-type 'u32 :initial-element 0))
(defparameter *xt-tcr*  (make-array 2 :element-type 'u32 :initial-element 0))

(defun xtmr-read (off bytes)
  (declare (type u32 off bytes) (ignorable bytes))
  (let ((ch (ldb (byte 1 4) off))
        (reg (logand off #x0C)))
    (declare (type u8 ch) (type u32 reg))
    (case reg
      (#x00 (aref *xt-tcsr* ch))
      (#x04 (aref *xt-tlr* ch))
      (#x08 (aref *xt-tcr* ch))
      (t 0))))

(defun xtmr-write (off bytes v)
  (declare (type u32 off bytes v) (ignorable bytes))
  (let ((ch (ldb (byte 1 4) off))
        (reg (logand off #x0C)))
    (declare (type u8 ch) (type u32 reg))
    (case reg
      (#x00
       (let* ((old (aref *xt-tcsr* ch))
              ;; TINT (bit 8) is W1C
              (tint (if (logbitp 8 v) 0 (logand old #x100)))
              (nxt (logior (logandc2 v #x100) tint)))
         (declare (type u32 old tint nxt))
         (setf (aref *xt-tcsr* ch) nxt)
         (when (logbitp 5 v) ; LOAD
           (setf (aref *xt-tcr* ch) (aref *xt-tlr* ch)))
         (when (logbitp 10 v) ; ENALL enables both timers
           (setf (aref *xt-tcsr* 0) (logior (aref *xt-tcsr* 0) #x80)
                 (aref *xt-tcsr* 1) (logior (aref *xt-tcsr* 1) #x80)))))
      (#x04 (setf (aref *xt-tlr* ch) v))
      (t nil)))
  nil)

(defun xtmr-tick (cycles)
  (declare (type u32 cycles))
  (let ((irq (with-machine-model (mblaze) (model-value :timer-irq))))
    (declare (type u8 irq))
    (dotimes (ch 2)
      (let ((cs (aref *xt-tcsr* ch)))
        (declare (type u32 cs))
        (when (logbitp 7 cs) ; ENT
          (let ((cur (aref *xt-tcr* ch))
                (down (logbitp 1 cs))
                (arht (logbitp 4 cs))
                (fired nil))
            (declare (type u32 cur))
            (if down
                (if (<= cur cycles)
                    (progn (setq fired t)
                           (setf (aref *xt-tcr* ch) (if arht (aref *xt-tlr* ch) 0)))
                    (setf (aref *xt-tcr* ch) (wrap 32 (- cur cycles))))
                (let ((nxt (+ (the u64 cur) cycles)))
                  (if (> nxt #xFFFFFFFF)
                      (progn (setq fired t)
                             (setf (aref *xt-tcr* ch) (if arht (aref *xt-tlr* ch) 0)))
                      (setf (aref *xt-tcr* ch) (wrap 32 nxt)))))
            (when fired
              (setf (aref *xt-tcsr* ch) (logior cs #x100)) ; TINT
              (when (logbitp 6 cs) ; ENIT
                (xintc-raise irq))))))))
  nil)

;;; ---- Xilinx XPS UARTLite [XILUARTL] ----------------------------------------

(declaim (type u32 *ul-ctrl*)
         (type (simple-array u8 (16)) *ul-rx*)
         (type u8 *ul-rxh* *ul-rxn*))
(defparameter *ul-ctrl* 0)
(defparameter *ul-rx* (make-array 16 :element-type 'u8 :initial-element 0))
(defparameter *ul-rxh* 0)
(defparameter *ul-rxn* 0)

(defun xuartl-read (off bytes)
  (declare (type u32 off bytes) (ignorable bytes))
  (case (logand off #x0C)
    (#x00 (if (= *ul-rxn* 0)
              0
              (let ((b (aref *ul-rx* *ul-rxh*)))
                (setq *ul-rxh* (logand (+ *ul-rxh* 1) 15)
                      *ul-rxn* (- *ul-rxn* 1))
                b)))
    (#x08 (logior #x04                                    ; TX FIFO empty
                  (if (> *ul-rxn* 0) #x01 0)              ; RX FIFO valid
                  (if (>= *ul-rxn* 16) #x02 0)            ; RX FIFO full
                  (if (logbitp 4 *ul-ctrl*) #x10 0)))     ; INTR_ENABLED
    (t 0)))

(defun xuartl-write (off bytes v)
  (declare (type u32 off bytes v) (ignorable bytes))
  (case (logand off #x0C)
    (#x04 (host-write-char (logand v #xFF))
          (setq *mbz-tx-chars* (wrap 64 (+ *mbz-tx-chars* 1)))
          (when (logbitp 4 *ul-ctrl*)
            (xintc-raise (with-machine-model (mblaze) (model-value :uart-irq)))))
    (#x0C (setq *ul-ctrl* (logand v #x10))
          (when (logbitp 1 v) (setq *ul-rxh* 0 *ul-rxn* 0)))
    (t nil))
  nil)

;;; ---- Xilinx AXI UART16550 (ML605, stride 4 over dev.io.uart) ---------------

(defun x16550-read (off bytes)
  (declare (type u32 off bytes) (ignorable bytes))
  (uart-read *axi-uart* (logand (ash off -2) 7)))

(defun x16550-write (off bytes v)
  (declare (type u32 off bytes v) (ignorable bytes))
  (uart-write *axi-uart* (logand (ash off -2) 7) (logand v #xFF))
  (let ((sent (uart-take-sent *axi-uart*)))
    (declare (type u32 sent))
    (when (/= sent 0)
      (host-write-char (logand sent #xFF))
      (setq *mbz-tx-chars* (wrap 64 (+ *mbz-tx-chars* 1)))))
  (when (/= (uart-line *axi-uart*) 0)
    (xintc-raise (with-machine-model (mblaze) (model-value :uart-irq))))
  nil)

;;; ---- CFI Parallel Flash (dev.storage.pflash) -------------------------------

(defun xflash-read (off bytes)
  (declare (type u32 off bytes))
  (pflash-read *cfi-flash* off bytes))

(defun xflash-write (off bytes v)
  (declare (type u32 off bytes v))
  (pflash-write *cfi-flash* off bytes v)
  nil)

;;; ---- ZynqMP PMU I/O Module (IOM #xFFD40000) & Global (#xFFD80000) ----------

(declaim (type u32 *iom-irq-stat* *iom-irq-en* *iom-gpo*)
         (type (simple-array u32 (4)) *iom-pit-pre* *iom-pit-cnt* *iom-pit-ctrl*))
(defparameter *iom-irq-stat* 0)
(defparameter *iom-irq-en* 0)
(defparameter *iom-gpo* 0)
(defparameter *iom-pit-pre*  (make-array 4 :element-type 'u32 :initial-element 0))
(defparameter *iom-pit-cnt*  (make-array 4 :element-type 'u32 :initial-element 0))
(defparameter *iom-pit-ctrl* (make-array 4 :element-type 'u32 :initial-element 0))

(defun iom-sync-irq ()
  (setf (mb-irq-pending *cpu*)
        (if (/= (logand *iom-irq-stat* *iom-irq-en*) 0) 1 0))
  nil)

(defun iom-read (off bytes)
  (declare (type u32 off bytes) (ignorable bytes))
  (cond
    ((= off #x08) #x00000000)                            ; UART status (TX not full)
    ((= off #x30) *iom-irq-stat*)                        ; IRQ_STATUS
    ((= off #x34) (logand *iom-irq-stat* *iom-irq-en*))  ; IRQ_PENDING
    ((= off #x38) *iom-irq-en*)                          ; IRQ_ENABLE
    ((and (>= off #x40) (< off #x80))
     (let ((p (ash (- off #x40) -4)) (r (logand off #x0C)))
       (declare (type u32 p r))
       (case r
         (#x00 (aref *iom-pit-pre* p))
         (#x04 (aref *iom-pit-cnt* p))
         (#x08 (aref *iom-pit-ctrl* p))
         (t 0))))
    (t 0)))

(defun iom-write (off bytes v)
  (declare (type u32 off bytes v) (ignorable bytes))
  (cond
    ((= off #x04) ; UART TX
     (host-write-char (logand v #xFF))
     (setq *mbz-tx-chars* (wrap 64 (+ *mbz-tx-chars* 1))))
    ((= off #x10) (setq *iom-gpo* v))
    ((= off #x38) (setq *iom-irq-en* v) (iom-sync-irq))
    ((= off #x3C) (setq *iom-irq-stat* (logandc2 *iom-irq-stat* v)) (iom-sync-irq)) ; IRQ_ACK
    ((and (>= off #x40) (< off #x80))
     (let ((p (ash (- off #x40) -4)) (r (logand off #x0C)))
       (declare (type u32 p r))
       (case r
         (#x00 (setf (aref *iom-pit-pre* p) v (aref *iom-pit-cnt* p) v))
         (#x08 (setf (aref *iom-pit-ctrl* p) v))
         (t nil))))
    (t nil))
  nil)

(defun iom-tick (cycles)
  (declare (type u32 cycles))
  (dotimes (p 4)
    (let ((ctrl (aref *iom-pit-ctrl* p)))
      (declare (type u32 ctrl))
      (when (logbitp 0 ctrl) ; EN
        (let ((cnt (aref *iom-pit-cnt* p)))
          (declare (type u32 cnt))
          (if (<= cnt cycles)
              (progn
                (setf (aref *iom-pit-cnt* p) (if (logbitp 1 ctrl) (aref *iom-pit-pre* p) 0))
                (setq *iom-irq-stat* (logior *iom-irq-stat* (ash 1 (+ 3 p))))
                (iom-sync-irq))
              (setf (aref *iom-pit-cnt* p) (wrap 32 (- cnt cycles))))))))
  nil)

(defun pmu-global-read (off bytes)
  (declare (type u32 off bytes) (ignore off bytes))
  0)

(defun pmu-global-write (off bytes v)
  (declare (type u32 off bytes v) (ignore off bytes v))
  nil)

(defun mbz-dev-reset ()
  (setq *intc-isr* 0 *intc-ier* 0 *intc-mer* 0
        *ul-ctrl* 0 *ul-rxh* 0 *ul-rxn* 0
        *iom-irq-stat* 0 *iom-irq-en* 0 *iom-gpo* 0
        *mbz-tx-chars* 0 *mbz-unmapped* 0)
  (dotimes (i 2)
    (setf (aref *xt-tcsr* i) 0 (aref *xt-tlr* i) 0 (aref *xt-tcr* i) 0))
  (dotimes (i 4)
    (setf (aref *iom-pit-pre* i) 0 (aref *iom-pit-cnt* i) 0 (aref *iom-pit-ctrl* i) 0))
  (uart-reset *axi-uart*)
  (pflash-attach *cfi-flash* +flash-backing+ +flash-size+ 0)
  (pflash-reset *cfi-flash*)
  nil)
