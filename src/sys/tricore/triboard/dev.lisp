;;;; dev.lisp - Infineon AURIX TC27x peripherals: STM0, ASCLIN0, SCU and Interrupt Router (IR).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The AURIX devices are described from [TC27XUM] (Ch. 7 SCU, Ch. 16 IR, Ch.
;;;; 19 ASCLIN, Ch. 22 STM) *(unverified: from memory)*: QEMU's TC27x has none
;;;; of them. The testboard's one device is QEMU's test device
;;;; ([QEMU-TRICORE] hw/tricore/tricore_testdevice.c).

(in-package :sys.tribrd)

;; Where each memory of the board is kept
(defconstant +pflash-backing+ #x00000000) ; PFLASH0 and PFLASH1, 4 MiB; the testboard's 2 MiB external code RAM
(defconstant +dflash0-backing+ #x00400000) ; 1 MiB + 16 KiB
(defconstant +dflash1-backing+ #x00510000) ; 64 KiB
(defconstant +lmu-backing+    #x00520000) ; 32 KiB
(defconstant +olda-backing+   #x00530000) ; 32 KiB
(defconstant +brom-backing+   #x00540000) ; 32 KiB
(defconstant +emem-backing+   #x00600000) ; 1 MiB
(defconstant +cpu0-backing+   #x00700000) ; DSPR0; PSPR0 and PCACHE0 at +20000h, PTAG0 at +30000h
(defconstant +cpu1-backing+   #x00740000) ; DSPR1 and DCACHE1; PSPR1 and PCACHE1 at +20000h; DTAG1, PTAG1
(defconstant +cpu2-backing+   #x00780000)
(defconstant +edram-backing+  #x00800000) ; the testboard's external data RAM, 4 MiB
(defconstant +iram-backing+   #x00C00000) ; its internal code RAM, data RAM at +10000h, PCP's at +20000h, +30000h
(defconstant +backing-size+   #x00C40000)

(declaim (type tricore *cpu*)
         (type u64 *tc-cycles* *tc-insns* *tc-frames* *tc-tx-chars*)
         (type u32 *tc-status* *tc-unmapped* *tc-entry*)
         (type u8 *tc-stop*))

(defparameter *cpu* (make-tricore))
(defparameter *tc-cycles* 0)
(defparameter *tc-insns* 0)
(defparameter *tc-frames* 0)
(defparameter *tc-tx-chars* 0)
(defparameter *tc-status* 0)
(defparameter *tc-unmapped* 0)
(defparameter *tc-entry* #x80000000)
(defparameter *tc-stop* 0)

;;; ---- The testboard's test device: a store ends the machine with its value ----

(defun testdev-read (off bytes)
  (declare (type u32 off bytes) (ignorable off bytes))
  #xDEADBEEF)

(defun testdev-write (off bytes v)
  "Only a 32-bit store is one of the device's."
  (declare (type u32 off bytes) (type u64 v))
  (when (and (= off 0) (= bytes 4))
    (setq *tc-stop* 1 *tc-status* (ldb (byte 32 0) v)))
  nil)

;;; ---- Interrupt Router (IR #xF0037000, SRC nodes at +0x1000) [TC27XUM] ------

(defconstant +ir-nodes+ 256)
(declaim (type (simple-array u32 (256)) *ir-src*))
(defparameter *ir-src* (make-array 256 :element-type 'u32 :initial-element 0))

(defun ir-sync ()
  "Route highest-priority enabled pending SRC node (TOS=0 CPU0) to TriCore ICR.PIPN."
  (let ((best 0))
    (declare (type u8 best))
    (dotimes (i +ir-nodes+)
      (let ((s (aref *ir-src* i)))
        (declare (type u32 s))
        ;; SRE=bit 10, SRR=bit 24, TOS=bits [12:11]==0 (CPU0), SRPN=bits [7:0]
        (when (and (logbitp 10 s) (logbitp 24 s) (= (ldb (byte 2 11) s) 0))
          (let ((pr (logand s #xFF)))
            (declare (type u8 pr))
            (when (> pr best) (setq best pr))))))
    (if (> best 0)
        (tc-raise-irq *cpu* best)
        (tc-clear-irq *cpu*)))
  nil)

(defun ir-trigger (node)
  (declare (type u8 node))
  (setf (aref *ir-src* node) (logior (aref *ir-src* node) (ash 1 24)))
  (ir-sync)
  nil)

(defun ir-read (off bytes)
  (declare (type u32 off bytes) (ignorable bytes))
  (cond
    ((= off #x0008) #x0054C001) ; IR_ID
    ((and (>= off #x1000) (< off #x1400))
     (aref *ir-src* (ash (- off #x1000) -2)))
    (t 0)))

(defun ir-write (off bytes v)
  (declare (type u32 off bytes) (type u64 v) (ignorable bytes))
  (let ((w (ldb (byte 32 0) v)))
    (declare (type u32 w))
    (when (and (>= off #x1000) (< off #x1400))
      (let* ((idx (ash (- off #x1000) -2))
             (old (aref *ir-src* idx))
             (srr (cond ((logbitp 26 w) (ash 1 24)) ; SETR
                        ((logbitp 25 w) 0)          ; CLRR
                        (t (logand old (ash 1 24))))))
        (declare (type u32 idx old srr))
        (setf (aref *ir-src* idx) (logior (logand w #x00001CFF) srr))
        (ir-sync))))
  nil)

;;; ---- System Timer Module STM0 (#xF0000000) [TC27XUM] Ch. 22 ----------------

(declaim (type u64 *stm-cnt*)
         (type u32 *stm-clc* *stm-cap* *stm-cmp0* *stm-cmp1* *stm-cmcon* *stm-icr*))
(defparameter *stm-cnt* 0)
(defparameter *stm-clc* 0)
(defparameter *stm-cap* 0)
(defparameter *stm-cmp0* 0)
(defparameter *stm-cmp1* 0)
(defparameter *stm-cmcon* 0)
(defparameter *stm-icr* 0)

(defun stm-read (off bytes)
  (declare (type u32 off bytes) (ignorable bytes))
  (case (logand off #xFC)
    (#x00 *stm-clc*)
    (#x08 #x0000C005) ; STM_ID
    (#x10 (setq *stm-cap* (ldb (byte 32 32) *stm-cnt*)) (ldb (byte 32 0) *stm-cnt*))
    (#x14 (setq *stm-cap* (ldb (byte 32 32) *stm-cnt*)) (ldb (byte 32 4) *stm-cnt*))
    (#x18 (setq *stm-cap* (ldb (byte 32 32) *stm-cnt*)) (ldb (byte 32 8) *stm-cnt*))
    (#x1C (setq *stm-cap* (ldb (byte 32 32) *stm-cnt*)) (ldb (byte 32 12) *stm-cnt*))
    (#x20 (setq *stm-cap* (ldb (byte 32 32) *stm-cnt*)) (ldb (byte 32 16) *stm-cnt*))
    (#x24 (setq *stm-cap* (ldb (byte 32 32) *stm-cnt*)) (ldb (byte 32 20) *stm-cnt*))
    (#x28 (ldb (byte 32 32) *stm-cnt*))
    (#x2C *stm-cap*)
    (#x30 *stm-cmp0*)
    (#x34 *stm-cmp1*)
    (#x38 *stm-cmcon*)
    (#x3C *stm-icr*)
    (#x50 (ldb (byte 32 0) *stm-cnt*))
    (#x54 *stm-cap*)
    (t 0)))

(defun stm-write (off bytes v)
  (declare (type u32 off bytes) (type u64 v) (ignorable bytes))
  (let ((w (ldb (byte 32 0) v)))
    (declare (type u32 w))
    (case (logand off #xFC)
      (#x00 (setq *stm-clc* (logand w #x00000003)))
      (#x30 (setq *stm-cmp0* w))
      (#x34 (setq *stm-cmp1* w))
      (#x38 (setq *stm-cmcon* w))
      (#x3C (setq *stm-icr* (logior (logand *stm-icr* #x00000022) (logand w #x00000055))))
      (#x40 ; ISCR: CMP0IRR(0), CMP0IRS(1), CMP1IRR(2), CMP1IRS(3)
       (when (logbitp 0 w) (setq *stm-icr* (logandc2 *stm-icr* 2)))
       (when (logbitp 1 w) (setq *stm-icr* (logior *stm-icr* 2)))
       (when (logbitp 2 w) (setq *stm-icr* (logandc2 *stm-icr* #x20)))
       (when (logbitp 3 w) (setq *stm-icr* (logior *stm-icr* #x20))))
      (t nil)))
  nil)

(defun stm-tick (cycles)
  (declare (type u32 cycles))
  (when (= (logand *stm-clc* 1) 0) ; DISR=0 (enabled)
    (let* ((old (ldb (byte 32 0) *stm-cnt*))
           (nxt64 (wrap 64 (+ *stm-cnt* cycles)))
           (now (ldb (byte 32 0) nxt64)))
      (declare (type u64 nxt64) (type u32 old now))
      (setq *stm-cnt* nxt64)
      (when (and (logbitp 0 *stm-icr*) (< old *stm-cmp0*) (>= now *stm-cmp0*))
        (setq *stm-icr* (logior *stm-icr* 2))
        (ir-trigger 0))
      (when (and (logbitp 4 *stm-icr*) (< old *stm-cmp1*) (>= now *stm-cmp1*))
        (setq *stm-icr* (logior *stm-icr* #x20))
        (ir-trigger 1))))
  nil)

;;; ---- ASCLIN0 Serial Controller (#xF0000600) [TC27XUM] Ch. 19 ---------------

(declaim (type u32 *asc-clc* *asc-txcon* *asc-rxcon* *asc-flags* *asc-flagen*))
(defparameter *asc-clc* 0)
(defparameter *asc-txcon* 0)
(defparameter *asc-rxcon* 0)
(defparameter *asc-flags* #x80000000) ; TFL
(defparameter *asc-flagen* 0)

(defun asclin-read (off bytes)
  (declare (type u32 off bytes) (ignorable bytes))
  (case (logand off #xFC)
    (#x00 *asc-clc*)
    (#x08 #x0046C001) ; ASCLIN_ID
    (#x14 *asc-txcon*)
    (#x18 *asc-rxcon*)
    (#x34 *asc-flags*)
    (#x40 *asc-flagen*)
    (#x48 0) ; RXDATA
    (t 0)))

(defun asclin-write (off bytes v)
  (declare (type u32 off bytes) (type u64 v) (ignorable bytes))
  (let ((w (ldb (byte 32 0) v)))
    (declare (type u32 w))
    (case (logand off #xFC)
      (#x00 (setq *asc-clc* (logand w 3)))
      (#x14 (setq *asc-txcon* w))
      (#x18 (setq *asc-rxcon* w))
      (#x38 (setq *asc-flags* (logior *asc-flags* w)))
      (#x3C (setq *asc-flags* (logandc2 *asc-flags* w)))
      (#x40 (setq *asc-flagen* w))
      (#x44 (host-write-char (logand w #xFF))
            (setq *tc-tx-chars* (wrap 64 (+ *tc-tx-chars* 1))
                  *asc-flags* (logior *asc-flags* #x80000000))
            (when (logbitp 31 *asc-flagen*) (ir-trigger 2)))
      (t nil)))
  nil)

;;; ---- System Control Unit SCU (#xF0036000) [TC27XUM] Ch. 7 ------------------

(declaim (type u32 *scu-osccon* *scu-pllcon0* *scu-ccucon0* *scu-ccucon1* *scu-rststat* *scu-wdt0*))
(defparameter *scu-osccon* #x00000102)
(defparameter *scu-pllcon0* 0)
(defparameter *scu-ccucon0* 0)
(defparameter *scu-ccucon1* 0)
(defparameter *scu-rststat* #x00010000) ; PORST
(defparameter *scu-wdt0* #xFFFC000E)

(defun scu-read (off bytes)
  (declare (type u32 off bytes) (ignorable bytes))
  (case (logand off #x3FC)
    (#x008 #x0052C001)                                  ; SCU_ID
    (#x010 (logior *scu-osccon* #x00000102))            ; OSCCON (PLLLV | OSCV)
    (#x014 #x00000024)                                  ; PLLSTAT (VCOLOCK | K2RDY)
    (#x018 *scu-pllcon0*)
    (#x030 *scu-ccucon0*)
    (#x034 *scu-ccucon1*)
    (#x050 *scu-rststat*)
    (#x100 *scu-wdt0*)
    (#x140 (with-machine-model (tribrd) (model-value :chip-id)))
    (t 0)))

(defun scu-write (off bytes v)
  (declare (type u32 off bytes) (type u64 v) (ignorable bytes))
  (let ((w (ldb (byte 32 0) v)))
    (declare (type u32 w))
    (case (logand off #x3FC)
      (#x010 (setq *scu-osccon* w))
      (#x018 (setq *scu-pllcon0* w))
      (#x030 (setq *scu-ccucon0* w))
      (#x034 (setq *scu-ccucon1* w))
      (#x060 (when (logbitp 1 w) (setq *tc-stop* 1)))     ; SWRSTCON.SWRSTREQ -> clean exit
      ;; WDTCPU0CON0.ENDINIT, bit 0: the password and the lock bit of its access are not checked
      (#x100 (setq *scu-wdt0* w)
             (setf (tricore-endinit *cpu*) (logand w 1)))
      (t nil)))
  nil)

(defun tri-dev-reset ()
  (dotimes (i +ir-nodes+) (setf (aref *ir-src* i) 0))
  (setq *stm-cnt* 0 *stm-clc* 0 *stm-cap* 0 *stm-cmp0* 0 *stm-cmp1* 0
        *stm-cmcon* 0 *stm-icr* 0
        *asc-clc* 0 *asc-txcon* 0 *asc-rxcon* 0 *asc-flags* #x80000000 *asc-flagen* 0
        *scu-osccon* #x00000102 *scu-pllcon0* 0 *scu-ccucon0* 0 *scu-ccucon1* 0
        *scu-rststat* #x00010000 *scu-wdt0* #xFFFC000E
        *tc-tx-chars* 0 *tc-unmapped* 0)
  nil)
