;;;; dev.lisp - ColdFire (MCF5208/5206) and NeXTcube peripheral controllers.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Described from [MCF5208RM] (INTC0, UART0..2, PIT0..1, FEC), [MCF5206UM]
;;;; (SIM/INTC, Timer1..2, UART1..2), and [NEXTHW] (SCR1/SCR2, INT status/mask,
;;;; Z8530 SCC, NCR 53C90 SCSI, Event Counter, 1120x832 monochrome VRAM).
;;;; QEMU-specific board register defaults and IRQ mappings *(unverified)* ([QEMU]).

(in-package :sys.m68kb)

(defconstant +ram-backing+  #x04000000) ; 64 MiB main RAM backing in flat space
(defconstant +sram-backing+ #x00800000) ; 64 KiB internal SRAM backing
(defconstant +rom-backing+  #x01000000) ; 256 KiB ROM backing
(defconstant +vram-backing+ #x0B000000) ; 256 KiB NeXTcube monochrome VRAM

(declaim (type m68k *cpu*)
         (type z8530 *next-scc*)
         (type mc6850 *acia*)
         (type esp53c9x *next-scsi*)
         (type fb *next-fb*)
         (type u64 *mb-cycles* *mb-insns* *mb-frames* *mb-tx-chars*)
         (type u32 *mb-status* *mb-unmapped* *mb-rom-size* *mb-entry*)
         (type u8 *mb-stop* *next-rom-ovl*))

(defparameter *cpu* (make-m68k))
(defparameter *next-scc* (make-z8530))
(defparameter *acia* (make-mc6850))
(defparameter *next-scsi* (make-esp53c9x))
(defparameter *next-fb* (make-fb))
(defparameter *mb-cycles* 0)
(defparameter *mb-insns* 0)
(defparameter *mb-frames* 0)
(defparameter *mb-tx-chars* 0)
(defparameter *mb-status* 0)
(defparameter *mb-unmapped* 0)
(defparameter *mb-rom-size* 0)
(defparameter *mb-entry* 0)
(defparameter *mb-stop* 0)
(defparameter *next-rom-ovl* 0)

;;; ---- ColdFire MCF5208 INTC0 (#xFC048000) & MCF5206 SIM/INTC (#x10000000) ---

(declaim (type u32 *cf-iprh* *cf-iprl* *cf-imrh* *cf-imrl* *cf-intfrch* *cf-intfrcl*)
         (type (simple-array u8 (64)) *cf-icr*)
         (type u16 *sim-imr* *sim-ipr*)
         (type (simple-array u8 (16)) *sim-icr*)
         (type u8 *cf-active-vec*))

(defparameter *cf-iprh* 0)
(defparameter *cf-iprl* 0)
(defparameter *cf-imrh* #xFFFFFFFF)
(defparameter *cf-imrl* #xFFFFFFFF)
(defparameter *cf-intfrch* 0)
(defparameter *cf-intfrcl* 0)
(defparameter *cf-icr* (make-array 64 :element-type 'u8 :initial-element 0))
(defparameter *sim-imr* #x3FFE)
(defparameter *sim-ipr* 0)
(defparameter *sim-icr* (make-array 16 :element-type 'u8 :initial-element 0))
(defparameter *cf-active-vec* 64)

(defun cf-intc-update ()
  "Recompute highest-priority unmasked ColdFire interrupt level (0..7) and vector."
  (let ((best-lvl 0) (best-vec 64))
    (declare (type u8 best-lvl best-vec))
    (with-machine-model (m68kb)
      (feature-case
        ((:mcf5208 :mcf5475)
         (when (= (logand *cf-imrl* 1) 0) ; IMRL.MASKALL = 0
           (let ((pend-l (logandc2 (logior *cf-iprl* *cf-intfrcl*) *cf-imrl*))
                 (pend-h (logandc2 (logior *cf-iprh* *cf-intfrch*) *cf-imrh*)))
             (declare (type u32 pend-l pend-h))
             (dotimes (i 64)
               (let ((on (if (< i 32) (logbitp i pend-l) (logbitp (- i 32) pend-h))))
                 (when on
                   (let ((lvl (ldb (byte 3 3) (aref *cf-icr* i))))
                     (declare (type u8 lvl))
                     (when (> lvl best-lvl)
                       (setq best-lvl lvl best-vec (+ 64 i))))))))))
        (:m5206
         (let ((pend (logandc2 *sim-ipr* *sim-imr*)))
           (declare (type u16 pend))
           (dotimes (i 14)
             (when (logbitp (+ i 1) pend)
               (let ((lvl (ldb (byte 3 2) (aref *sim-icr* i))))
                 (declare (type u8 lvl))
                 (when (> lvl best-lvl)
                   (setq best-lvl lvl best-vec (+ 24 lvl))))))))
        (t nil)))
    (setq *cf-active-vec* best-vec)
    (setf (m68k-irq *cpu*) best-lvl
          (m68k-ivec *cpu*) (if (= best-lvl 0) +ivec-autovector+ best-vec)))
  nil)

(defun cf-irq-set (irq level)
  (declare (type u8 irq level))
  (with-machine-model (m68kb)
    (feature-case
      ((:mcf5208 :mcf5475)
       (if (< irq 32)
           (let ((m (ash 1 irq)))
             (setq *cf-iprl* (if (/= level 0) (logior *cf-iprl* m) (logandc2 *cf-iprl* m))))
           (let ((m (ash 1 (- irq 32))))
             (setq *cf-iprh* (if (/= level 0) (logior *cf-iprh* m) (logandc2 *cf-iprh* m)))))
       (cf-intc-update))
      (:m5206
       (let ((m (ash 1 (logand irq 15))))
         (setq *sim-ipr* (if (/= level 0) (logior *sim-ipr* m) (logandc2 *sim-ipr* m))))
       (cf-intc-update))
      (t nil)))
  nil)

(defun cf-intc0-read (off bytes)
  (declare (type u32 off bytes))
  (cond
    ((and (= bytes 4) (= off #x00)) *cf-iprh*)
    ((and (= bytes 4) (= off #x04)) *cf-iprl*)
    ((and (= bytes 4) (= off #x08)) *cf-imrh*)
    ((and (= bytes 4) (= off #x0C)) *cf-imrl*)
    ((and (= bytes 4) (= off #x10)) *cf-intfrch*)
    ((and (= bytes 4) (= off #x14)) *cf-intfrcl*)
    ((and (>= off #x40) (< off #x80)) (aref *cf-icr* (- off #x40)))
    ((and (>= off #xE0) (< off #x100)) *cf-active-vec*) ; SWIACK / L1..L7IACK
    (t 0)))

(defun cf-intc0-write (off bytes v)
  (declare (type u32 off bytes v))
  (cond
    ((and (= bytes 4) (= off #x08)) (setq *cf-imrh* v))
    ((and (= bytes 4) (= off #x0C)) (setq *cf-imrl* v))
    ((and (= bytes 4) (= off #x10)) (setq *cf-intfrch* v))
    ((and (= bytes 4) (= off #x14)) (setq *cf-intfrcl* v))
    ((= off #x1C) ; SIMR: set single interrupt mask bit ([MCF5208RM] 15.2.6)
     (let ((bit (logand v #x3F)))
       (if (logbitp 6 v)
           (setq *cf-imrl* #xFFFFFFFF *cf-imrh* #xFFFFFFFF)
           (if (< bit 32)
               (setq *cf-imrl* (logior *cf-imrl* (ash 1 bit)))
               (setq *cf-imrh* (logior *cf-imrh* (ash 1 (- bit 32))))))))
    ((= off #x1D) ; CIMR: clear single interrupt mask bit ([MCF5208RM] 15.2.7)
     (let ((bit (logand v #x3F)))
       (if (logbitp 6 v)
           (setq *cf-imrl* 0 *cf-imrh* 0)
           (if (< bit 32)
               (setq *cf-imrl* (logandc2 *cf-imrl* (ash 1 bit)))
               (setq *cf-imrh* (logandc2 *cf-imrh* (ash 1 (- bit 32))))))))
    ((and (>= off #x40) (< off #x80)) (setf (aref *cf-icr* (- off #x40)) (logand v #x3F)))
    (t nil))
  (cf-intc-update)
  nil)

;;; ---- MCF5206 / MCF5206e SIM (#x10000000) & Timer1/2 (#x100/#x120) ---------

(declaim (type (simple-array u8 (256)) *sim-regs*)
         (type (simple-array u16 (2)) *tmr-mr* *tmr-rr* *tmr-cr* *tmr-cn*)
         (type (simple-array u8 (2)) *tmr-er*))
(defparameter *sim-regs* (make-array 256 :element-type 'u8 :initial-element 0))
(defparameter *tmr-mr* (make-array 2 :element-type 'u16 :initial-element 0))
(defparameter *tmr-rr* (make-array 2 :element-type 'u16 :initial-element #xFFFF))
(defparameter *tmr-cr* (make-array 2 :element-type 'u16 :initial-element 0))
(defparameter *tmr-cn* (make-array 2 :element-type 'u16 :initial-element 0))
(defparameter *tmr-er* (make-array 2 :element-type 'u8 :initial-element 0))

(defun sim5206-read (off bytes)
  (declare (type u32 off bytes) (ignorable bytes))
  (cond
    ((and (>= off #x14) (<= off #x20)) (aref *sim-icr* (- off #x14)))
    ((= off #x36) *sim-imr*)
    ((= off #x3A) *sim-ipr*)
    ((< off 256) (aref *sim-regs* off))
    (t 0)))

(defun sim5206-write (off bytes v)
  (declare (type u32 off bytes v) (ignorable bytes))
  (cond
    ((and (>= off #x14) (<= off #x20)) (setf (aref *sim-icr* (- off #x14)) (logand v #xFF)))
    ((= off #x36) (setq *sim-imr* (logand v #xFFFF)))
    ((< off 256) (setf (aref *sim-regs* off) (logand v #xFF)))
    (t nil))
  (cf-intc-update)
  nil)

;; MCF5206/5206e Timer ([MCF5206UM] Ch. 10, [QEMU] hw/m68k/an5206.c facts):
;; +00 TMR, +04 TRR, +08 TCR, +0C TCN, +11 TER (bit 1 REF W1C, bit 0 CAP W1C)
(defun tmr5206-sync-irq (i)
  (declare (type u8 i))
  (let ((on (and (logbitp 4 (aref *tmr-mr* i)) (logbitp 1 (aref *tmr-er* i)))))
    (cf-irq-set (+ 9 i) (if on 1 0)))
  nil)

(defun tmr5206-read (i off bytes)
  (declare (type u8 i) (type u32 off bytes) (ignorable bytes))
  (case (logand off #x1F)
    (#x00 (aref *tmr-mr* i))
    (#x04 (aref *tmr-rr* i))
    (#x08 (aref *tmr-cr* i))
    (#x0C (aref *tmr-cn* i))
    (#x11 (aref *tmr-er* i))
    (t 0)))

(defun tmr5206-write (i off bytes v)
  (declare (type u8 i) (type u32 off bytes v) (ignorable bytes))
  (case (logand off #x1F)
    (#x00 (setf (aref *tmr-mr* i) (logand v #xFFFF))
          (unless (logbitp 0 v) (setf (aref *tmr-cn* i) 0))
          (tmr5206-sync-irq i))
    (#x04 (setf (aref *tmr-rr* i) (logand v #xFFFF)))
    (#x0C (setf (aref *tmr-cn* i) 0)) ; any write clears TCN
    (#x11 (setf (aref *tmr-er* i) (logandc2 (aref *tmr-er* i) (logand v #x03)))
          (tmr5206-sync-irq i))
    (t nil))
  nil)

(defun tmr5206-tick (cycles)
  (declare (type u32 cycles))
  (dotimes (i 2)
    (let ((mr (aref *tmr-mr* i)))
      (declare (type u16 mr))
      (when (logbitp 0 mr) ; RST = 1 enabled
        (let* ((ps (+ 1 (ldb (byte 8 8) mr)))
               (acc (+ (aref *pit-presc* i) cycles))
               (steps (floor acc ps)))
          (declare (type u32 ps acc steps))
          (setf (aref *pit-presc* i) (wrap 16 (mod acc ps)))
          (when (> steps 0)
            (let ((next (+ (aref *tmr-cn* i) steps))
                  (ref (aref *tmr-rr* i)))
              (declare (type u32 next) (type u16 ref))
              (if (>= next ref)
                  (progn
                    (setf (aref *tmr-cn* i) (if (logbitp 3 mr) 0 (wrap 16 next)) ; FRR
                          (aref *tmr-er* i) (logior (aref *tmr-er* i) 2)) ; REF
                    (tmr5206-sync-irq i))
                  (setf (aref *tmr-cn* i) (wrap 16 next)))))))))
  nil)

;;; ---- MCF5475 / FireBee Slice Timers SLT0/SLT1 (#xFF000900/#xFF000910) -----
;;; [MCF5475RM] Ch. 23: +00 STCNT, +04 SCR (EN 24, IEN 25, RUN 26), +08 SCNT, +0C SSR (ST 24 W1C)

(declaim (type (simple-array u32 (2)) *slt-tcnt* *slt-cr* *slt-cnt* *slt-sr*))
(defparameter *slt-tcnt* (make-array 2 :element-type 'u32 :initial-element 0))
(defparameter *slt-cr*   (make-array 2 :element-type 'u32 :initial-element 0))
(defparameter *slt-cnt*  (make-array 2 :element-type 'u32 :initial-element 0))
(defparameter *slt-sr*   (make-array 2 :element-type 'u32 :initial-element 0))

(defun slt-sync-irq (i)
  (declare (type u8 i))
  (let ((on (and (logbitp 25 (aref *slt-cr* i)) (logbitp 24 (aref *slt-sr* i)))))
    ;; MCF5475 INTC: SLT0 = IRQ 54, SLT1 = IRQ 53 ([MCF5475RM] Table 13-16 *(unverified)*)
    (cf-irq-set (if (= i 0) 54 53) (if on 1 0)))
  nil)

(defun slt-read (i off bytes)
  (declare (type u8 i) (type u32 off bytes) (ignorable bytes))
  (case (logand off #x0C)
    (#x00 (aref *slt-tcnt* i))
    (#x04 (aref *slt-cr* i))
    (#x08 (aref *slt-cnt* i))
    (#x0C (aref *slt-sr* i))
    (t 0)))

(defun slt-write (i off bytes v)
  (declare (type u8 i) (type u32 off bytes v) (ignorable bytes))
  (case (logand off #x0C)
    (#x00 (setf (aref *slt-tcnt* i) v (aref *slt-cnt* i) v))
    (#x04 (setf (aref *slt-cr* i) v)
          (slt-sync-irq i))
    (#x0C (setf (aref *slt-sr* i) (logandc2 (aref *slt-sr* i) (logand v #x03000000)))
          (slt-sync-irq i))
    (t nil))
  nil)

(defun slt-tick (cycles)
  (declare (type u32 cycles))
  (dotimes (i 2)
    (let ((cr (aref *slt-cr* i)))
      (declare (type u32 cr))
      (when (logbitp 24 cr) ; EN
        (let ((cnt (aref *slt-cnt* i)))
          (declare (type u32 cnt))
          (if (<= cnt cycles)
              (progn
                (setf (aref *slt-cnt* i) (if (logbitp 26 cr) (aref *slt-tcnt* i) 0) ; RUN
                      (aref *slt-sr* i) (logior (aref *slt-sr* i) #x01000000)) ; ST
                (unless (logbitp 26 cr)
                  (setf (aref *slt-cr* i) (logandc2 cr #x01000000)))
                (slt-sync-irq i))
              (setf (aref *slt-cnt* i) (- cnt cycles)))))))
  nil)

;;; ---- MCF5208 CCM/Reset (#xFC0A0000) & FireBee Atari FPGA I/O (#xFFFF8000) -

(declaim (type u8 *cf-rcr*))
(defparameter *cf-rcr* 0)

(defun cf-ccm-read (off bytes)
  (declare (type u32 off bytes) (ignorable bytes))
  (cond ((= off #x00) *cf-rcr*)
        ((= off #x04) #x0000) ; CCR
        ((= off #x0A) #x0041) ; CIR: MCF5208 rev 1 *(unverified)*
        (t 0)))

(defun cf-ccm-write (off bytes v)
  (declare (type u32 off bytes v) (ignorable bytes))
  (when (= off #x00)
    (setq *cf-rcr* (logand v #xFF))
    (when (logbitp 7 v) ; SOFTRST
      (setq *mb-stop* 1)))
  nil)

(defun firebee-io-read (off bytes)
  (declare (type u32 off bytes) (ignorable bytes))
  (cond
    ;; FireBee FPGA version/dip/ACIA stubs ([FIREBEE] *(unverified)*)
    ((= off #x7C00) #x4642) ; "FB" FireBee FPGA ID
    ((and (>= off #x7C04) (< off #x7C08)) (acia-io-read (- off #x7C04) bytes))
    (t 0)))

(defun firebee-io-write (off bytes v)
  (declare (type u32 off bytes v) (ignorable bytes))
  (when (and (>= off #x7C04) (< off #x7C08))
    (acia-io-write (- off #x7C04) bytes v))
  nil)

;;; ---- ColdFire UART0..2 ([MCF5208RM] Ch. 24 / [MCF5206UM] Ch. 11) ----------

(declaim (type (simple-array u8 (3)) *cfu-mr1* *cfu-mr2* *cfu-mr-sel* *cfu-imr* *cfu-isr*
               *cfu-bg1* *cfu-bg2* *cfu-rxh* *cfu-rxn*)
         (type (simple-array u8 (192)) *cfu-rx*))

(defparameter *cfu-mr1* (make-array 3 :element-type 'u8 :initial-element 0))
(defparameter *cfu-mr2* (make-array 3 :element-type 'u8 :initial-element 0))
(defparameter *cfu-mr-sel* (make-array 3 :element-type 'u8 :initial-element 0))
(defparameter *cfu-imr* (make-array 3 :element-type 'u8 :initial-element 0))
(defparameter *cfu-isr* (make-array 3 :element-type 'u8 :initial-element #x01)) ; TXRDY
(defparameter *cfu-bg1* (make-array 3 :element-type 'u8 :initial-element 0))
(defparameter *cfu-bg2* (make-array 3 :element-type 'u8 :initial-element 0))
(defparameter *cfu-rxh* (make-array 3 :element-type 'u8 :initial-element 0))
(defparameter *cfu-rxn* (make-array 3 :element-type 'u8 :initial-element 0))
(defparameter *cfu-rx* (make-array 192 :element-type 'u8 :initial-element 0))

(defun cfu-irq-num (u)
  (declare (type u8 u))
  (with-machine-model (m68kb)
    (feature-case
      (:mcf5208 (+ 26 u)) ; INTC0 UART0=26, UART1=27, UART2=28 *(unverified)* [QEMU]
      (:mcf5475 (- 35 u)) ; MCF5475 PSC0=35, PSC1=34, PSC2=33, PSC3=32 [MCF5475RM] *(unverified)*
      (t (+ 12 u)))))     ; MCF5206 UART1=12, UART2=13 *(unverified)* [QEMU]

(defun cfu-sync-irq (u)
  (declare (type u8 u))
  (let ((on (/= (logand (aref *cfu-isr* u) (aref *cfu-imr* u)) 0)))
    (cf-irq-set (cfu-irq-num u) (if on 1 0)))
  nil)

(defun cfu-read (u off bytes)
  (declare (type u8 u) (type u32 off bytes) (ignorable bytes))
  (let ((reg (logand off #x3C)))
    (declare (type u32 reg))
    (case reg
      (#x00 (let ((s (aref *cfu-mr-sel* u)))
              (setf (aref *cfu-mr-sel* u) 1)
              (if (= s 0) (aref *cfu-mr1* u) (aref *cfu-mr2* u))))
      (#x04 (logior #x0C (if (> (aref *cfu-rxn* u) 0) #x01 0))) ; USR: TXEMP|TXRDY | RXRDY
      (#x0C (let ((n (aref *cfu-rxn* u)))
              (if (= n 0)
                  0
                  (let* ((h (aref *cfu-rxh* u))
                         (b (aref *cfu-rx* (+ (* u 64) h))))
                    (setf (aref *cfu-rxh* u) (logand (+ h 1) 63)
                          (aref *cfu-rxn* u) (- n 1))
                    (when (= (- n 1) 0)
                      (setf (aref *cfu-isr* u) (logandc2 (aref *cfu-isr* u) #x02)))
                    (cfu-sync-irq u)
                    b))))
      (#x10 #x0F) ; UIPCR
      (#x14 (aref *cfu-isr* u))
      (#x18 (aref *cfu-bg1* u))
      (#x1C (aref *cfu-bg2* u))
      (t 0))))

(defun cfu-write (u off bytes v)
  (declare (type u8 u) (type u32 off bytes v) (ignorable bytes))
  (let ((reg (logand off #x3C)) (b (logand v #xFF)))
    (declare (type u32 reg) (type u8 b))
    (case reg
      (#x00 (if (= (aref *cfu-mr-sel* u) 0)
                (setf (aref *cfu-mr1* u) b (aref *cfu-mr-sel* u) 1)
                (setf (aref *cfu-mr2* u) b)))
      (#x08 (let ((misc (ldb (byte 3 4) b))) ; UCR commands
              (when (= misc 1) (setf (aref *cfu-mr-sel* u) 0))
              (when (= misc 2) (setf (aref *cfu-rxn* u) 0 (aref *cfu-rxh* u) 0))
              (when (= misc 3) (setf (aref *cfu-isr* u) (logior (aref *cfu-isr* u) #x01)))
              (cfu-sync-irq u)))
      (#x0C (host-write-char b)
            (setq *mb-tx-chars* (wrap 64 (+ *mb-tx-chars* 1)))
            (setf (aref *cfu-isr* u) (logior (aref *cfu-isr* u) #x01))
            (cfu-sync-irq u))
      (#x14 (setf (aref *cfu-imr* u) b)
            (cfu-sync-irq u))
      (#x18 (setf (aref *cfu-bg1* u) b))
      (#x1C (setf (aref *cfu-bg2* u) b))
      (t nil)))
  nil)

;;; ---- ColdFire PIT0..1 (#xFC080000/#xFC084000) & MCF5206 Timer1..2 ----------

(declaim (type (simple-array u16 (2)) *pit-pcsr* *pit-pmr* *pit-pcntr* *pit-presc*))
(defparameter *pit-pcsr* (make-array 2 :element-type 'u16 :initial-element 0))
(defparameter *pit-pmr* (make-array 2 :element-type 'u16 :initial-element #xFFFF))
(defparameter *pit-pcntr* (make-array 2 :element-type 'u16 :initial-element #xFFFF))
(defparameter *pit-presc* (make-array 2 :element-type 'u16 :initial-element 0))

(defun pit-irq-num (i)
  (declare (type u8 i))
  (with-machine-model (m68kb)
    (feature-case
      (:mcf5208 (+ 36 i)) ; PIT0=36, PIT1=37 *(unverified)* [QEMU]
      (t (+ 9 i)))))      ; Timer1=9, Timer2=10 *(unverified)* [QEMU]

(defun pit-sync-irq (i)
  (declare (type u8 i))
  (let ((p (aref *pit-pcsr* i)))
    (cf-irq-set (pit-irq-num i) (if (and (logbitp 2 p) (logbitp 3 p)) 1 0))) ; PIF & PIE
  nil)

(defun pit-read (i off bytes)
  (declare (type u8 i) (type u32 off bytes) (ignorable bytes))
  (case (logand off #x0E)
    (#x00 (aref *pit-pcsr* i))
    (#x02 (aref *pit-pmr* i))
    (#x04 (aref *pit-pcntr* i))
    (t 0)))

(defun pit-write (i off bytes v)
  (declare (type u8 i) (type u32 off bytes v) (ignorable bytes))
  (let ((w (logand v #xFFFF)))
    (declare (type u16 w))
    (case (logand off #x0E)
      (#x00 (let ((old (aref *pit-pcsr* i)))
              ;; PIF (bit 2) is W1C
              (let ((pif (if (logbitp 2 w) 0 (logand old 4))))
                (setf (aref *pit-pcsr* i) (logior (logandc2 w 4) pif)))
              (when (and (logbitp 0 w) (not (logbitp 0 old)))
                (setf (aref *pit-pcntr* i) (aref *pit-pmr* i)))
              (pit-sync-irq i)))
      (#x02 (setf (aref *pit-pmr* i) w)
            (when (logbitp 4 (aref *pit-pcsr* i)) ; OVW
              (setf (aref *pit-pcntr* i) w)))
      (t nil)))
  nil)

(defun pit-tick (cycles)
  (declare (type u32 cycles))
  (dotimes (i 2)
    (let ((pcsr (aref *pit-pcsr* i)))
      (declare (type u16 pcsr))
      (when (logbitp 0 pcsr) ; EN
        (let* ((pre (ash 1 (ldb (byte 4 8) pcsr)))
               (acc (+ (aref *pit-presc* i) cycles))
               (steps (floor acc pre)))
          (declare (type u32 pre acc steps))
          (setf (aref *pit-presc* i) (wrap 16 (mod acc pre)))
          (when (> steps 0)
            (let ((cnt (aref *pit-pcntr* i)))
              (declare (type u16 cnt))
              (if (<= cnt steps)
                  (progn
                    (setf (aref *pit-pcntr* i) (if (logbitp 1 pcsr) (aref *pit-pmr* i) #xFFFF)
                          (aref *pit-pcsr* i) (logior pcsr 4)) ; PIF
                    (pit-sync-irq i))
                  (setf (aref *pit-pcntr* i) (wrap 16 (- cnt steps))))))))))
  nil)

;;; ---- ColdFire FEC Fast Ethernet Controller (#xFC030000) [MCF5208RM] --------

(declaim (type (simple-array u32 (128)) *fec-regs*))
(defparameter *fec-regs* (make-array 128 :element-type 'u32 :initial-element 0))

(defun fec-read (off bytes)
  (declare (type u32 off bytes) (ignorable bytes))
  (let ((idx (ash (logand off #x1FC) -2)))
    (declare (type u32 idx))
    (if (< idx 128) (aref *fec-regs* idx) 0)))

(defun fec-write (off bytes v)
  (declare (type u32 off bytes v) (ignorable bytes))
  (let ((idx (ash (logand off #x1FC) -2)))
    (declare (type u32 idx))
    (cond
      ((= off #x004) ; EIR: W1C
       (setf (aref *fec-regs* 1) (logandc2 (aref *fec-regs* 1) v)))
      ((and (= off #x024) (logbitp 0 v)) ; ECR.RESET
       (dotimes (i 128) (setf (aref *fec-regs* i) 0)))
      ((< idx 128)
       (setf (aref *fec-regs* idx) v))
      (t nil)))
  nil)

;;; ---- NeXTcube System Control, INT, SCC (Z8530), SCSI (ESP53C9x) & VRAM -----

(declaim (type u32 *next-scr1* *next-scr2* *next-int-stat* *next-int-mask*
               *next-tmr-cnt* *next-tmr-csr* *next-fb-hash*))
(defparameter *next-scr1* #x00011002) ; NeXTcube 25 MHz MC68040 ID *(unverified)* [QEMU]
(defparameter *next-scr2* 0)
(defparameter *next-int-stat* 0)
(defparameter *next-int-mask* 0)
(defparameter *next-tmr-cnt* 0)
(defparameter *next-tmr-csr* 0)
(defparameter *next-fb-hash* 0)

(defun next-irq-update ()
  (let ((active (logand *next-int-stat* *next-int-mask*))
        (lvl 0))
    (declare (type u32 active) (type u8 lvl))
    (cond
      ((/= (logand active #xFF000000) 0) (setq lvl 7))
      ((/= (logand active #x00FF0000) 0) (setq lvl 6))
      ((/= (logand active #x0000FF00) 0) (setq lvl 5))
      ((/= (logand active #x000000FC) 0) (setq lvl 3))
      ((/= (logand active #x00000003) 0) (setq lvl 1))
      (t (setq lvl 0)))
    (setf (m68k-irq *cpu*) lvl
          (m68k-ivec *cpu*) +ivec-autovector+))
  nil)

(defun next-drain-scc ()
  (loop
    (let ((b (z8530-take-tx *next-scc* +z8530-ch-a+)))
      (declare (type u32 b))
      (when (= b 0) (return))
      (host-write-char (logand b #xFF))
      (setq *mb-tx-chars* (wrap 64 (+ *mb-tx-chars* 1)))))
  (loop
    (let ((b (z8530-take-tx *next-scc* +z8530-ch-b+)))
      (declare (type u32 b))
      (when (= b 0) (return))
      (host-write-char (logand b #xFF))
      (setq *mb-tx-chars* (wrap 64 (+ *mb-tx-chars* 1)))))
  nil)

(defun next-io-read (off bytes)
  (declare (type u32 off bytes) (ignorable bytes))
  (cond
    ((= off #x07000) *next-int-stat*)
    ((= off #x07800) *next-int-mask*)
    ((= off #x0C000) *next-scr1*)
    ((= off #x0D000) *next-scr2*)
    ((and (>= off #x14000) (< off #x14010))
     (esp53c9x-read *next-scsi* (- off #x14000)))
    ((and (>= off #x18000) (< off #x18004))
     (z8530-read *next-scc* (- off #x18000)))
    ((= off #x1A000) (ldb (byte 16 16) *next-tmr-cnt*))
    ((= off #x1A004) *next-tmr-csr*)
    ((= off #x1A008) (ldb (byte 32 0) *mb-cycles*)) ; Event counter usec approximation
    (t 0)))

(defun next-io-write (off bytes v)
  (declare (type u32 off bytes v) (ignorable bytes))
  (cond
    ((= off #x07800)
     (setq *next-int-mask* v)
     (next-irq-update))
    ((= off #x0D000)
     (setq *next-scr2* v)
     (when (logbitp 0 v) (setq *next-rom-ovl* 0)))
    ((and (>= off #x14000) (< off #x14010))
     (esp53c9x-write *next-scsi* (- off #x14000) (logand v #xFF))
     (when (/= (dev-irq *next-scsi*) 0)
       (setq *next-int-stat* (logior *next-int-stat* (ash 1 12)))
       (next-irq-update)))
    ((and (>= off #x18000) (< off #x18004))
     (z8530-write *next-scc* (- off #x18000) (logand v #xFF))
     (next-drain-scc)
     (when (/= (dev-irq *next-scc*) 0)
       (setq *next-int-stat* (logior *next-int-stat* (ash 1 17)))
       (next-irq-update)))
    ((= off #x1A000) (setq *next-tmr-cnt* (ash (logand v #xFFFF) 16)))
    ((= off #x1A004)
     (setq *next-tmr-csr* v)
     (when (logbitp 7 v)
       (setq *next-int-stat* (logandc2 *next-int-stat* (ash 1 29)))
       (next-irq-update)))
    (t nil))
  nil)

(defun next-vram-hash ()
  "32-bit FNV-1a hash of the 1120x832 2bpp NeXTcube monochrome VRAM."
  (let ((h #x811C9DC5))
    (declare (type u32 h))
    (dotimes (i (* 288 832))
      (setq h (wrap 32 (* (logxor h (mem-read 8 (+ +vram-backing+ i))) #x01000193))))
    (setq *next-fb-hash* h)
    h))

;;; ---- Classic 68k MC6850 ACIA console (#x00FF0000: +0 ctrl/stat, +2 data) ---

(defun acia-sync-irq ()
  (when (with-machine-model (m68kb) (model-has :mvme101))
    (setf (m68k-irq *cpu*) (if (/= (mc6850-irq-p *acia*) 0) 4 0)
          (m68k-ivec *cpu*) +ivec-autovector+))
  nil)

(defun acia-drain-tx ()
  (loop
    (let ((b (mc6850-take-tx *acia*)))
      (declare (type u32 b))
      (when (= b 0) (return))
      (host-write-char (logand b #xFF))
      (setq *mb-tx-chars* (wrap 64 (+ *mb-tx-chars* 1)))))
  nil)

(defun acia-io-read (off bytes)
  (declare (type u32 off bytes) (ignorable bytes))
  (prog1 (mc6850-read *acia* (logand (ash off -1) 1))
    (acia-sync-irq)))

(defun acia-io-write (off bytes v)
  (declare (type u32 off bytes v) (ignorable bytes))
  (mc6850-write *acia* (logand (ash off -1) 1) (logand v #xFF))
  (acia-drain-tx)
  (acia-sync-irq)
  nil)

(defun mb-dev-reset ()
  (setq *cf-iprh* 0 *cf-iprl* 0 *cf-imrh* #xFFFFFFFF *cf-imrl* #xFFFFFFFF
        *cf-intfrch* 0 *cf-intfrcl* 0 *sim-imr* #x3FFE *sim-ipr* 0
        *cf-active-vec* 64
        *next-scr1* #x00011002 *next-scr2* 0 *next-int-stat* 0 *next-int-mask* 0
        *next-tmr-cnt* 0 *next-tmr-csr* 0 *next-fb-hash* 0
        *mb-tx-chars* 0 *mb-unmapped* 0)
  (dotimes (i 64) (setf (aref *cf-icr* i) 0))
  (dotimes (i 16) (setf (aref *sim-icr* i) 0))
  (dotimes (u 3)
    (setf (aref *cfu-mr1* u) 0 (aref *cfu-mr2* u) 0 (aref *cfu-mr-sel* u) 0
          (aref *cfu-imr* u) 0 (aref *cfu-isr* u) #x01
          (aref *cfu-bg1* u) 0 (aref *cfu-bg2* u) 0
          (aref *cfu-rxh* u) 0 (aref *cfu-rxn* u) 0))
  (dotimes (i 2)
    (setf (aref *pit-pcsr* i) 0 (aref *pit-pmr* i) #xFFFF
          (aref *pit-pcntr* i) #xFFFF (aref *pit-presc* i) 0
          (aref *tmr-mr* i) 0 (aref *tmr-rr* i) #xFFFF
          (aref *tmr-cr* i) 0 (aref *tmr-cn* i) 0 (aref *tmr-er* i) 0
          (aref *slt-tcnt* i) 0 (aref *slt-cr* i) 0 (aref *slt-cnt* i) 0 (aref *slt-sr* i) 0))
  (dotimes (i 256) (setf (aref *sim-regs* i) 0))
  (setq *cf-rcr* 0)
  (dotimes (i 128) (setf (aref *fec-regs* i) 0))
  (z8530-reset *next-scc*)
  (mc6850-reset *acia*)
  (esp53c9x-reset *next-scsi*)
  (dev-reset *next-fb*)
  (setf (fb-addr *next-fb*) +vram-backing+
        (fb-width *next-fb*) 1120
        (fb-height *next-fb*) 832
        (fb-stride *next-fb*) 288
        (fb-format *next-fb*) +fb-argb8888+
        (fb-enabled *next-fb*) (if (with-machine-model (m68kb) (model-has :nextcube)) 1 0)
        (fb-frames *next-fb*) 0)
  nil)
