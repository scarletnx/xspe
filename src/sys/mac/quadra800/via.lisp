;;;; via.lisp - Dual 6522 Versatile Interface Adapters (VIA1 at $50F00000 IPL 1, VIA2 at $50F02000 IPL 2).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [MAME] (6522via.cpp, mac.cpp, macquadra800.cpp) and [QEMU]
;;;; (hw/misc/mac_via.c, hw/m68k/q800.c facts, no code copied):
;;;; Classic Macintosh 512-byte register stride (reg = (addr >> 9) & 15):
;;;;   0 ORB/IRB   1 ORA/IRA (VIA1 bit 4 = ROM overlay; VIA2 bits 5:0 = active-low NuBus slot IRQs)
;;;;   2 DDRB      3 DDRA
;;;;   4 T1C-L     5 T1C-H     6 T1L-L     7 T1L-H
;;;;   8 T2C-L     9 T2C-H    10 SR       11 ACR (bit 6 = T1 free-run, bits 4:2 = SR mode)
;;;;  12 PCR      13 IFR      14 IER      15 ORA-NH
;;;;
;;;; IFR/IER bits:
;;;;   bit 6 = Timer 1    bit 5 = Timer 2    bit 4 = CB1 (VIA2: ASC/EASC sound)
;;;;   bit 3 = CB2 (VIA2: ESP SCSI IRQ)      bit 2 = SR (VIA1: ADB/Egret/CUDA/Keyboard)
;;;;   bit 1 = CA1 (VIA1: 60 Hz VBlank, VIA2: DAFB/NuBus slot IRQ)
;;;;   bit 0 = CA2 (VIA1: 1 Hz RTC, VIA2: ESP SCSI DRQ)
;;;;
;;;; Macintosh interrupt priority encoder (highest wins):
;;;;   IPL 7: NMI (programmer's switch)
;;;;   IPL 4: Z85C30 ESCC serial (*scc-irq*)
;;;;   IPL 3: DP83932 SONIC Ethernet (*sonic-irq*)
;;;;   IPL 2: VIA2 (DAFB/NuBus/SCSI/EASC)
;;;;   IPL 1: VIA1 (VBlank/Timers/ADB-CUDA/1Hz RTC)

(in-package :sys.mac)

;; Two VIAs stored flat: idx 0 = VIA1, idx 1 = VIA2 (16 registers each)
;; (+via-...+ register offsets and +via-irq-...+ masks live in sched.lisp)
(declaim (type (simple-array u8 (32)) *via-regs*)
         (type (simple-array u16 (2)) *via-t1c* *via-t1l* *via-t2c* *via-t2l*)
         (type (simple-array u8 (2)) *via-t1-on* *via-t2-on* *via-sr-cnt*))

(defparameter *via-regs*   (make-array 32 :element-type 'u8 :initial-element 0))
(defparameter *via-t1c*    (make-array 2 :element-type 'u16 :initial-element #xFFFF))
(defparameter *via-t1l*    (make-array 2 :element-type 'u16 :initial-element #xFFFF))
(defparameter *via-t2c*    (make-array 2 :element-type 'u16 :initial-element #xFFFF))
(defparameter *via-t2l*    (make-array 2 :element-type 'u16 :initial-element #xFFFF))
(defparameter *via-t1-on*  (make-array 2 :element-type 'u8 :initial-element 0))
(defparameter *via-t2-on*  (make-array 2 :element-type 'u8 :initial-element 0))
(defparameter *via-sr-cnt* (make-array 2 :element-type 'u8 :initial-element 0))

(defun via-reg (v r)
  (declare (type u8 v r))
  (aref *via-regs* (+ (* v 16) r)))

(defun set-via-reg (v r val)
  (declare (type u8 v r val))
  (setf (aref *via-regs* (+ (* v 16) r)) val)
  nil)

(defun via-irq-active-p (v)
  (declare (type u8 v))
  (/= (logand (via-reg v +via-ifr+) (via-reg v +via-ier+) #x7F) 0))

(defun q8-update-irq ()
  "recompute 68k IPL from NMI (7), ESCC (4), SONIC (3), VIA2 (2), and VIA1 (1)"
  (let ((lvl 0))
    (declare (type u8 lvl))
    (cond
      ((/= *mac-nmi* 0)   (setq lvl 7))
      ((/= *scc-irq* 0)   (setq lvl 4))
      ((/= *sonic-irq* 0) (setq lvl 3))
      ((via-irq-active-p 1) (setq lvl 2))
      ((via-irq-active-p 0) (setq lvl 1)))
    (setf (m68k-irq *cpu*) lvl))
  nil)

(defun via-power-on ()
  (dotimes (i 32) (setf (aref *via-regs* i) 0))
  (dotimes (v 2)
    (setf (aref *via-t1c* v) #xFFFF
          (aref *via-t1l* v) #xFFFF
          (aref *via-t2c* v) #xFFFF
          (aref *via-t2l* v) #xFFFF
          (aref *via-t1-on* v) 0
          (aref *via-t2-on* v) 0
          (aref *via-sr-cnt* v) 0))
  ;; VIA1 ORA bit 4 reflects ROM overlay state on power-on; VIA2 ORA bits 5:0 = slot IRQs high (inactive)
  (set-via-reg 0 +via-ora+ (if (= *rom-overlay* 1) #x10 0))
  (set-via-reg 0 +via-orb+ #x38) ; TIP/BYTEACK/TREQ deasserted high
  (set-via-reg 1 +via-ora+ #x7F)
  (setq *via-accum* 0)
  (q8-update-irq)
  nil)

(defun via-raise-ifr (v mask)
  (declare (type u8 v mask))
  (set-via-reg v +via-ifr+ (logior (via-reg v +via-ifr+) (logand mask #x7F)))
  (q8-update-irq)
  nil)

(defun via-tick (cpu-cycles)
  "advance VIA1/VIA2 timers & shift registers (783.36 kHz: 1 tick per 42 cycles at 33 MHz)"
  (declare (type u32 cpu-cycles))
  (let* ((div (mac-via-div))
         (acc (+ *via-accum* cpu-cycles))
         (ticks (floor acc div)))
    (declare (type u32 div acc ticks))
    (setq *via-accum* (- acc (* ticks div)))
    (when (> ticks 0)
      (dotimes (v 2)
        ;; Timer 1
        (when (= (aref *via-t1-on* v) 1)
          (let ((c (aref *via-t1c* v)))
            (declare (type u16 c))
            (if (<= c ticks)
                (progn
                  (via-raise-ifr v +via-irq-t1+)
                  (if (/= (logand (via-reg v +via-acr+) #x40) 0)
                      (setf (aref *via-t1c* v) (aref *via-t1l* v))
                      (setf (aref *via-t1c* v) #xFFFF
                            (aref *via-t1-on* v) 0)))
                (setf (aref *via-t1c* v) (wrap 16 (- c ticks))))))
        ;; Timer 2 (one-shot)
        (when (= (aref *via-t2-on* v) 1)
          (let ((c (aref *via-t2c* v)))
            (declare (type u16 c))
            (if (<= c ticks)
                (progn
                  (via-raise-ifr v +via-irq-t2+)
                  (setf (aref *via-t2c* v) #xFFFF
                        (aref *via-t2-on* v) 0))
                (setf (aref *via-t2c* v) (wrap 16 (- c ticks))))))
        ;; 6522 Shift Register internal-clock countdown (ACR bits 4:2 in {1,2,4,5,6})
        (let ((sc (aref *via-sr-cnt* v)))
          (declare (type u8 sc))
          (when (> sc 0)
            (if (<= sc ticks)
                (progn
                  (setf (aref *via-sr-cnt* v) 0)
                  (via-raise-ifr v +via-irq-sr+))
                (setf (aref *via-sr-cnt* v) (wrap 8 (- sc ticks)))))))))
  nil)

;;; Each register of both VIAs: offset 16 * VIA + reg, I the VIA.
(defun via-ack (v mask)
  "clear the flags MASK of VIA V"
  (declare (type u8 v mask))
  (set-via-reg v +via-ifr+ (logand (via-reg v +via-ifr+) (logxor mask #x7F)))
  (q8-update-irq)
  nil)

(defun via-overlay (v val)
  "VIA1 PA4 controls the ROM overlay at $00000000 when a ROM is present"
  (declare (type u8 v val))
  (when (= v 0)
    (setq *rom-overlay* (if (and (> *rom-size* 0) (/= (logand val #x10) 0)) 1 0)))
  nil)

(defun via-sr-start (v)
  "Trigger internal 8-bit shift countdown if ACR shift mode uses Phi2/T2 clock."
  (declare (type u8 v))
  (let ((mode (ldb (byte 3 2) (via-reg v +via-acr+))))
    (declare (type u8 mode))
    (when (or (= mode 1) (= mode 2) (= mode 5) (= mode 6))
      (setf (aref *via-sr-cnt* v) 8)))
  nil)

(defdevice q8-via :size #x20 :width 8)
(defdevreg q8-via orb  (#x00 :count 2 :stride 16) :place (aref *via-regs* (+ (* i 16) +via-orb+))
  :read (let ((raw (via-reg i +via-orb+)))
          (declare (type u8 raw))
          (if (= i 0)
              ;; Reflect CUDA/Egret TREQ (bit 3, active-low) when configured as input
              (if (= (logand (via-reg 0 +via-ddrb+) #x08) 0)
                  (if (= *cuda-treq* 0) (logand raw #xF7) (logior raw #x08))
                  raw)
              raw))
  :write ((when (= i 0) (adb-via1-orb-write v))))
(defdevreg q8-via ora  (#x01 :count 2 :stride 16) :place (aref *via-regs* (+ (* i 16) +via-ora+))
  :read (let ((raw (via-reg i +via-ora+)))
          (declare (type u8 raw))
          (if (= i 1)
              ;; VIA2 IRA bit 0 = active-low Slot 9 (DAFB) IRQ
              (if (/= *dafb-irq* 0) (logand raw #xFE) (logior raw #x01))
              raw))
  :write ((via-overlay i v)))
(defdevreg q8-via ddrb (#x02 :count 2 :stride 16) :place (aref *via-regs* (+ (* i 16) +via-ddrb+)))
(defdevreg q8-via ddra (#x03 :count 2 :stride 16) :place (aref *via-regs* (+ (* i 16) +via-ddra+)))
;; timers: the counter is read, the latch is written; the counter's low byte read acknowledges
(defdevreg q8-via t1cl (#x04 :count 2 :stride 16) :access :ro :read-acts t
  :read (progn (via-ack i +via-irq-t1+) (logand (aref *via-t1c* i) #xFF)))
(defdevreg q8-via t1cl-latch (#x04 :count 2 :stride 16) :access :wo :place (ldb (byte 8 0) (aref *via-t1l* i)))
(defdevreg q8-via t1ch (#x05 :count 2 :stride 16) :access :ro :place (ldb (byte 8 8) (aref *via-t1c* i)))
(defdevreg q8-via t1ch-load (#x05 :count 2 :stride 16) :access :wo :place (ldb (byte 8 8) (aref *via-t1l* i))
  :write ((setf (aref *via-t1c* i) (aref *via-t1l* i)
                (aref *via-t1-on* i) 1)
          (via-ack i +via-irq-t1+)))
(defdevreg q8-via t1ll (#x06 :count 2 :stride 16) :place (ldb (byte 8 0) (aref *via-t1l* i)))
(defdevreg q8-via t1lh (#x07 :count 2 :stride 16) :place (ldb (byte 8 8) (aref *via-t1l* i))
  :write ((via-ack i +via-irq-t1+)))
(defdevreg q8-via t2cl (#x08 :count 2 :stride 16) :access :ro :read-acts t
  :read (progn (via-ack i +via-irq-t2+) (logand (aref *via-t2c* i) #xFF)))
(defdevreg q8-via t2cl-latch (#x08 :count 2 :stride 16) :access :wo :place (ldb (byte 8 0) (aref *via-t2l* i)))
(defdevreg q8-via t2ch (#x09 :count 2 :stride 16) :access :ro :place (ldb (byte 8 8) (aref *via-t2c* i)))
(defdevreg q8-via t2ch-load (#x09 :count 2 :stride 16) :access :wo :place (ldb (byte 8 8) (aref *via-t2l* i))
  :write ((setf (aref *via-t2c* i) (aref *via-t2l* i)
                (aref *via-t2-on* i) 1)
          (via-ack i +via-irq-t2+)))
;; Shift Register: read/write acknowledges SR IFR and triggers internal shift when configured
(defdevreg q8-via sr   (#x0A :count 2 :stride 16) :place (aref *via-regs* (+ (* i 16) +via-sr+)) :read-acts t
  :read (progn (via-ack i +via-irq-sr+) (via-sr-start i) (via-reg i +via-sr+))
  :write ((via-ack i +via-irq-sr+)
          (via-sr-start i)
          (when (= i 0) (adb-via1-sr-write v))))
(defdevreg q8-via acr  (#x0B :count 2 :stride 16) :place (aref *via-regs* (+ (* i 16) +via-acr+)))
(defdevreg q8-via pcr  (#x0C :count 2 :stride 16) :place (aref *via-regs* (+ (* i 16) +via-pcr+)))
;; IFR: bit 7 says that an enabled flag is up; a 1 written clears a flag
(defdevreg q8-via ifr  (#x0D :count 2 :stride 16) :place (aref *via-regs* (+ (* i 16) +via-ifr+))
  :fields ((flags 0 7 :w1c))
  :read (let ((f (logand (via-reg i +via-ifr+) #x7F)))
          (declare (type u8 f))
          (if (via-irq-active-p i) (logior f #x80) f))
  :write ((set-via-reg i +via-ifr+ (logand (via-reg i +via-ifr+) #x7F))
          (q8-update-irq)))
;; IER: bit 7 written says whether the 1s set or clear the enables
(defdevreg q8-via ier  (#x0E :count 2 :stride 16) :place (aref *via-regs* (+ (* i 16) +via-ier+))
  :keep 0 :ones #x80
  :write ((set-via-reg i +via-ier+
                       (if (/= (logand v #x80) 0)
                           (logior (logand old #x7F) (logand v #x7F))
                           (logand old (logxor (logand v #x7F) #x7F))))
          (q8-update-irq)))
(defdevreg q8-via ora-nh (#x0F :count 2 :stride 16) :access :ro :read (via-reg i +via-ora+))
(defdevreg q8-via ora-nh-w (#x0F :count 2 :stride 16) :access :wo :place (aref *via-regs* (+ (* i 16) +via-ora+))
  :write ((via-overlay i v)))
(define-device-access q8-via :read q8-via-read :write q8-via-write)

(defun via-read8 (v reg)
  (declare (type u8 v reg))
  (if (< reg 16) (q8-via-read (+ (* v 16) reg)) 0))

(defun via-write8 (v reg val)
  (declare (type u8 v reg val))
  (when (< reg 16)
    (q8-via-write (+ (* v 16) reg) val))
  nil)
