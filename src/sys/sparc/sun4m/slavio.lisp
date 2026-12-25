;;;; slavio.lisp - Sun sun4m IOMMU, Slavio intctl/timer/misc, M48T08 NVRAM, dual Z8530 ESCC, ESP SCSI, TCX/CG3 DAC.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware description from [SUN4M], [Z8530], and [NCR53C9X]; QEMU sun4m
;;;; register offsets and interrupt bit assignments *(unverified)* from [QEMU].

(in-package :sys.sun4m)

(declaim (type z8530 *escc-ser* *escc-kbd*)
         (type esp53c9x *esp*)
         (type u32 *iommu-ctl* *iommu-base* *iommu-tsb*
                   *int-pend-cpu* *int-pend-sys* *int-mask-sys* *int-target*
                   *tmr-sys-lim* *tmr-sys-cnt* *tmr-cpu-lim* *tmr-cpu-cnt* *tmr-cfg*
                   *misc-cfg* *misc-aux1* *misc-aux2* *misc-sysctrl* *misc-leds*
                   *dac-addr* *dac-comp*)
         (type (simple-array u8 (8192)) *nvram*))
(defvar *escc-ser* (make-z8530))
(defvar *escc-kbd* (make-z8530))
(defvar *esp* (make-esp53c9x))
(defparameter *iommu-ctl* #x04000000)
(defparameter *iommu-base* 0)
(defparameter *iommu-tsb* 0)
(defparameter *int-pend-cpu* 0)
(defparameter *int-pend-sys* 0)
(defparameter *int-mask-sys* #xFFFFFFFF)
(defparameter *int-target* 0)
(defparameter *tmr-sys-lim* 0)
(defparameter *tmr-sys-cnt* 0)
(defparameter *tmr-cpu-lim* 0)
(defparameter *tmr-cpu-cnt* 0)
(defparameter *tmr-cfg* 0)
(defparameter *misc-cfg* 0)
(defparameter *misc-aux1* 0)
(defparameter *misc-aux2* 0)
(defparameter *misc-sysctrl* 0)
(defparameter *misc-leds* 0)
(defparameter *dac-addr* 0)
(defparameter *dac-comp* 0)
(defparameter *nvram* (make-array 8192 :element-type 'u8 :initial-element 0))

(defun slavio-init-idprom ()
  "Populate Sun IDPROM at top of M48T08 NVRAM (0x1FD8..0x1FE7) with valid XOR checksum."
  (let ((mid (with-machine-model (sun4m) (model-value :machine-id)))
        (base #x1FD8)
        (csum 0))
    (declare (type u32 mid base) (type u8 csum))
    (setf (aref *nvram* (+ base 0)) #x01
          (aref *nvram* (+ base 1)) (wrap 8 mid)
          (aref *nvram* (+ base 2)) #x52
          (aref *nvram* (+ base 3)) #x54
          (aref *nvram* (+ base 4)) #x00
          (aref *nvram* (+ base 5)) #x12
          (aref *nvram* (+ base 6)) #x34
          (aref *nvram* (+ base 7)) #x56)
    (dotimes (i 15) (setq csum (logxor csum (aref *nvram* (+ base i)))))
    (setf (aref *nvram* (+ base 15)) csum))
  nil)

(defun slavio-reset ()
  (z8530-reset *escc-ser*)
  (z8530-reset *escc-kbd*)
  (esp53c9x-reset *esp*)
  (setq *iommu-ctl* #x04000000 *iommu-base* 0 *iommu-tsb* 0
        *int-pend-cpu* 0 *int-pend-sys* 0 *int-mask-sys* #xFFFFFFFF *int-target* 0
        *tmr-sys-lim* 0 *tmr-sys-cnt* 0 *tmr-cpu-lim* 0 *tmr-cpu-cnt* 0 *tmr-cfg* 0
        *misc-cfg* 0 *misc-aux1* 0 *misc-aux2* 0 *misc-sysctrl* 0 *misc-leds* 0
        *dac-addr* 0 *dac-comp* 0)
  (dotimes (i 256)
    (setf (aref *clut* i) (logior (ash i 24) (ash i 16) (ash i 8) #xFF)))
  (slavio-init-idprom)
  nil)

(defun slavio-drain-escc ()
  (let ((a (z8530-take-tx *escc-ser* +z8530-ch-a+)))
    (declare (type u32 a))
    (when (/= a 0) (host-write-char (wrap 8 (- a 256)))))
  (let ((b (z8530-take-tx *escc-ser* +z8530-ch-b+)))
    (declare (type u32 b))
    (when (/= b 0) (host-write-char (wrap 8 (- b 256)))))
  nil)

(defun slavio-pil ()
  "Compute active SPARC v8 PIL (0..15) from Slavio interrupt pending/mask registers."
  (let ((active (logandc2 *int-pend-sys* *int-mask-sys*))
        (pil 0))
    (declare (type u32 active) (type u8 pil))
    ;; Global mask bit 31 disables all interrupts when set ([SUN4M])
    (when (logbitp 31 *int-mask-sys*) (return-from slavio-pil 0))
    (when (/= (logand *int-pend-cpu* #x80000000) 0) (setq pil 14)) ; CPU timer (PIL 14)
    (when (and (< pil 12) (logbitp 15 active)) (setq pil 12))      ; ESCC serial (PIL 12)
    (when (and (< pil 10) (logbitp 19 active)) (setq pil 10))      ; System timer (PIL 10)
    (when (and (< pil 4)  (logbitp 18 active)) (setq pil 4))       ; ESP SCSI (PIL 4)
    pil))

(defun slavio-tick (cycles)
  "Advance Slavio system (PIL 10) and CPU (PIL 14) timers (500 ns ticks in bits [30:9])."
  (declare (type u32 cycles))
  (let ((step (ash (max 1 (ash cycles -4)) 9)))
    (declare (type u32 step))
    (when (/= *tmr-sys-lim* 0)
      (setq *tmr-sys-cnt* (logand (+ *tmr-sys-cnt* step) #x7FFFFE00))
      (when (>= *tmr-sys-cnt* (logand *tmr-sys-lim* #x7FFFFE00))
        (setq *tmr-sys-cnt* 0
              *tmr-sys-lim* (logior *tmr-sys-lim* #x80000000)
              *int-pend-sys* (logior *int-pend-sys* (ash 1 19)))))
    (when (/= *tmr-cpu-lim* 0)
      (setq *tmr-cpu-cnt* (logand (+ *tmr-cpu-cnt* step) #x7FFFFE00))
      (when (>= *tmr-cpu-cnt* (logand *tmr-cpu-lim* #x7FFFFE00))
        (setq *tmr-cpu-cnt* 0
              *tmr-cpu-lim* (logior *tmr-cpu-lim* #x80000000)
              *int-pend-cpu* (logior *int-pend-cpu* #x80000000)))))
  (if (/= (dev-irq *escc-ser*) 0)
      (setq *int-pend-sys* (logior *int-pend-sys* (ash 1 15)))
      (setq *int-pend-sys* (logandc2 *int-pend-sys* (ash 1 15))))
  (if (/= (dev-irq *esp*) 0)
      (setq *int-pend-sys* (logior *int-pend-sys* (ash 1 18)))
      (setq *int-pend-sys* (logandc2 *int-pend-sys* (ash 1 18))))
  nil)

;;; ---- Slavio / IOMMU / ESCC / TCX DAC register accessors --------------------

(defun iommu-read32 (off)
  (declare (type u32 off))
  (case (logand off #x1C)
    (#x00 *iommu-ctl*)
    (#x04 *iommu-base*)
    (t 0)))

(defun iommu-write32 (off val)
  (declare (type u32 off val))
  (case (logand off #x1C)
    (#x00 (setq *iommu-ctl* (logior #x04000000 (logand val #x000000FF))))
    (#x04 (setq *iommu-base* val))
    (t nil))
  nil)

(defun slavio-reg-read (off size)
  "Read Slavio sub-blocks relative to :slavio-base:
   +200000h NVRAM/M48T08, +D00000h Timers, +E00000h IntCtl, +800000h..+F00000h Misc."
  (declare (type u32 off size) (ignorable size))
  (cond
    ;; M48T08 NVRAM / IDPROM (+200000h..+201FFFh)
    ((and (>= off #x200000) (< off #x202000))
     (aref *nvram* (- off #x200000)))
    ;; Slavio Timers (+D00000h CPU timer, +D10000h System timer)
    ((and (>= off #xD00000) (< off #xD00010))
     (case (logand off #x0C)
       (#x00 (prog1 *tmr-cpu-lim* (setq *tmr-cpu-lim* (logand *tmr-cpu-lim* #x7FFFFFFF))))
       (#x04 *tmr-cpu-cnt*)
       (t 0)))
    ((and (>= off #xD10000) (< off #xD10020))
     (case (logand off #x1C)
       (#x00 (prog1 *tmr-sys-lim* (setq *tmr-sys-lim* (logand *tmr-sys-lim* #x7FFFFFFF))))
       (#x04 *tmr-sys-cnt*)
       (#x10 *tmr-cfg*)
       (t 0)))
    ;; Slavio Interrupt Controller (+E00000h per-CPU, +E10000h system)
    ((and (>= off #xE00000) (< off #xE00010))
     (if (= (logand off #x0C) 0) *int-pend-cpu* 0))
    ((and (>= off #xE10000) (< off #xE10020))
     (case (logand off #x1C)
       (#x00 *int-pend-sys*)
       (#x04 *int-mask-sys*)
       (#x10 *int-target*)
       (t 0)))
    ;; Slavio Misc (+800000h..+F00000h)
    ((and (>= off #x800000) (< off #x900000)) *misc-cfg*)
    ((and (>= off #x900000) (< off #xA00000)) *misc-aux1*)
    ((and (>= off #xA00000) (< off #xB00000)) *misc-aux2*)
    ((and (>= off #xF00000) (< off #xF10000)) *misc-sysctrl*)
    (t 0)))

(defun slavio-reg-write (off size val)
  (declare (type u32 off size val) (ignorable size))
  (cond
    ((and (>= off #x200000) (< off #x202000))
     (setf (aref *nvram* (- off #x200000)) (wrap 8 val)))
    ((and (>= off #xD00000) (< off #xD00010))
     (when (= (logand off #x0C) 0) (setq *tmr-cpu-lim* val *tmr-cpu-cnt* 0)))
    ((and (>= off #xD10000) (< off #xD10020))
     (case (logand off #x1C)
       (#x00 (setq *tmr-sys-lim* val *tmr-sys-cnt* 0))
       (#x10 (setq *tmr-cfg* val))
       (t nil)))
    ((and (>= off #xE00000) (< off #xE00010))
     (case (logand off #x0C)
       (#x04 (setq *int-pend-cpu* (logandc2 *int-pend-cpu* val)))
       (#x08 (setq *int-pend-cpu* (logior *int-pend-cpu* val)))
       (t nil)))
    ((and (>= off #xE10000) (< off #xE10020))
     (case (logand off #x1C)
       (#x08 (setq *int-mask-sys* (logandc2 *int-mask-sys* val)))
       (#x0C (setq *int-mask-sys* (logior *int-mask-sys* val)))
       (#x10 (setq *int-target* val))
       (t nil)))
    ((and (>= off #x800000) (< off #x900000)) (setq *misc-cfg* val))
    ((and (>= off #x900000) (< off #xA00000)) (setq *misc-aux1* val))
    ((and (>= off #xA00000) (< off #xB00000)) (setq *misc-aux2* val))
    ((and (>= off #xF00000) (< off #xF10000))
     (setq *misc-sysctrl* val)
     (when (logbitp 0 val) (setq *stop-why* +stop-halt+)))
    (t nil))
  nil)

(defun escc-mmio-read (off)
  "Sun Z8530 ESCC mapping: +0000 kbd/mouse, +100000 serial (2-byte stride: B-ctrl, B-data, A-ctrl, A-data)."
  (declare (type u32 off))
  (let ((chip (if (>= off #x100000) *escc-ser* *escc-kbd*))
        (reg (logand (ash off -1) 3)))
    (declare (type u32 reg))
    (z8530-read chip reg)))

(defun escc-mmio-write (off val)
  (declare (type u32 off val))
  (let ((chip (if (>= off #x100000) *escc-ser* *escc-kbd*))
        (reg (logand (ash off -1) 3)))
    (declare (type u32 reg))
    (z8530-write chip reg (wrap 8 val))
    (when (>= off #x100000) (slavio-drain-escc)))
  nil)
