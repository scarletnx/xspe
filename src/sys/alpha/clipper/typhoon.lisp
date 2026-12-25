;;;; typhoon.lisp - DEC/Compaq 21272 Tsunami/Typhoon Cchip, Dchip, and Pchip0 CSRs and IRQ routing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; CSR offsets (64-bit little-endian, 64-byte stride) per [21272HRM] ch. 10 and
;;;; [QEMU] hw/alpha/typhoon.c *(unverified)*.

(in-package :sys.clipper)

(declaim (type u64 *cchip-csc* *cchip-mtr* *cchip-misc* *cchip-mpd* *cchip-drir*
               *cchip-prben* *cchip-ttr* *cchip-tdr*
               *dchip-dsc* *dchip-str* *dchip-drev* *dchip-dsc2*
               *pchip-pctl* *pchip-plat* *pchip-perror* *pchip-perrmask*
               *pchip-pmonctl* *pchip-pmoncnt*)
         (type (simple-array u64 (4)) *cchip-aar* *cchip-dim* *cchip-iic* *cchip-mpr*
               *pchip-wsba* *pchip-wsm* *pchip-tba*))
(defparameter *cchip-csc* #x0000000000000000)
(defparameter *cchip-mtr* 0)
(defparameter *cchip-misc* 0)
(defparameter *cchip-mpd* 0)
(defparameter *cchip-drir* 0)             ; Device Raw Interrupt Request (64-bit)
(defparameter *cchip-prben* 0)
(defparameter *cchip-ttr* 0)
(defparameter *cchip-tdr* 0)
(defparameter *cchip-aar* (make-array 4 :element-type 'u64 :initial-element 0))
(defparameter *cchip-dim* (make-array 4 :element-type 'u64 :initial-element 0))
(defparameter *cchip-iic* (make-array 4 :element-type 'u64 :initial-element 0))
(defparameter *cchip-mpr* (make-array 4 :element-type 'u64 :initial-element 0))

(defparameter *dchip-dsc* #x0000000000000001)
(defparameter *dchip-str* 0)
(defparameter *dchip-drev* #x0000000000000001)
(defparameter *dchip-dsc2* 0)

(defparameter *pchip-wsba* (make-array 4 :element-type 'u64 :initial-element 0))
(defparameter *pchip-wsm* (make-array 4 :element-type 'u64 :initial-element 0))
(defparameter *pchip-tba* (make-array 4 :element-type 'u64 :initial-element 0))
(defparameter *pchip-pctl* #x0000000000000040)
(defparameter *pchip-plat* 0)
(defparameter *pchip-perror* 0)
(defparameter *pchip-perrmask* 0)
(defparameter *pchip-pmonctl* 0)
(defparameter *pchip-pmoncnt* 0)

(defun typhoon-update-irq ()
  "Reflect Cchip DIR0 = DRIR & DIM0 and RTC timer IRQ into EV67 CPU interrupt state."
  (let ((dir0 (logand *cchip-drir* (aref *cchip-dim* 0)))
        (clk (logbitp 4 *cchip-misc*)))
    (declare (type u64 dir0))
    (setf (alpha-irq-pending *cpu*) (logior (if (/= dir0 0) 1 0) (if clk 2 0))
          (alpha-irq-level *cpu*) (cond (clk 5)
                                        ((/= dir0 0) 3)
                                        (t 0))))
  nil)

(defun typhoon-set-drir (bit level)
  "Set or clear Cchip DRIR interrupt input BIT (0..63; bit 55 = ISA PIC [QEMU] *(unverified)*)."
  (declare (type u32 bit level))
  (let ((mask (ash 1 (logand bit 63))))
    (declare (type u64 mask))
    (setq *cchip-drir* (if (= level 1)
                           (logior *cchip-drir* mask)
                           (logand *cchip-drir* (wrap 64 (lognot mask))))))
  (typhoon-update-irq)
  nil)

(defun typhoon-raise-clock ()
  "Assert RTC periodic clock interrupt (Cchip MISC.ITINTR bit 4, [21272HRM] 10.1.3)."
  (setq *cchip-misc* (logior *cchip-misc* #x10))
  (typhoon-update-irq)
  nil)

;;; ---- Cchip CSR access (base 0x801A0000000) ----

(defun cchip-read64 (off)
  (declare (type u32 off))
  (case (logand off #xFFC)
    (#x000 *cchip-csc*)
    (#x040 *cchip-mtr*)
    (#x080 *cchip-misc*)
    (#x0C0 *cchip-mpd*)
    (#x100 (aref *cchip-aar* 0))
    (#x140 (aref *cchip-aar* 1))
    (#x180 (aref *cchip-aar* 2))
    (#x1C0 (aref *cchip-aar* 3))
    (#x200 (aref *cchip-dim* 0))
    (#x240 (aref *cchip-dim* 1))
    (#x280 (logand *cchip-drir* (aref *cchip-dim* 0)))
    (#x2C0 (logand *cchip-drir* (aref *cchip-dim* 1)))
    (#x300 *cchip-drir*)
    (#x340 *cchip-prben*)
    (#x380 (aref *cchip-iic* 0))
    (#x3C0 (aref *cchip-iic* 1))
    (#x400 (aref *cchip-mpr* 0))
    (#x440 (aref *cchip-mpr* 1))
    (#x480 (aref *cchip-mpr* 2))
    (#x4C0 (aref *cchip-mpr* 3))
    (#x580 *cchip-ttr*)
    (#x5C0 *cchip-tdr*)
    (#x600 (aref *cchip-dim* 2))
    (#x640 (aref *cchip-dim* 3))
    (#x680 (logand *cchip-drir* (aref *cchip-dim* 2)))
    (#x6C0 (logand *cchip-drir* (aref *cchip-dim* 3)))
    (#x700 (aref *cchip-iic* 2))
    (#x740 (aref *cchip-iic* 3))
    (otherwise 0)))

(defun cchip-write64 (off v)
  (declare (type u32 off) (type u64 v))
  (case (logand off #xFFC)
    (#x000 (setq *cchip-csc* v))
    (#x040 (setq *cchip-mtr* v))
    (#x080
     ;; W1C bits in MISC (ITINTR [7:4], IPINTR [11:8], NXM [28], DEVINT)
     (setq *cchip-misc* (logandc2 *cchip-misc* (logand v #x10000FF0)))
     (typhoon-update-irq))
    (#x0C0 (setq *cchip-mpd* v))
    (#x200 (setf (aref *cchip-dim* 0) v) (typhoon-update-irq))
    (#x240 (setf (aref *cchip-dim* 1) v))
    (#x340 (setq *cchip-prben* v))
    (#x380 (setf (aref *cchip-iic* 0) v))
    (#x3C0 (setf (aref *cchip-iic* 1) v))
    (#x580 (setq *cchip-ttr* v))
    (#x5C0 (setq *cchip-tdr* v))
    (#x600 (setf (aref *cchip-dim* 2) v))
    (#x640 (setf (aref *cchip-dim* 3) v))
    (#x700 (setf (aref *cchip-iic* 2) v))
    (#x740 (setf (aref *cchip-iic* 3) v))
    (otherwise nil))
  nil)

;;; ---- Dchip CSR access (base 0x801B0000800) ----

(defun dchip-read64 (off)
  (declare (type u32 off))
  (case (logand off #xFFC)
    (#x000 *dchip-dsc*)
    (#x040 *dchip-str*)
    (#x080 *dchip-drev*)
    (#x0C0 *dchip-dsc2*)
    (otherwise 0)))

(defun dchip-write64 (off v)
  (declare (type u32 off) (type u64 v))
  (case (logand off #xFFC)
    (#x000 (setq *dchip-dsc* v))
    (#x040 (setq *dchip-str* v))
    (#x0C0 (setq *dchip-dsc2* v))
    (otherwise nil))
  nil)

;;; ---- Pchip0 CSR access (base 0x80180000000) ----

(defun pchip-read64 (off)
  (declare (type u32 off))
  (case (logand off #xFFC)
    (#x000 (aref *pchip-wsba* 0))
    (#x040 (aref *pchip-wsba* 1))
    (#x080 (aref *pchip-wsba* 2))
    (#x0C0 (aref *pchip-wsba* 3))
    (#x100 (aref *pchip-wsm* 0))
    (#x140 (aref *pchip-wsm* 1))
    (#x180 (aref *pchip-wsm* 2))
    (#x1C0 (aref *pchip-wsm* 3))
    (#x200 (aref *pchip-tba* 0))
    (#x240 (aref *pchip-tba* 1))
    (#x280 (aref *pchip-tba* 2))
    (#x2C0 (aref *pchip-tba* 3))
    (#x300 *pchip-pctl*)
    (#x340 *pchip-plat*)
    (#x3C0 *pchip-perror*)
    (#x400 *pchip-perrmask*)
    (#x500 *pchip-pmonctl*)
    (#x540 *pchip-pmoncnt*)
    (otherwise 0)))

(defun pchip-write64 (off v)
  (declare (type u32 off) (type u64 v))
  (case (logand off #xFFC)
    (#x000 (setf (aref *pchip-wsba* 0) v))
    (#x040 (setf (aref *pchip-wsba* 1) v))
    (#x080 (setf (aref *pchip-wsba* 2) v))
    (#x0C0 (setf (aref *pchip-wsba* 3) v))
    (#x100 (setf (aref *pchip-wsm* 0) v))
    (#x140 (setf (aref *pchip-wsm* 1) v))
    (#x180 (setf (aref *pchip-wsm* 2) v))
    (#x1C0 (setf (aref *pchip-wsm* 3) v))
    (#x200 (setf (aref *pchip-tba* 0) v))
    (#x240 (setf (aref *pchip-tba* 1) v))
    (#x280 (setf (aref *pchip-tba* 2) v))
    (#x2C0 (setf (aref *pchip-tba* 3) v))
    (#x300 (setq *pchip-pctl* v))
    (#x340 (setq *pchip-plat* v))
    (#x3C0 (setq *pchip-perror* (logandc2 *pchip-perror* v)))
    (#x400 (setq *pchip-perrmask* v))
    (#x440 (setq *pchip-perror* (logior *pchip-perror* v)))
    (#x500 (setq *pchip-pmonctl* v))
    (#x540 (setq *pchip-pmoncnt* v))
    (otherwise nil))
  nil)

(defun typhoon-reset ()
  ;; CSC: 1 Pchip (P1P=0), 2 Dchips; AAR0 encodes system RAM size ([21272HRM] 10.1.5)
  (setq *cchip-csc* #x0000000000000001
        *cchip-mtr* 0
        *cchip-misc* 0
        *cchip-mpd* 0
        *cchip-drir* 0
        *cchip-prben* 0
        *cchip-ttr* 0
        *cchip-tdr* 0
        *dchip-dsc* #x0000000000000001
        *dchip-str* 0
        *dchip-drev* 1
        *dchip-dsc2* 0
        *pchip-pctl* #x0000000000000040
        *pchip-plat* 0
        *pchip-perror* 0
        *pchip-perrmask* 0
        *pchip-pmonctl* 0
        *pchip-pmoncnt* 0)
  (dotimes (i 4)
    (setf (aref *cchip-aar* i) 0
          (aref *cchip-dim* i) 0
          (aref *cchip-iic* i) 0
          (aref *cchip-mpr* i) 0
          (aref *pchip-wsba* i) 0
          (aref *pchip-wsm* i) 0
          (aref *pchip-tba* i) 0))
  ;; AAR0: bit 0 = split, bits [15:12] = log2(ram_size / 16 MiB) + 1
  (let ((mb (max 16 (floor *ram-size* #x100000))))
    (declare (type u64 mb))
    (setf (aref *cchip-aar* 0) (ash (min 15 (max 1 (- (integer-length mb) 4))) 12)))
  (typhoon-update-irq)
  nil)
