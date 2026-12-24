;;;; bus.lisp - Saturn dual SH-2 memory map and SH7604 on-chip peripherals (DIVU, FRT, INTC).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.saturn)

(declaim (type u64 *sat-unmapped*)
         (type (simple-array (unsigned-byte 32) (2)) *div-dvsr* *div-dvcr* *div-dvdnth* *div-dvdntl*)
         (type (simple-array (unsigned-byte 8) (2)) *frt-tier* *frt-ftcsr* *frt-tcr* *frt-tocr*)
         (type (simple-array (unsigned-byte 16) (2)) *frt-icr* *frt-ocra* *frt-ocrb*))

(defparameter *sat-unmapped* 0)
(defparameter *div-dvsr*   (make-array 2 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *div-dvcr*   (make-array 2 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *div-dvdnth* (make-array 2 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *div-dvdntl* (make-array 2 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *frt-tier*   (make-array 2 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *frt-ftcsr*  (make-array 2 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *frt-tcr*    (make-array 2 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *frt-tocr*   (make-array 2 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *frt-icr*    (make-array 2 :element-type '(unsigned-byte 16) :initial-element 0))
(defparameter *frt-ocra*   (make-array 2 :element-type '(unsigned-byte 16) :initial-element #xFFFF))
(defparameter *frt-ocrb*   (make-array 2 :element-type '(unsigned-byte 16) :initial-element #xFFFF))

(defun bus-reset ()
  (setq *sat-unmapped* 0)
  (dotimes (i 2)
    (setf (aref *div-dvsr* i) 0 (aref *div-dvcr* i) 0
          (aref *div-dvdnth* i) 0 (aref *div-dvdntl* i) 0
          (aref *frt-tier* i) 0 (aref *frt-ftcsr* i) 0
          (aref *frt-tcr* i) 0 (aref *frt-tocr* i) 0
          (aref *frt-icr* i) 0 (aref *frt-ocra* i) #xFFFF (aref *frt-ocrb* i) #xFFFF))
  nil)

(defun sh7604-div32 (c dvdnt)
  "32-bit signed division DVDNT / DVSR for SH-2 core C."
  (declare (type u8 c) (type u32 dvdnt))
  (let ((dvsr (sext 32 (aref *div-dvsr* c)))
        (num (sext 32 dvdnt)))
    (declare (type (signed-byte 64) dvsr num))
    (if (= dvsr 0)
        (setf (aref *div-dvcr* c) (logior (aref *div-dvcr* c) 1)
              (aref *div-dvdntl* c) (if (< num 0) #x80000000 #x7FFFFFFF)
              (aref *div-dvdnth* c) dvdnt)
        (let ((q (truncate num dvsr))
              (r (rem num dvsr)))
          (declare (type (signed-byte 64) q r))
          (setf (aref *div-dvdntl* c) (wrap 32 q)
                (aref *div-dvdnth* c) (wrap 32 r)))))
  nil)

(defun sh7604-div64 (c dvdntl)
  "64-bit signed division (DVDNTH:DVDNTL) / DVSR for SH-2 core C."
  (declare (type u8 c) (type u32 dvdntl))
  (let ((dvsr (sext 32 (aref *div-dvsr* c)))
        (num (+ (ash (sext 32 (aref *div-dvdnth* c)) 32) dvdntl)))
    (declare (type (signed-byte 64) dvsr num))
    (if (= dvsr 0)
        (setf (aref *div-dvcr* c) (logior (aref *div-dvcr* c) 1)
              (aref *div-dvdntl* c) #x7FFFFFFF)
        (let ((q (truncate num dvsr))
              (r (rem num dvsr)))
          (declare (type (signed-byte 64) q r))
          (setf (aref *div-dvdntl* c) (wrap 32 q)
                (aref *div-dvdnth* c) (wrap 32 r)))))
  nil)

;;; BY HAND (#1259): the SH7604's registers, decoded in code. Wanted: DEFDEVICE.
(defun sh7604-read8 (pa)
  (declare (type u32 pa))
  (let ((c *active-sh2*)
        (off (logand pa #x1FF))
        (frc (wrap 16 (ash *now* -3))))
    (declare (type u8 c) (type u32 off) (type u16 frc))
    (case off
      (#x010 (aref *frt-tier* c))
      (#x011 (aref *frt-ftcsr* c))
      (#x012 (ldb (byte 8 8) frc))
      (#x013 (ldb (byte 8 0) frc))
      (#x016 (aref *frt-tcr* c))
      (#x017 (aref *frt-tocr* c))
      (#x018 (ldb (byte 8 8) (aref *frt-icr* c)))
      (#x019 (ldb (byte 8 0) (aref *frt-icr* c)))
      (t 0))))

(defun sh7604-write8 (pa v)
  (declare (type u32 pa) (type u8 v))
  (let ((c *active-sh2*)
        (off (logand pa #x1FF)))
    (declare (type u8 c) (type u32 off))
    (case off
      (#x010 (setf (aref *frt-tier* c) v))
      (#x011 (setf (aref *frt-ftcsr* c) (logand (aref *frt-ftcsr* c) v)))
      (#x016 (setf (aref *frt-tcr* c) v))
      (#x017 (setf (aref *frt-tocr* c) v))))
  nil)

(defun sh7604-read32 (pa)
  (declare (type u32 pa))
  (let ((c *active-sh2*)
        (off (logand pa #x1FF)))
    (declare (type u8 c) (type u32 off))
    (case off
      (#x100 (aref *div-dvsr* c))
      (#x104 (aref *div-dvdntl* c))
      (#x108 (aref *div-dvcr* c))
      (#x110 (aref *div-dvdnth* c))
      (#x114 (aref *div-dvdntl* c))
      (#x118 (aref *div-dvdnth* c))
      (#x11C (aref *div-dvdntl* c))
      (t 0))))

(defun sh7604-write32 (pa v)
  (declare (type u32 pa v))
  (let ((c *active-sh2*)
        (off (logand pa #x1FF)))
    (declare (type u8 c) (type u32 off))
    (case off
      (#x100 (setf (aref *div-dvsr* c) v))
      (#x104 (sh7604-div32 c v))
      (#x108 (setf (aref *div-dvcr* c) v))
      (#x110 (setf (aref *div-dvdnth* c) v))
      (#x114 (sh7604-div64 c v))
      (#x118 (setf (aref *div-dvdnth* c) v))
      (#x11C (setf (aref *div-dvdntl* c) v))))
  nil)

;;; ---- what each chip does with an access of BYTES bytes (the register at OFF) -------------------
;; a size that a chip does not take counts as unmapped and reads 0

(defun sat-unmapped ()
  (setq *sat-unmapped* (+ *sat-unmapped* 1))
  0)

(defun sat-smpc-read (off bytes)
  (declare (type u32 off bytes))
  (if (= bytes 1) (smpc-read8 off) (sat-unmapped)))

(defun sat-smpc-write (off bytes v)
  (declare (type u32 off bytes v))
  (if (= bytes 1) (smpc-write8 off v) (sat-unmapped))
  nil)

(defun sat-vdp1-read (off bytes)
  (declare (type u32 off bytes))
  (case bytes
    (1 (let ((w (vdp1-read16 (logand off #x1E))))
         (declare (type u16 w))
         (if (= (logand off 1) 0) (ldb (byte 8 8) w) (ldb (byte 8 0) w))))
    (2 (vdp1-read16 off))
    (t (logior (ash (vdp1-read16 off) 16) (vdp1-read16 (+ off 2))))))

(defun sat-vdp1-write (off bytes v)
  (declare (type u32 off bytes v))
  (case bytes
    (1 (sat-unmapped))
    (2 (vdp1-write16 off v))
    (t (vdp1-write16 off (ldb (byte 16 16) v))
       (vdp1-write16 (+ off 2) (ldb (byte 16 0) v))))
  nil)

(defun sat-vdp2-read (off bytes)
  (declare (type u32 off bytes))
  (case bytes
    (1 (let ((w (vdp2-read16 (logand off #x1FE))))
         (declare (type u16 w))
         (if (= (logand off 1) 0) (ldb (byte 8 8) w) (ldb (byte 8 0) w))))
    (2 (vdp2-read16 off))
    (t (logior (ash (vdp2-read16 off) 16) (vdp2-read16 (+ off 2))))))

(defun sat-vdp2-write (off bytes v)
  (declare (type u32 off bytes v))
  (case bytes
    (1 (sat-unmapped))
    (2 (vdp2-write16 off v))
    (t (vdp2-write16 off (ldb (byte 16 16) v))
       (vdp2-write16 (+ off 2) (ldb (byte 16 0) v))))
  nil)

(defun sat-scu-read (off bytes)
  (declare (type u32 off bytes))
  (case bytes
    (1 (let ((w (scu-read32 (logand off #xFC)))
             (sh (* 8 (- 3 (logand off 3)))))
         (declare (type u32 w) (type u8 sh))
         (ldb (byte 8 sh) w)))
    (2 (let ((w (scu-read32 (logand off #xFC))))
         (declare (type u32 w))
         (if (= (logand off 2) 0) (ldb (byte 16 16) w) (ldb (byte 16 0) w))))
    (t (scu-read32 off))))

(defun sat-scu-write (off bytes v)
  (declare (type u32 off bytes v))
  (if (= bytes 4) (scu-write32 off v) (sat-unmapped))
  nil)

(defun sat-onchip-read (off bytes)
  (declare (type u32 off bytes))
  (case bytes
    (1 (sh7604-read8 off))
    (2 (logior (ash (sh7604-read8 off) 8) (sh7604-read8 (+ off 1))))
    (t (sh7604-read32 off))))

(defun sat-onchip-write (off bytes v)
  (declare (type u32 off bytes v))
  (case bytes
    (1 (sh7604-write8 off v))
    (2 (sh7604-write8 off (ldb (byte 8 8) v))
       (sh7604-write8 (+ off 1) (ldb (byte 8 0) v)))
    (t (sh7604-write32 off v)))
  nil)

(defun sat-doorbell (c bytes v)
  "a write of 16 or 32 bits latches SH-2 C's FRT input capture flag (FTCSR bit 7)"
  (declare (type u8 c) (type u32 bytes v))
  (if (= bytes 1)
      (sat-unmapped)
      (setf (aref *frt-ftcsr* c) (logior (aref *frt-ftcsr* c) #x80)
            (aref *frt-icr* c) (ldb (byte 16 0) v)))
  nil)

;;; ---- the map --------------------------------------------------------------------------------
;; Below 40000000h the chips repeat every 128 MiB (the :decode lines). Each SH-2 has its own cache RAM.

(defbusmap sat (:bits 32 :sizes (8 16 32) :order :be :aligned t
                :default (:read (sat-unmapped) :write (sat-unmapped)))
  (wramh  (:decode #xC7F00000 #x06000000) :ram +wramh-base+ :mirror #x100000)
  (wraml  (:decode #xC7F00000 #x00200000) :ram +wraml-base+ :mirror #x100000)
  (bios   (:decode #xC7F80000 #x00000000) :ram +bios-base+ :mirror #x80000)
  (cache0 #xC0000000 #x1000 :ram +cache-ram0+ :when (= *active-sh2* 0))
  (cache1 #xC0000000 #x1000 :ram +cache-ram1+)
  (vdp1-vram (:decode #xC7F80000 #x05C00000) :ram +vdp1-vram+ :mirror #x80000)
  (vdp2-vram (:decode #xC7F80000 #x05E00000) :ram +vdp2-vram+ :mirror #x80000)
  (vdp1-fb   (:decode #xC7FC0000 #x05C80000) :ram +vdp1-fb+ :mirror #x40000)
  (vdp2-cram (:decode #xC7FFF000 #x05F00000) :ram +vdp2-cram+ :mirror #x1000)
  (scsp-ram  (:decode #xC7F80000 #x05A00000) :ram +scsp-ram+ :mirror #x80000)
  (backup    (:decode #xC7FF0000 #x00180000) :ram +bup-ram+ :mirror #x10000)
  (onchip #xFFFFFE00 #x200 :read sat-onchip-read :write sat-onchip-write)
  (scu    (:decode #xC7FFFF00 #x05FE0000) :read sat-scu-read :write sat-scu-write :mirror #x100)
  (vdp2   (:decode #xC7FFFE00 #x05F80000) :read sat-vdp2-read :write sat-vdp2-write :mirror #x200)
  (vdp1   (:decode #xC7FFFFE0 #x05D00000) :read sat-vdp1-read :write sat-vdp1-write :mirror #x20)
  (smpc   (:decode #xC7FFFF80 #x00100000) :read sat-smpc-read :write sat-smpc-write :mirror #x80)
  (minit  (:decode #xC7800000 #x01000000) :write (sat-doorbell 1 bytes v))
  (sinit  (:decode #xC7800000 #x01800000) :write (sat-doorbell 0 bytes v))
  (sound  (:decode #xC7FFF000 #x05B00000) :read 0 :write :ignored)
  (cd     (:decode #xC7F80000 #x05800000) :read 0 :write :ignored)
  (cd-end (:decode #xC7FF0000 #x05880000) :read 0 :write :ignored))

(defun sat-peek32 (pa)
  "the monitor's read; it is SAT-READ32, with what that does to a device and to *SAT-UNMAPPED*"
  (declare (type u32 pa))
  (sat-read32 pa))

;;; ---- XSPE_SH_BUS hooks (redefine ISA.SH:SH-BUS-*) ------------------------------------------

(defun sh-bus-read8 (a)   (declare (type u32 a)) (sat-read8 a))
(defun sh-bus-read16 (a)  (declare (type u32 a)) (sat-read16 a))
(defun sh-bus-read32 (a)  (declare (type u32 a)) (sat-read32 a))
(defun sh-bus-write8 (a v)  (declare (type u32 a) (type u8 v))  (sat-write8 a v))
(defun sh-bus-write16 (a v) (declare (type u32 a) (type u16 v)) (sat-write16 a v))
(defun sh-bus-write32 (a v) (declare (type u32 a v))            (sat-write32 a v))
