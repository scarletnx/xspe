;;;; sec.lisp - Xenon on-die 1BL Boot ROM, 64 KiB secure SRAM, eFuses, Security Engine and BIU/POST.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Xenon internal SoC blocks under PA 0x200_0000_0000 ([FREE60]; internal register
;;;; details *(unverified: from [XENON-EMU])*):
;;;;   0x200_0000_0000 .. 0x200_0000_7FFF  32 KiB immutable on-die 1BL Boot ROM
;;;;   0x200_0001_0000 .. 0x200_0001_FFFF  64 KiB on-die secure scratchpad SRAM (CB/CD stage)
;;;;   0x200_0002_0000 .. 0x200_0002_FFFF  Security Engine & 12 x 64-bit eFuse lines (stride 0x200)
;;;;     +0x0000 .. +0x1600  Fuseset 0..11 (64-bit big-endian at line * 0x200):
;;;;       line 0: factory config (retail 0xC0FFFFFFFFFFFFFF / devkit)
;;;;       line 1: console type / unlock bits
;;;;       line 2: CB/CF lockdown value (LDV)
;;;;       line 3 & 5: CPU key high 64 bits (redundant copy)
;;;;       line 4 & 6: CPU key low 64 bits (redundant copy)
;;;;       line 7..11: update / pairing LDV counters
;;;;     +0x6000 .. +0x601F  Hardware RNG control/status & 64-bit random data
;;;;   0x200_0006_0000 .. 0x200_0006_FFFF  SoC BIU / CBA / Timebase / POST bus:
;;;;     +0x1010  POST_OUT (8-bit bootloader checkpoint written at bits 63:56 or low byte)
;;;;     +0x1018  POST_STATUS / debug latch
;;;;     +0x11A0  TIMEBASE_CTRL (bit 0 timebase enable)
;;;;     +0x0000..+0x1FFF  BIU/CBA routing and clock/PLL status registers

(in-package :sys.x360.hw)

(defconstant +rom-base+  #x20000000000)
(defconstant +rom-size+  #x8000)         ; 32 KiB 1BL Boot ROM
(defconstant +sram-base+ #x20000010000)
(defconstant +sram-size+ #x10000)        ; 64 KiB on-die secure SRAM

(declaim (type (simple-array u8 (32768)) *rom*)
         (type (simple-array u8 (65536)) *sram*)
         (type (simple-array u64 (12)) *efuses*)
         (type (simple-array u64 (512)) *biu-regs*)
         (type u64 *rng-state* *post-count*)
         (type u32 *rom-loaded* *post-code* *soc-tb-enabled*))
(defparameter *rom*        (make-array 32768 :element-type 'u8 :initial-element 0))
(defparameter *sram*       (make-array 65536 :element-type 'u8 :initial-element 0))
(defparameter *efuses*     (make-array 12 :element-type 'u64 :initial-element 0))
(defparameter *biu-regs*   (make-array 512 :element-type 'u64 :initial-element 0))
(defparameter *rng-state*  #x58454E4F4E333630) ; deterministic PRNG seed for hardware RNG
(defparameter *rom-loaded* 0)
(defparameter *post-code*  0)
(defparameter *post-count* 0)
(defparameter *soc-tb-enabled* 1)

(defun sec-init-default-fuses ()
  "Populate default retail/test eFuse lines consistent with the active X360HW revision."
  (dotimes (i 12) (setf (aref *efuses* i) 0))
  ;; Line 0: retail factory config; Line 1: retail console flags ([FREE60])
  (setf (aref *efuses* 0) #xC0FFFFFFFFFFFFFF
        (aref *efuses* 1) #x0F0F0F0F0F0F0FF0
        (aref *efuses* 2) #x0000000000000000
        ;; Synthetic non-secret test CPU key (lines 3/5 hi, 4/6 lo) — real dumps stay local via --fuses
        (aref *efuses* 3) #x0000000000000000
        (aref *efuses* 4) #x0000000000000000
        (aref *efuses* 5) #x0000000000000000
        (aref *efuses* 6) #x0000000000000000
        ;; Board-revision hint in line 7 (LDV = 1)
        (aref *efuses* 7) (wrap 64 (ash 1 (- 64 (hw-rev-board-id)))))
  nil)

(defun sec-set-cpukey (hi lo)
  "Write 128-bit CPU key (HI, LO) into eFuse lines 3/5 and 4/6."
  (declare (type u64 hi lo))
  (setf (aref *efuses* 3) hi
        (aref *efuses* 4) lo
        (aref *efuses* 5) hi
        (aref *efuses* 6) lo)
  nil)

(defun sec-reset ()
  (dotimes (i 65536) (setf (aref *sram* i) 0))
  (dotimes (i 512) (setf (aref *biu-regs* i) 0))
  (sec-init-default-fuses)
  (setq *rng-state* #x58454E4F4E333630
        *post-code* 0
        *post-count* 0
        *soc-tb-enabled* 1)
  nil)

;;; ---- 1BL Boot ROM and Secure SRAM byte-array accessors (big-endian) -----------------------

(defun rom-read (off bytes)
  (declare (type u64 off) (type u32 bytes))
  (let ((o (wrap 32 (logand off #x7FFF)))
        (v 0))
    (declare (type u32 o) (type u64 v))
    (dotimes (k bytes v)
      (setq v (logior (ash v 8) (aref *rom* (logand (+ o k) #x7FFF)))))))

(defun rom-write (off bytes v)
  "1BL Boot ROM is immutable; writes are ignored."
  (declare (type u64 off v) (type u32 bytes) (ignore off bytes v))
  nil)

(defun sram-read (off bytes)
  (declare (type u64 off) (type u32 bytes))
  (let ((o (wrap 32 (logand off #xFFFF)))
        (v 0))
    (declare (type u32 o) (type u64 v))
    (dotimes (k bytes v)
      (setq v (logior (ash v 8) (aref *sram* (logand (+ o k) #xFFFF)))))))

(defun sram-write (off bytes v)
  (declare (type u64 off v) (type u32 bytes))
  (let ((o (wrap 32 (logand off #xFFFF))))
    (declare (type u32 o))
    (dotimes (k bytes)
      (let ((shift (* 8 (- (- bytes 1) k))))
        (declare (type u32 shift))
        (setf (aref *sram* (logand (+ o k) #xFFFF)) (wrap 8 (ash v (- shift)))))))
  nil)

(defun sec-load-1bl (src-va len)
  "Copy up to 32 KiB of 1BL Boot ROM bytes from staging VA SRC-VA into *rom*."
  (declare (type u32 src-va len))
  (let ((n (min len +rom-size+)))
    (declare (type u32 n))
    (dotimes (i +rom-size+) (setf (aref *rom* i) 0))
    (dotimes (i n) (setf (aref *rom* i) (mem-read 8 (wrap 32 (+ src-va i)))))
    (setq *rom-loaded* 1))
  nil)

(defun sec-load-fuses (src-va len)
  "Load eFuses from a 96-byte raw binary dump (12 x big-endian u64) or ASCII hex lines at SRC-VA."
  (declare (type u32 src-va len))
  (cond
    ((= len 96)
     (dotimes (i 12)
       (setf (aref *efuses* i) (mem-read 64 (wrap 32 (+ src-va (* i 8))) :be))))
    ((= len 16)
     (sec-set-cpukey (mem-read 64 src-va :be)
                     (mem-read 64 (wrap 32 (+ src-va 8)) :be)))
    (t
     ;; Parse up to 12 lines of 16 hex digits (tolerant of "fuseset NN:" prefixes and whitespace)
     (let ((pos 0) (line 0) (acc 0) (ndig 0))
       (declare (type u32 pos line ndig) (type u64 acc))
       (loop
         (when (or (>= pos len) (>= line 12)) (return))
         (let ((ch (mem-read 8 (wrap 32 (+ src-va pos)))))
           (declare (type u8 ch))
           (setq pos (+ pos 1))
           (cond
             ((and (>= ch 48) (<= ch 57))
              (setq acc (wrap 64 (logior (ash acc 4) (- ch 48))) ndig (+ ndig 1)))
             ((and (>= ch 65) (<= ch 70))
              (setq acc (wrap 64 (logior (ash acc 4) (+ 10 (- ch 65)))) ndig (+ ndig 1)))
             ((and (>= ch 97) (<= ch 102))
              (setq acc (wrap 64 (logior (ash acc 4) (+ 10 (- ch 97)))) ndig (+ ndig 1)))
             ((= ch 58) ; ':' ends a "fuseset NN:" prefix
              (setq acc 0 ndig 0))
             ((or (= ch 10) (= ch 13))
              (when (>= ndig 16)
                (setf (aref *efuses* line) acc)
                (setq line (+ line 1)))
              (setq acc 0 ndig 0)))
           (when (= ndig 16)
             (setf (aref *efuses* line) acc)
             (setq line (+ line 1) acc 0 ndig 0)))))))
  nil)

;;; ---- Security Engine & eFuse MMIO (0x200_0002_0000, 64 KiB) -------------------------------

(defun sec-rng-next ()
  "xorshift64* step for deterministic hardware RNG readout."
  (let ((x *rng-state*))
    (declare (type u64 x))
    (setq x (logxor x (ash x -12))
          x (logxor x (wrap 64 (ash x 25)))
          x (logxor x (ash x -27))
          *rng-state* x)
    (wrap 64 (* x #x2545F4914F6CDD1D))))

(defun sec-read64 (o)
  (declare (type u32 o))
  (cond
    ;; 12 eFuse lines at stride 0x200 (0x0000..0x1600)
    ((and (< o #x1800) (= (logand o #x1FF) 0))
     (aref *efuses* (ash o -9)))
    ;; Hardware RNG status (+0x6000: ready bit) & data (+0x6008)
    ((= o #x6000) #x0000000000000001)
    ((= o #x6008) (sec-rng-next))
    (t 0)))

(defun sec-read (off bytes)
  (declare (type u64 off) (type u32 bytes))
  (let* ((o (wrap 32 (logand off #xFFFF)))
         (w (sec-read64 (logand o #xFFFFFFF8))))
    (declare (type u32 o) (type u64 w))
    (case bytes
      (8 w)
      (4 (if (= (logand o 4) 0) (wrap 32 (ash w -32)) (wrap 32 w)))
      (2 (wrap 16 (ash w (- (* 8 (- 6 (logand o 6)))))))
      (t (wrap 8 (ash w (- (* 8 (- 7 (logand o 7))))))))))

(defun sec-write (off bytes v)
  "eFuses are read-only at runtime (burning requires physical voltage rail); RNG control ignored."
  (declare (type u64 off v) (type u32 bytes) (ignore off bytes v))
  nil)

;;; ---- SoC BIU / CBA / POST bus / Timebase (0x200_0006_0000, 64 KiB) ------------------------

(defun biu-read (off bytes)
  (declare (type u64 off) (type u32 bytes))
  (let* ((o (wrap 32 (logand off #xFFFF)))
         (w (cond
              ((= (logand o #xFFF8) #x1010) (ash (wrap 64 *post-code*) 56))
              ((= (logand o #xFFF8) #x11A0) (wrap 64 *soc-tb-enabled*))
              ((< o #x1000) (aref *biu-regs* (ash o -3)))
              (t 0))))
    (declare (type u32 o) (type u64 w))
    (case bytes
      (8 w)
      (4 (if (= (logand o 4) 0) (wrap 32 (ash w -32)) (wrap 32 w)))
      (2 (wrap 16 (ash w (- (* 8 (- 6 (logand o 6)))))))
      (t (wrap 8 (ash w (- (* 8 (- 7 (logand o 7))))))))))

(defun biu-write (off bytes v)
  (declare (type u64 off v) (type u32 bytes))
  (let ((o (wrap 32 (logand off #xFFFF))))
    (declare (type u32 o))
    (cond
      ((= (logand o #xFFF8) #x1010)
       (let ((code (if (= bytes 8) (wrap 8 (ash v -56)) (wrap 8 v))))
         (declare (type u8 code))
         (setq *post-code* code
               *post-count* (wrap 64 (+ *post-count* 1)))
         (say 1 "x360: POST " (hex code 2) " (pc " (hex *pc-now* 16) ")")))
      ((= (logand o #xFFF8) #x11A0)
       (let ((nv (mmio-be64-merge (wrap 64 *soc-tb-enabled*) o bytes v)))
         (declare (type u64 nv))
         (setq *soc-tb-enabled* (wrap 32 (logand nv 1)))))
      ((< o #x1000)
       (let ((idx (ash o -3)))
         (declare (type u32 idx))
         (setf (aref *biu-regs* idx) (mmio-be64-merge (aref *biu-regs* idx) o bytes v))))))
  nil)

(defun say-sec ()
  (say 1 "x360: sec: 1bl=" (udec *rom-loaded*)
       " post=" (hex *post-code* 2) " (" (udec *post-count*) " writes)"
       " fuse0=" (hex (aref *efuses* 0) 16)
       " rev=" (udec (hw-rev-board-id)))
  nil)
