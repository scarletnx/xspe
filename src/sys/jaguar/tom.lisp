;;;; tom.lisp - Jaguar Tom custom chip ($F00000-$F0FFFF): MEMCON1/2, VMODE, BG, BORD1/2, VI/VC,
;;;;            INT1/2, PIT0/1, CLUT, OLP Object Processor (RGB16 & CRY16 -> 320x240), Blitter,
;;;;            4 KiB GPU SRAM ($F03000-$F03FFF), and clean JRISC GPU execution refusal.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.jaguar)

(declaim (type u16 *memcon1* *memcon2* *hc* *vc* *vmode* *bg* *bord1* *bord2*
                   *vi* *pit0* *pit1* *int1-enable* *int1-pend* *obf*)
         (type u32 *olp* *pit-cnt* *op-objects* *blits-run* *vi-irqs*
                   *gpu-flags* *gpu-ctrl* *gpu-pc*
                   *a1-base* *a1-flags* *a1-pixel* *a1-step*
                   *a2-base* *a2-flags* *a2-pixel* *a2-step*
                   *b-cmd* *b-count* *b-patd-hi* *b-patd-lo*)
         (type (simple-array (unsigned-byte 16) (256)) *clut*)
         (type (simple-array (unsigned-byte 8) (4096)) *gpu-sram*))

(defparameter *memcon1* #x1861)         ; bit 0 ROMHI=1 after boot (0 when Boot ROM overlays $000000)
(defparameter *memcon2* #x35CC)
(defparameter *hc* 0)
(defparameter *vc* 0)
(defparameter *vmode* 0)
(defparameter *bg* 0)
(defparameter *bord1* 0)
(defparameter *bord2* 0)
(defparameter *vi* #xFFFF)
(defparameter *pit0* 0)
(defparameter *pit1* 0)
(defparameter *pit-cnt* 0)
(defparameter *int1-enable* 0)
(defparameter *int1-pend* 0)
(defparameter *obf* 0)
(defparameter *olp* 0)
(defparameter *op-objects* 0)
(defparameter *blits-run* 0)
(defparameter *vi-irqs* 0)
(defparameter *gpu-flags* 0)
(defparameter *gpu-ctrl* 0)
(defparameter *gpu-pc* 0)
;; Blitter state
(defparameter *a1-base* 0)
(defparameter *a1-flags* 0)
(defparameter *a1-pixel* 0)
(defparameter *a1-step* 0)
(defparameter *a2-base* 0)
(defparameter *a2-flags* 0)
(defparameter *a2-pixel* 0)
(defparameter *a2-step* 0)
(defparameter *b-cmd* 0)
(defparameter *b-count* 0)
(defparameter *b-patd-hi* 0)
(defparameter *b-patd-lo* 0)
(defparameter *clut* (make-array 256 :element-type '(unsigned-byte 16) :initial-element 0))
(defparameter *gpu-sram* (make-array 4096 :element-type '(unsigned-byte 8) :initial-element 0))

(defun tom-reset ()
  (setq *memcon1* #x1861 *memcon2* #x35CC
        *hc* 0 *vc* 0 *vmode* 0 *bg* 0 *bord1* 0 *bord2* 0
        *vi* #xFFFF *pit0* 0 *pit1* 0 *pit-cnt* 0
        *int1-enable* 0 *int1-pend* 0 *obf* 0 *olp* 0
        *op-objects* 0 *blits-run* 0 *vi-irqs* 0 *jrisc-refusals* 0
        *gpu-flags* 0 *gpu-ctrl* 0 *gpu-pc* 0
        *a1-base* 0 *a1-flags* 0 *a1-pixel* 0 *a1-step* 0
        *a2-base* 0 *a2-flags* 0 *a2-pixel* 0 *a2-step* 0
        *b-cmd* 0 *b-count* 0 *b-patd-hi* 0 *b-patd-lo* 0)
  (dotimes (i 256) (setf (aref *clut* i) 0))
  (dotimes (i 4096) (setf (aref *gpu-sram* i) 0))
  nil)

;;; ---- Interrupt controller (INT1/INT2 -> MC68000 IPL 2, user vector $40) --------------------

(defun tom-update-irq ()
  "Drive MC68000 IPL level 2 when any enabled Tom/Jerry IRQ source is pending."
  (if (/= (logand *int1-pend* *int1-enable*) 0)
      (setf (m68k-irq *cpu*) 2
            (m68k-ivec *cpu*) +tom-vector+)
      (setf (m68k-irq *cpu*) 0))
  nil)

(defun tom-raise-irq (mask)
  (declare (type u16 mask))
  (setq *int1-pend* (logior *int1-pend* (logand mask #x001F)))
  (tom-update-irq)
  nil)

(defun tom-step-pit ()
  "Tick Tom programmable timer (PIT0/PIT1) once per scanline."
  (when (and (> *pit0* 0) (> *pit1* 0))
    (if (> *pit-cnt* 0)
        (setq *pit-cnt* (- *pit-cnt* 1))
        (progn
          (setq *pit-cnt* *pit1*)
          (tom-raise-irq #x0008))))     ; bit 3: Tom PIT IRQ
  nil)

;;; ---- Jaguar RGB16 (R5-B5-G6) & CRY16 color conversion --------------------------------------

(defun rgb16-to-rgb888 (c)
  "Convert Jaguar 16-bit RGB16 (bits 15..11 R5, 10..6 B5, 5..0 G6) to #x00RRGGBB."
  (declare (type u16 c))
  (let* ((r5 (ldb (byte 5 11) c))
         (b5 (ldb (byte 5 6) c))
         (g6 (ldb (byte 6 0) c))
         (r (logior (ash r5 3) (ash r5 -2)))
         (g (logior (ash g6 2) (ash g6 -4)))
         (b (logior (ash b5 3) (ash b5 -2))))
    (declare (type u8 r5 b5 g6 r g b))
    (logior (ash r 16) (ash g 8) b)))

(defun cry16-to-rgb888 (c)
  "Convert Jaguar 16-bit CRY (bits 15..12 red chroma, 11..8 green chroma, 7..0 Y) to #x00RRGGBB."
  (declare (type u16 c))
  (let* ((cr (ldb (byte 4 12) c))
         (cg (ldb (byte 4 8) c))
         (y  (ldb (byte 8 0) c))
         (cb (if (> cr cg) cr cg))
         (rc (if (>= cr 8) 255 (* cr 34)))
         (gc (if (>= cg 8) 255 (* cg 34)))
         (bc (if (<= cb 8) 255 (* (- 15 cb) 36)))
         (r  (floor (* rc y) 255))
         (g  (floor (* gc y) 255))
         (b  (floor (* bc y) 255)))
    (declare (type u8 cr cg y cb) (type u32 rc gc bc r g b))
    (logior (ash (logand r #xFF) 16) (ash (logand g #xFF) 8) (logand b #xFF))))

(defun tom-pixel-to-rgb888 (pix)
  "Convert a 16-bit line-buffer pixel according to VMODE (MODE=0 CRY16, MODE=2/3 RGB16, VARMOD)."
  (declare (type u16 pix))
  (let ((mode (ldb (byte 2 1) *vmode*))
        (varmod (ldb (byte 1 8) *vmode*)))
    (declare (type u8 mode varmod))
    (cond ((or (= mode 2) (= mode 3)) (rgb16-to-rgb888 pix))
          ((and (= mode 0) (= varmod 1) (= (logand pix 1) 1)) (rgb16-to-rgb888 pix))
          (t (cry16-to-rgb888 pix)))))

;;; ---- Tom Object Processor (bitmap, branch, GPU, stop objects -> 320x240) -------------------

(defun dram-r32 (addr)
  (declare (type u32 addr))
  (mem-read 32 (+ +dram-base+ (logand addr #x1FFFFC))))

(defun dram-w32 (addr v)
  (declare (type u32 addr v))
  (mem-write 32 (+ +dram-base+ (logand addr #x1FFFFC)) v)
  nil)

(defun dram-r16 (addr)
  (declare (type u32 addr))
  (mem-read 16 (+ +dram-base+ (logand addr #x1FFFFE))))

(defun dram-w16 (addr v)
  (declare (type u32 addr) (type u16 v))
  (mem-write 16 (+ +dram-base+ (logand addr #x1FFFFE)) v)
  nil)

(defun dram-r8 (addr)
  (declare (type u32 addr))
  (mem-read 8 (+ +dram-base+ (logand addr #x1FFFFF))))

(defun dram-w8 (addr v)
  (declare (type u32 addr) (type u8 v))
  (mem-write 8 (+ +dram-base+ (logand addr #x1FFFFF)) v)
  nil)

;; the object processor (src/isa/jagtom): this machine walks the list and counts a bitmap's pixels, the instructions do the rest
(declaim (type op *op*))
(defvar *op* (make-op :clut *clut*))

(defun tom-draw-bitmap (s at)
  "the line of the bitmap whose first phrase at AT was just read; then that phrase is written back"
  (declare (type op s) (type u32 at))
  (let ((hi (dram-r32 (wrap 32 (+ at 8)))) (lo (dram-r32 (wrap 32 (+ at 12)))))
    (declare (type u32 hi lo))
    (op-shape-step s (logior (ash hi 32) lo)))
  (op-assemble s)
  (let ((i (op-first s)))
    (declare (type u32 i))
    (loop
      (when (>= i (op-past s)) (return))
      (setf (op-i s) i)
      (dotimes (k +op-steps+) (op-pixel-step s (aref (op-program s) k)))
      (setq i (+ i 1))))
  (op-retire-step s 0))

(defun tom-walk-op ()
  "Walk the object list from *OLP* for the line at *VC* into the line buffer."
  (when (or (= (logand *vmode* 1) 0) (= *olp* 0) (>= *olp* +dram-size+))
    (return-from tom-walk-op nil))
  (let ((s *op*))
    (declare (type op s))
    (setf (op-vc s) *vc* (op-obf s) *obf* (op-next s) (logand *olp* #x1FFFF8) (op-done s) 0)
    (dotimes (step 256)
      (let ((at (op-next s)))
        (declare (type u32 at))
        (when (or (= (op-done s) 1) (>= at +dram-size+)) (return))
        (setf (op-at s) at (op-draw s) 0 (op-irq s) 0)
        (let ((hi (dram-r32 at)) (lo (dram-r32 (wrap 32 (+ at 4)))))
          (declare (type u32 hi lo))
          (op-step s (logior (ash hi 32) lo)))
        (when (/= (op-irq s) 0) (tom-raise-irq (op-irq s)))
        (when (= (op-draw s) 1)
          (setq *op-objects* (+ *op-objects* 1))
          (tom-draw-bitmap s at)))))
  nil)

(defun tom-render-line (scanline)
  "Update VC, fire VI IRQ if VC == VI, and render visible scanline into +screen+."
  (declare (type u32 scanline))
  (setq *vc* (logand (* scanline 2) #x7FF))
  (when (and (> *vi* 0) (= *vc* (logand *vi* #x7FF)))
    (setq *vi-irqs* (+ *vi-irqs* 1))
    (tom-raise-irq #x0001))             ; bit 0: Video VI IRQ
  (when (and (>= scanline +vdisp-start+) (< scanline (+ +vdisp-start+ +screen-h+)))
    (let ((buffer (op-line *op*))
          (ground (if (/= (logand *vmode* 1) 0) *bg* (ash 1 24)))   ; the video off: black
          (row (+ +screen+ (* (- scanline +vdisp-start+) +screen-w+ 4))))
      (declare (type (simple-array u32 (320)) buffer) (type u32 ground row))
      (dotimes (x +screen-w+) (setf (aref buffer x) ground))
      (tom-walk-op)
      (dotimes (x +screen-w+)
        (let ((w (aref buffer x)))
          (declare (type u32 w))
          (mem-write 32 (+ row (* x 4)) (if (logbitp 24 w) (logand w #xFFFFFF) (tom-pixel-to-rgb888 (logand w #xFFFF))))))))
  nil)

;;; ---- Tom Blitter ($F02200-$F0229F): basic A1/A2/B_CMD fill & copy --------------------------

(defun blitter-decode-width (flags)
  "Decode Jaguar Blitter floating-point width field (bits 14..9: 4-bit exp, 2-bit mantissa)."
  (declare (type u32 flags))
  (let ((wfield (ldb (byte 6 9) flags)))
    (declare (type u32 wfield))
    (if (= wfield 0)
        320
        (let ((exp (ldb (byte 4 2) wfield))
              (man (ldb (byte 2 0) wfield)))
          (declare (type u32 exp man))
          (ash (logior 4 man) (if (>= exp 2) (- exp 2) 0))))))

(defun blitter-run (cmd)
  "Execute basic synchronous Tom Blitter fill (PATDSEL) or copy (SRCEN) on A1/A2."
  (declare (type u32 cmd))
  (setq *b-cmd* cmd
        *blits-run* (+ *blits-run* 1))
  (let* ((inner (ldb (byte 16 0) *b-count*))
         (outer (ldb (byte 16 16) *b-count*))
         (lines (if (= outer 0) 1 outer))
         (a1-depth (ldb (byte 3 3) *a1-flags*))
         (a1-bpp (cond ((= a1-depth 3) 1) ((= a1-depth 5) 4) (t 2)))
         (a1-w (blitter-decode-width *a1-flags*))
         (a2-w (blitter-decode-width *a2-flags*))
         (a1x (sext 16 (ldb (byte 16 0) *a1-pixel*)))
         (a1y (sext 16 (ldb (byte 16 16) *a1-pixel*)))
         (a2x (sext 16 (ldb (byte 16 0) *a2-pixel*)))
         (a2y (sext 16 (ldb (byte 16 16) *a2-pixel*)))
         (a1sx (sext 16 (ldb (byte 16 0) *a1-step*)))
         (a1sy (sext 16 (ldb (byte 16 16) *a1-step*)))
         (a2sx (sext 16 (ldb (byte 16 0) *a2-step*)))
         (a2sy (sext 16 (ldb (byte 16 16) *a2-step*)))
         (srcen (/= (logand cmd #x00000001) 0))
         (upda1 (/= (logand cmd #x00000200) 0))
         (upda2 (/= (logand cmd #x00000400) 0))
         (pat16 (logand *b-patd-lo* #xFFFF))
         (pat32 *b-patd-lo*))
    (declare (type u32 inner outer lines a1-bpp a1-w a2-w pat32)
             (type u16 pat16) (type u8 a1-depth)
             (type s32 a1x a1y a2x a2y a1sx a1sy a2sx a2sy))
    (dotimes (row lines)
      (dotimes (col inner)
        (let ((dst (wrap 32 (+ *a1-base* (* (+ a1x (* a1y a1-w)) a1-bpp))))
              (src (wrap 32 (+ *a2-base* (* (+ a2x (* a2y a2-w)) a1-bpp)))))
          (declare (type u32 dst src))
          (cond
            ((= a1-bpp 1)
             (let ((v (if srcen (dram-r8 src) (logand pat16 #xFF))))
               (declare (type u8 v))
               (dram-w8 dst v)))
            ((= a1-bpp 4)
             (let ((v (if srcen (dram-r32 src) pat32)))
               (declare (type u32 v))
               (dram-w32 dst v)))
            (t
             (let ((v (if srcen (dram-r16 src) pat16)))
               (declare (type u16 v))
               (dram-w16 dst v)))))
        (setq a1x (+ a1x 1) a2x (+ a2x 1)))
      (if upda1
          (setq a1x (+ a1x a1sx) a1y (+ a1y a1sy))
          (setq a1x (- a1x inner) a1y (+ a1y 1)))
      (if upda2
          (setq a2x (+ a2x a2sx) a2y (+ a2y a2sy))
          (setq a2x (- a2x inner) a2y (+ a2y 1))))
    (setq *a1-pixel* (logior (ash (logand a1y #xFFFF) 16) (logand a1x #xFFFF))
          *a2-pixel* (logior (ash (logand a2y #xFFFF) 16) (logand a2x #xFFFF))))
  nil)

;;; ---- Tom MMIO register & GPU SRAM access ($F00000-$F0FFFF) ---------------------------------

(defun gpu-sram-r8 (off)
  (declare (type u32 off))
  (aref *gpu-sram* (logand off #xFFF)))

(defun gpu-sram-w8 (off v)
  (declare (type u32 off) (type u8 v))
  (setf (aref *gpu-sram* (logand off #xFFF)) v)
  nil)

(defun tom-read16 (off)
  "Read 16-bit register/CLUT/GPU-SRAM from Tom ($F00000 + OFF)."
  (declare (type u32 off))
  (let ((o (logand off #xFFFE)))
    (declare (type u32 o))
    (cond
      ((and (>= o #x0400) (< o #x0600))
       (aref *clut* (ash (- o #x0400) -1)))
      ((and (>= o #x3000) (< o #x4000))
       (let ((s (- o #x3000)))
         (declare (type u32 s))
         (logior (ash (gpu-sram-r8 s) 8) (gpu-sram-r8 (+ s 1)))))
      ((= o #x0000) *memcon1*)
      ((= o #x0002) *memcon2*)
      ((= o #x0004) *hc*)
      ((= o #x0006) *vc*)
      ((= o #x0020) (ldb (byte 16 0) *olp*))
      ((= o #x0022) (ldb (byte 16 16) *olp*))
      ((= o #x0028) *vmode*)
      ((= o #x002A) *bord1*)
      ((= o #x002C) *bord2*)
      ((= o #x004E) *vi*)
      ((= o #x0058) *bg*)
      ((= o #x00E0) *int1-pend*)
      ;; GPU control registers
      ((= o #x2100) (ldb (byte 16 16) *gpu-flags*))
      ((= o #x2102) (ldb (byte 16 0) *gpu-flags*))
      ((= o #x2110) (ldb (byte 16 16) *gpu-pc*))
      ((= o #x2112) (ldb (byte 16 0) *gpu-pc*))
      ((= o #x2114) (ldb (byte 16 16) *gpu-ctrl*))
      ((= o #x2116) (ldb (byte 16 0) *gpu-ctrl*))
      ;; Blitter status (B_CMD read: bit 0 = 1 idle)
      ((= o #x2238) 0)
      ((= o #x223A) 1)
      ((= o #x2200) (ldb (byte 16 16) *a1-base*))
      ((= o #x2202) (ldb (byte 16 0) *a1-base*))
      ((= o #x220C) (ldb (byte 16 16) *a1-pixel*))
      ((= o #x220E) (ldb (byte 16 0) *a1-pixel*))
      (t 0))))

(defun tom-write16 (off v)
  "Write 16-bit register/CLUT/GPU-SRAM to Tom ($F00000 + OFF)."
  (declare (type u32 off) (type u16 v))
  (let ((o (logand off #xFFFE)))
    (declare (type u32 o))
    (cond
      ((and (>= o #x0400) (< o #x0600))
       (setf (aref *clut* (ash (- o #x0400) -1)) v))
      ((and (>= o #x3000) (< o #x4000))
       (let ((s (- o #x3000)))
         (declare (type u32 s))
         (gpu-sram-w8 s (ldb (byte 8 8) v))
         (gpu-sram-w8 (+ s 1) (ldb (byte 8 0) v))))
      ((= o #x0000) (setq *memcon1* v))
      ((= o #x0002) (setq *memcon2* v))
      ((= o #x0004) (setq *hc* v))
      ((= o #x0006) (setq *vc* v))
      ;; OLP is low-word at $F00020, high-word at $F00022 (68000 swaps words before writing)
      ((= o #x0020) (setq *olp* (logior (logand *olp* #xFFFF0000) (logand v #xFFF8))))
      ((= o #x0022) (setq *olp* (logior (ash (logand v #x00FF) 16) (logand *olp* #xFFFF))))
      ((= o #x0026) (setq *obf* v))
      ((= o #x0028) (setq *vmode* v))
      ((= o #x002A) (setq *bord1* v))
      ((= o #x002C) (setq *bord2* v))
      ((= o #x004E) (setq *vi* v))
      ((= o #x0050) (setq *pit0* v))
      ((= o #x0052) (setq *pit1* v *pit-cnt* v))
      ((= o #x0058) (setq *bg* v))
      ((= o #x00E0)
       (setq *int1-enable* (logand v #x001F)
             *int1-pend* (logand *int1-pend* (logxor #xFFFF (ldb (byte 5 8) v))))
       (tom-update-irq))
      ((= o #x00E2)
       ;; INT2: interrupt resume acknowledge
       (tom-update-irq))
      ;; GPU control registers ($F02100-$F0211F)
      ((= o #x2100) (setq *gpu-flags* (logior (ash v 16) (logand *gpu-flags* #xFFFF))))
      ((= o #x2102) (setq *gpu-flags* (logior (logand *gpu-flags* #xFFFF0000) v)))
      ((= o #x2110) (setq *gpu-pc* (logior (ash v 16) (logand *gpu-pc* #xFFFF))))
      ((= o #x2112) (setq *gpu-pc* (logior (logand *gpu-pc* #xFFFF0000) v)))
      ((= o #x2114) (setq *gpu-ctrl* (logior (ash v 16) (logand *gpu-ctrl* #xFFFF))))
      ((= o #x2116)
       (setq *gpu-ctrl* (logior (logand *gpu-ctrl* #xFFFF0000) (logand v #xFFFE)))
       (when (/= (logand v 1) 0)
         (setq *jrisc-refusals* (+ *jrisc-refusals* 1)
               *jag-stop* 2)
         (say 0 "jaguar: Tom JRISC GPU execution (G_CTRL GO=1, G_PC 0x"
              (hex *gpu-pc* 6) ") is not described yet")))
      ;; Blitter registers ($F02200-$F0229F)
      ((= o #x2200) (setq *a1-base* (logior (ash v 16) (logand *a1-base* #xFFFF))))
      ((= o #x2202) (setq *a1-base* (logior (logand *a1-base* #xFFFF0000) v)))
      ((= o #x2204) (setq *a1-flags* (logior (ash v 16) (logand *a1-flags* #xFFFF))))
      ((= o #x2206) (setq *a1-flags* (logior (logand *a1-flags* #xFFFF0000) v)))
      ((= o #x220C) (setq *a1-pixel* (logior (ash v 16) (logand *a1-pixel* #xFFFF))))
      ((= o #x220E) (setq *a1-pixel* (logior (logand *a1-pixel* #xFFFF0000) v)))
      ((= o #x2210) (setq *a1-step* (logior (ash v 16) (logand *a1-step* #xFFFF))))
      ((= o #x2212) (setq *a1-step* (logior (logand *a1-step* #xFFFF0000) v)))
      ((= o #x2224) (setq *a2-base* (logior (ash v 16) (logand *a2-base* #xFFFF))))
      ((= o #x2226) (setq *a2-base* (logior (logand *a2-base* #xFFFF0000) v)))
      ((= o #x2228) (setq *a2-flags* (logior (ash v 16) (logand *a2-flags* #xFFFF))))
      ((= o #x222A) (setq *a2-flags* (logior (logand *a2-flags* #xFFFF0000) v)))
      ((= o #x2230) (setq *a2-pixel* (logior (ash v 16) (logand *a2-pixel* #xFFFF))))
      ((= o #x2232) (setq *a2-pixel* (logior (logand *a2-pixel* #xFFFF0000) v)))
      ((= o #x2234) (setq *a2-step* (logior (ash v 16) (logand *a2-step* #xFFFF))))
      ((= o #x2236) (setq *a2-step* (logior (logand *a2-step* #xFFFF0000) v)))
      ((= o #x2238) (setq *b-cmd* (logior (ash v 16) (logand *b-cmd* #xFFFF))))
      ((= o #x223A) (blitter-run (logior (logand *b-cmd* #xFFFF0000) v)))
      ((= o #x223C) (setq *b-count* (logior (ash v 16) (logand *b-count* #xFFFF))))
      ((= o #x223E) (setq *b-count* (logior (logand *b-count* #xFFFF0000) v)))
      ((= o #x2268) (setq *b-patd-hi* (logior (ash v 16) (logand *b-patd-hi* #xFFFF))))
      ((= o #x226A) (setq *b-patd-hi* (logior (logand *b-patd-hi* #xFFFF0000) v)))
      ((= o #x226C) (setq *b-patd-lo* (logior (ash v 16) (logand *b-patd-lo* #xFFFF))))
      ((= o #x226E) (setq *b-patd-lo* (logior (logand *b-patd-lo* #xFFFF0000) v)))))
  nil)

(defun tom-read32 (off)
  (declare (type u32 off))
  (logior (ash (tom-read16 off) 16) (tom-read16 (+ off 2))))

(defun tom-write32 (off v)
  (declare (type u32 off v))
  (tom-write16 off (ldb (byte 16 16) v))
  (tom-write16 (+ off 2) (ldb (byte 16 0) v))
  nil)
