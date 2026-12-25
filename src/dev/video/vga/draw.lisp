;;;; draw.lisp - the std VGA's picture, bound to src/isa/vgavid/pixel.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The pixel rules live in src/isa/vgavid/pixel.lisp (DEFISA ISA.VGAVID:SCREEN);
;;;; this file computes mode geometry (VGA-SIZE) and per-scanline CRTC addresses,
;;;; latches rows for CPU and GPU presentation (VGA-ROWS, VGA-LATCH-PICTURE), and
;;;; serves single-pixel queries (VGA-PIXEL) through ISA.VGAVID:SCREEN-STEP.

(in-package :dev.video.vga)

(defun vga-text-p (v)
  "the text mode: GR6 bit 0 clear"
  (declare (type vga v))
  (not (logbitp 0 (gr v 6))))

(defun blank-p (v)
  (declare (type vga v))
  (not (logbitp 5 (vga-ari v))))

(defun cell-width (v)
  (declare (type vga v))
  (let ((s1 (seq v 1)))
    (declare (type u32 s1))
    (cond ((logbitp 3 s1) 16) ((logbitp 0 s1) 8) (t 9))))

(defun cell-height (v)
  (declare (type vga v))
  (+ (logand (cr v 9) #x1F) 1))

(defun disp-lines (v)
  "the CRTC's displayed lines"
  (declare (type vga v))
  (+ (logior (cr v #x12) (ash (logand (cr v 7) 2) 7) (ash (logand (cr v 7) #x40) 3)) 1))

(defun text-rows (v)
  (declare (type vga v))
  (if (= (cr v 6) 100) 100 (floor (disp-lines v) (cell-height v))))

(defun shift-mode (v)
  (declare (type vga v))
  (logand (ash (gr v 5) -5) 3))

(defun planar-double-p (v)
  "the 16- and 4-colour modes with SR1 bit 3: each dot twice"
  (declare (type vga v))
  (and (< (shift-mode v) 2) (logbitp 3 (seq v 1))))

(defun drawn-size (v)
  "the size of the mode as it is set, blank or not"
  (declare (type vga v))
  (let ((w 0) (h 0))
    (declare (type u32 w h))
    (cond ((vga-vbe-p v) (setq w (vbe v +vbe-xres+) h (vbe v +vbe-yres+)))
          ((vga-text-p v) (setq w (* (+ (cr v 1) 1) (cell-width v)) h (* (text-rows v) (cell-height v))))
          (t (setq w (* (+ (cr v 1) 1) 8) h (disp-lines v))
             (when (planar-double-p v) (setq w (* w 2)))))
    (logior (logand w #xFFFF) (ash (logand h #xFFFF) 16))))

(defun vga-size (v)
  "the picture's size, width + 65536 x height: the mode's, the last one while blanked"
  (declare (type vga v))
  (unless (blank-p v)
    (setf (vga-lastsize v) (drawn-size v)))
  (vga-lastsize v))

;;; ---- scanline addressing & mode selection --------------------------------------------------

(defun font-base (v map)
  "the byte of plane 2 where character map MAP (0 or 1, the attribute's bit 3) starts"
  (declare (type vga v) (type u32 map))
  (let* ((s3 (seq v 3))
         (sel (if (= map 0)
                  (logior (logand (ash s3 -4) 1) (logand (ash s3 1) 6))
                  (logior (logand (ash s3 -5) 1) (logand (ash s3 -1) 6)))))
    (declare (type u32 s3 sel))
    (+ (* sel 32768) 2)))

(defun lines-counted (n mask)
  "the lines K below N with K & MASK = MASK: the CRTC's line address steps"
  (declare (type u32 n mask))
  (let ((r (* (ash n -2) (case mask (0 4) (3 1) (t 2)))))
    (declare (type u32 r))
    (dotimes (j (logand n 3))
      (when (= (logand (+ (logand n #xFFFFFFFC) j) mask) mask) (setq r (+ r 1))))
    r))

(defun line-addr (v y)
  "the memory byte where line Y of a graphics mode starts ([QEMU-PC] vga_draw_graphic's addr)"
  (declare (type vga v) (type u32 y))
  (let* ((vbe (vga-vbe-p v))
         (lo (if vbe (vga-vline v) (ash (cr v #x13) 3)))
         (start (if vbe (vga-vstart v) (logior (ash (cr v #xC) 8) (cr v #xD))))
         (lc (if vbe 65535 (logior (cr v #x18) (ash (logand (cr v 7) #x10) 4) (ash (logand (cr v 9) #x40) 3))))
         (ds (ash (cr v 9) -7))
         (ms (if (logbitp 0 (cr v #x17)) (- (ash (+ (logand (cr v 9) #x1F) 1) ds) 1) ds))
         (mask (logxor (logand (cr v #x17) 3) 3))
         (y1 (floor y (+ ms 1)))
         (a (if (> y lc)
                (* lo (- (lines-counted y1 mask) (lines-counted (floor (+ lc 1) (+ ms 1)) mask)))
                (+ (* start 4) (* lo (lines-counted y1 mask))))))
    (declare (type u32 lo start lc ds ms mask y1 a))
    (unless (logbitp 0 (cr v #x17))
      (let ((sh (+ 14 (logand (ash (cr v #x17) -6) 1))))
        (declare (type u32 sh))
        (setq a (logior (logand a (wrap 32 (lognot (ash 1 sh)))) (ash (logand y1 1) sh)))))
    (unless (logbitp 1 (cr v #x17))
      (setq a (logior (logand a #xFFFF7FFF) (ash (logand y1 2) 14))))
    (wrap 32 a)))

(defun vga-mode-opcode (v)
  "the ISA.VGAVID:SCREEN opcode for V's current display mode"
  (declare (type vga v))
  (cond
    ((blank-p v) isa.vgavid:+mode-blank+)
    ((and (not (vga-vbe-p v)) (vga-text-p v))
     (case (cell-width v)
       (8 isa.vgavid:+mode-text8+)
       (16 isa.vgavid:+mode-text16+)
       (t isa.vgavid:+mode-text9+)))
    ((vga-vbe-p v)
     (case (vbe v +vbe-bpp+)
       (8 isa.vgavid:+mode-vbe8+)
       (15 isa.vgavid:+mode-vbe15+)
       (16 isa.vgavid:+mode-vbe16+)
       (24 isa.vgavid:+mode-vbe24+)
       (32 isa.vgavid:+mode-vbe32+)
       (t (if (= (shift-mode v) 0) isa.vgavid:+mode-planar4+ isa.vgavid:+mode-planar2+))))
    ((>= (shift-mode v) 2) isa.vgavid:+mode-chain4+)
    ((= (shift-mode v) 0) isa.vgavid:+mode-planar4+)
    (t isa.vgavid:+mode-planar2+)))

(defun vga-dac-word (v i)
  "DAC entry I packed as raw #x00RRGGBB"
  (declare (type vga v) (type u32 i))
  (let ((r (logand (rf v (+ +pal+ (* i 3))) #xFF))
        (g (logand (rf v (+ +pal+ (* i 3) 1)) #xFF))
        (b (logand (rf v (+ +pal+ (* i 3) 2)) #xFF)))
    (declare (type u32 r g b))
    (logior (ash r 16) (ash g 8) b)))

;;; ---- picture rows for CPU and GPU presentation ---------------------------------------------

(defconstant +vga-rows-max-w+ 1280)
(defconstant +vga-rows-max-h+ 1024)

(declaim (type vga *vga-active*)
         (type u32 *vga-now-w* *vga-now-h* *vga-frame-words*
               *vga-line-mode* *vga-line-row* *vga-line-vmask* *vga-line-pmask*
               *vga-line-dbl* *vga-line-dac8* *vga-line-p54s* *vga-line-ar14*
               *vga-line-cell* *vga-line-font0* *vga-line-font1*
               *vga-line-blink* *vga-line-dup9* *vga-line-cur* *vga-line-vsize*))

(defvar *vga-active* (make-vga))
(defparameter *vga-now-w* 0)
(defparameter *vga-now-h* 0)
(defparameter *vga-frame-words* 0)
(defparameter *vga-line-mode* 0)
(defparameter *vga-line-row* 0)
(defparameter *vga-line-vmask* #xFFFFFF)
(defparameter *vga-line-pmask* #xFFFFFFFF)
(defparameter *vga-line-dbl* 0)
(defparameter *vga-line-dac8* 0)
(defparameter *vga-line-p54s* 0)
(defparameter *vga-line-ar14* 0)
(defparameter *vga-line-cell* 0)
(defparameter *vga-line-font0* 2)
(defparameter *vga-line-font1* 2)
(defparameter *vga-line-blink* 0)
(defparameter *vga-line-dup9* 0)
(defparameter *vga-line-cur* #x1000000)
(defparameter *vga-line-vsize* #x1000000)
(define-run-variables *vga-active* *vga-now-w* *vga-now-h* *vga-frame-words*
  *vga-line-mode* *vga-line-row* *vga-line-vmask* *vga-line-pmask*
  *vga-line-dbl* *vga-line-dac8* *vga-line-p54s* *vga-line-ar14*
  *vga-line-cell* *vga-line-font0* *vga-line-font1*
  *vga-line-blink* *vga-line-dup9* *vga-line-cur* *vga-line-vsize*)

(define-picture-rows vga-rows
  :isa isa.vgavid:screen :step isa.vgavid:screen-step :state (isa.vgavid:make-screen)
  :size (+vga-rows-max-w+ +vga-rows-max-h+)
  :now (*vga-now-w* *vga-now-h*)
  :x isa.vgavid::x :y isa.vgavid::y :colour isa.vgavid::rgb
  :program (1 k *vga-line-mode*)
  :values ((isa.vgavid::row *vga-line-row*)
           (isa.vgavid::vmask *vga-line-vmask*)
           (isa.vgavid::pmask *vga-line-pmask*)
           (isa.vgavid::dbl *vga-line-dbl*)
           (isa.vgavid::dac8 *vga-line-dac8*)
           (isa.vgavid::p54s *vga-line-p54s*)
           (isa.vgavid::ar14 *vga-line-ar14*)
           (isa.vgavid::line *vga-line-cell*)
           (isa.vgavid::font0 *vga-line-font0*)
           (isa.vgavid::font1 *vga-line-font1*)
           (isa.vgavid::blink *vga-line-blink*)
           (isa.vgavid::dup9 *vga-line-dup9*)
           (isa.vgavid::cur *vga-line-cur*)
           (isa.vgavid::vsize *vga-line-vsize*))
  :memories ((isa.vgavid::dac 256 i (vga-dac-word *vga-active* i))
             (isa.vgavid::ar 16 i (logand (ar *vga-active* i) #x3F))
             (isa.vgavid::vram 4194304 i (vram32 *vga-active* (ash i 2))
                               :words *vga-frame-words*)))

(defun vga-prepare-line (v y mode)
  "populate the per-line row, text scanline, and cursor registers for scanline Y"
  (declare (type vga v) (type u32 y mode))
  (cond
    ((= mode isa.vgavid:+mode-blank+)
     (setq *vga-line-row* 0 *vga-line-cell* 0 *vga-line-cur* #x1000000))
    ((or (= mode isa.vgavid:+mode-text8+) (= mode isa.vgavid:+mode-text9+) (= mode isa.vgavid:+mode-text16+))
     (let* ((ch (cell-height v))
            (cy (floor y ch))
            (line (- y (* cy ch)))
            (lo (ash (cr v #x13) 3))
            (start (logior (ash (cr v #xC) 8) (cr v #xD)))
            (lc (logior (cr v #x18) (ash (logand (cr v 7) #x10) 4) (ash (logand (cr v 9) #x40) 3)))
            (split (floor (+ lc (- ch 1)) ch))
            (off (if (and (> lc 0) (>= cy split)) (* (- cy split) lo) (+ (* start 4) (* cy lo))))
            (cur (logior (ash (cr v #xE) 8) (cr v #xF)))
            (ls (logand (cr v #xA) #x1F))
            (le (min (logand (cr v #xB) #x1F) (- ch 1)))
            (cur-on (and (not (logbitp 5 (cr v #xA))) (>= le ls) (< ls ch) (>= line ls) (<= line le))))
       (declare (type u32 ch cy line lo start lc split off cur ls le))
       (setq *vga-line-row* (min off #x1000000)
             *vga-line-cell* (logand line #x1F)
             *vga-line-cur* (if cur-on (* cur 4) #x1000000))))
    (t
     (setq *vga-line-row* (logand (line-addr v y) (- (vga-vsize v) 1))
           *vga-line-cell* 0
           *vga-line-cur* #x1000000)))
  nil)

(defun vga-prepare-frame (v mode)
  "populate the frame-constant register values for MODE"
  (declare (type vga v) (type u32 mode))
  (setq *vga-line-mode* mode
        *vga-line-vmask* (logand (- (vga-vsize v) 1) #xFFFFFF)
        *vga-line-pmask* (mask16 (logand (ar v #x12) #xF))
        *vga-line-dbl* (if (planar-double-p v) 1 0)
        *vga-line-dac8* (logand (vga-dac8 v) 1)
        *vga-line-p54s* (if (logbitp 7 (ar v #x10)) 1 0)
        *vga-line-ar14* (logand (ar v #x14) #xF)
        *vga-line-font0* (font-base v 0)
        *vga-line-font1* (font-base v 1)
        *vga-line-blink* (if (logbitp 3 (ar v #x10)) 1 0)
        *vga-line-dup9* (if (logbitp 2 (ar v #x10)) 1 0)
        *vga-line-vsize* (min (vga-vsize v) #x1000000))
  nil)

(defun vga-latch-picture (v)
  "latch all scanlines of V into VGA-ROWS for CPU and GPU presentation"
  (declare (type vga v))
  (let* ((sz (vga-size v))
         (w (logand sz #xFFFF))
         (h (ash sz -16)))
    (declare (type u32 sz w h))
    (setq *vga-active* v)
    (if (and (> w 0) (> h 0) (<= w +vga-rows-max-w+) (<= h +vga-rows-max-h+))
        (let ((mode (vga-mode-opcode v))
              (vwords (ash (vga-vsize v) -2))
              (max-row 0))
          (declare (type u32 mode vwords max-row))
          (setq *vga-now-w* w *vga-now-h* h)
          (vga-prepare-frame v mode)
          (dotimes (y h)
            (vga-prepare-line v y mode)
            (when (> *vga-line-row* max-row) (setq max-row *vga-line-row*))
            (vga-rows-line y))
          (let ((row-bytes (cond
                             ((= mode isa.vgavid:+mode-blank+) 0)
                             ((or (= mode isa.vgavid:+mode-text8+) (= mode isa.vgavid:+mode-text9+) (= mode isa.vgavid:+mode-text16+))
                              (* (+ (cr v 1) 1) 4))
                             ((or (= mode isa.vgavid:+mode-planar4+) (= mode isa.vgavid:+mode-planar2+)) 0)
                             ((= mode isa.vgavid:+mode-chain4+) (ash (+ w 1) -1))
                             ((= mode isa.vgavid:+mode-vbe8+) w)
                             ((or (= mode isa.vgavid:+mode-vbe15+) (= mode isa.vgavid:+mode-vbe16+)) (ash w 1))
                             ((= mode isa.vgavid:+mode-vbe24+) (* w 3))
                             (t (ash w 2)))))
            (declare (type u32 row-bytes))
            (setq *vga-frame-words*
                  (cond
                    ((= mode isa.vgavid:+mode-blank+) 0)
                    ((or (= mode isa.vgavid:+mode-planar4+) (= mode isa.vgavid:+mode-planar2+)) (min vwords 65536))
                    ((or (= mode isa.vgavid:+mode-text8+) (= mode isa.vgavid:+mode-text9+) (= mode isa.vgavid:+mode-text16+))
                     (if (<= (+ max-row row-bytes) (vga-vsize v))
                         (min vwords (max 65536 (ash (+ max-row row-bytes 3) -2)))
                         vwords))
                    ((<= (+ max-row row-bytes) (vga-vsize v))
                     (min vwords (ash (+ max-row row-bytes 3) -2)))
                    (t vwords)))))
        (setq *vga-rows-draws* 0)))
  nil)

(defun vga-pixel (v x y)
  "the picture's pixel at X, Y as #xRRGGBBAA (black while blanked), via ISA.VGAVID:SCREEN-STEP"
  (declare (type vga v) (type u32 x y))
  (let ((mode (vga-mode-opcode v))
        (s *vga-px*))
    (declare (type u32 mode))
    (when (= mode isa.vgavid:+mode-blank+)
      (return-from vga-pixel #x000000FF))
    (unless (and (= *vga-px-vram* (vga-vram v)) (= *vga-px-seq* (vga-vram-seq v)))
      (let ((nw (ash (vga-vsize v) -2))
            (arr (isa.vgavid::screen-vram s)))
        (declare (type u32 nw))
        (dotimes (i nw) (setf (aref arr i) (vram32 v (ash i 2))))
        (setq *vga-px-vram* (vga-vram v) *vga-px-seq* (vga-vram-seq v))))
    (unless (= *vga-px-pal-seq* (vga-pal-seq v))
      (let ((darr (isa.vgavid::screen-dac s))
            (aarr (isa.vgavid::screen-ar s)))
        (dotimes (i 256) (setf (aref darr i) (vga-dac-word v i)))
        (dotimes (i 16) (setf (aref aarr i) (logand (ar v i) #x3F)))
        (setq *vga-px-pal-seq* (vga-pal-seq v))))
    (vga-prepare-frame v mode)
    (vga-prepare-line v y mode)
    (setf (isa.vgavid::screen-row s) *vga-line-row*
          (isa.vgavid::screen-vmask s) *vga-line-vmask*
          (isa.vgavid::screen-pmask s) *vga-line-pmask*
          (isa.vgavid::screen-dbl s) *vga-line-dbl*
          (isa.vgavid::screen-dac8 s) *vga-line-dac8*
          (isa.vgavid::screen-p54s s) *vga-line-p54s*
          (isa.vgavid::screen-ar14 s) *vga-line-ar14*
          (isa.vgavid::screen-line s) *vga-line-cell*
          (isa.vgavid::screen-font0 s) *vga-line-font0*
          (isa.vgavid::screen-font1 s) *vga-line-font1*
          (isa.vgavid::screen-blink s) *vga-line-blink*
          (isa.vgavid::screen-dup9 s) *vga-line-dup9*
          (isa.vgavid::screen-cur s) *vga-line-cur*
          (isa.vgavid::screen-vsize s) *vga-line-vsize*
          (isa.vgavid::screen-x s) (logand x #x3FFF)
          (isa.vgavid::screen-y s) (logand y #x3FFF))
    (isa.vgavid:screen-step s mode)
    (logior (ash (isa.vgavid::screen-rgb s) 8) #xFF)))
