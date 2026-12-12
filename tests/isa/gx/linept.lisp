;;;; linept.lisp - GX's lines, line strips and points: width, point size, aspect, interpolation, texture offsets, pipeline.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Each case sends the words libogc's GX sends through the write-gather pipe
;;;; for opcodes A8h (lines), B0h (line strips) and B8h (points), then prints
;;;; rendered pixels, counts and an EFB region hash; every expected value is
;;;; worked out by hand from BP 22h, BP 30h and the EFB rules (README.md).

(in-package :isa.gx)

(declaim (type flipper *g*))
(defvar *g* (make-flipper))

(defun show (what v)
  (format t "~A:~{ ~X~}~%" what (if (listp v) v (list v))))

(defun f32w (f) (f32-bits (float f 1.0)))
(defun push8 (b) (gx-fifo-push *g* 1 b))
(defun push16 (h) (gx-fifo-push *g* 2 h))
(defun push32 (w) (gx-fifo-push *g* 4 w))
(defun bp-load (reg v) (push8 #x61) (push32 (logior (ash reg 24) (logand v #xFFFFFF))))
(defun cp-load (reg v) (push8 #x08) (push8 reg) (push32 v))
(defun xf-load (addr &rest words)
  (push8 #x10) (push16 (- (length words) 1)) (push16 addr) (dolist (w words) (push32 w)))

(defun vertex (x y z color s tt)
  (push32 (f32w x)) (push32 (f32w y)) (push32 (f32w z)) (push32 color) (push32 (f32w s)) (push32 (f32w tt)))

(defun pix (x y) (gx-peek-color *g* x y 1))

(defun tev-pass ()
  "stage 0: d = the rasterised colour and alpha, as GX_PASSCLR"
  (bp-load #xC0 (logior 10 (ash 15 4) (ash 15 8) (ash 15 12) (ash 1 19)))
  (bp-load #xC1 (logior (ash 5 4) (ash 7 7) (ash 7 10) (ash 7 13) (ash 1 19))))

(defun set-lp (lw ps lo po half)
  (bp-load #x22 (logior (logand lw 255) (ash (logand ps 255) 8)
                        (ash (logand lo 7) 16) (ash (logand po 7) 19)
                        (ash (logand half 1) 22))))

(defun region-hash (x0 y0 w h)
  "FNV-1a 32-bit hash of the EFB rectangle (X0, Y0, W, H)"
  (let ((acc #x811C9DC5))
    (dotimes (dy h)
      (dotimes (dx w)
        (let ((c (pix (+ x0 dx) (+ y0 dy))))
          (dotimes (b 4)
            (setq acc (logand #xFFFFFFFF (* (logxor acc (ldb (byte 8 (* 8 b)) c)) #x01000193)))))))
    acc))

(defun setup ()
  (gx-reset *g*)
  ;; vertex format 0: position XYZ f32, colour 0 RGBA8, texture 0 ST f32; all three direct
  (cp-load #x50 (logior (ash 1 9) (ash 1 13)))
  (cp-load #x60 1)
  (cp-load #x70 (logior 1 (ash 4 1) (ash 1 13) (ash 5 14) (ash 1 21) (ash 4 22)))
  (xf-load 0 (f32w 1) 0 0 0 0 (f32w 1) 0 0 0 0 (f32w 1) 0)
  (xf-load #xF0 (f32w 1) 0 0 0 0 (f32w 1) 0 0 0 0 (f32w 1) 0)
  (xf-load #x1018 (ash 60 6))
  ;; guOrtho(0, 480, 0, 640, 0, 10), viewport 640 x 480
  (xf-load #x1020 (f32w (/ 2.0 640)) (f32w -1) (f32w (/ -1.0 240)) (f32w 1) (f32w -0.1) (f32w -1) 1)
  (xf-load #x101A (f32w 320) (f32w -240) (f32w 16777215) (f32w 662) (f32w 582) (f32w 16777215))
  (xf-load #x1009 1)
  (xf-load #x100E 1) (xf-load #x1010 1)
  (xf-load #x103F 1) (xf-load #x1040 (ash 5 7))
  (bp-load #x00 (logior 1 (ash 1 4)))
  (bp-load #x20 (logior 342 (ash 342 12))) (bp-load #x21 (logior (+ 479 342) (ash (+ 639 342) 12)))
  (bp-load #x59 (logior 171 (ash 171 10)))
  (bp-load #xF6 4) (bp-load #xF7 (logior 2 (ash 3 2)))
  (bp-load #xF3 (logior (ash 7 16) (ash 7 19)))
  (bp-load #x41 8) (bp-load #x43 (ash 1 6))
  (bp-load #x28 0)
  (tev-pass))

(defun run-linept ()
  (setup)
  ;; 1. Horizontal 1 px line (linesize = 6): (10, 10.5) to (20, 10.5) covers x=10..19, y=10 (10 pixels)
  (set-lp 6 6 0 0 0)
  (push8 #xA8) (push16 2)
  (vertex 10 10.5 -2 #xFF0000FF 0 0)
  (vertex 20 10.5 -2 #xFF0000FF 0 0)
  (show "h-line 1px: (10,10) (19,10) inside, (9,10) (20,10) (10,9) (10,11) outside, px=10 (FFFF0000 FFFF0000 FF000000 FF000000 FF000000 FF000000 A)"
        (list (pix 10 10) (pix 19 10) (pix 9 10) (pix 20 10) (pix 10 9) (pix 10 11) (fl-pixels *g*)))

  ;; 2. Wide horizontal line (linesize = 24 -> 4 px): (10, 20) to (20, 20) covers x=10..19, y=18..21 (40 pixels)
  (let ((p0 (fl-pixels *g*)))
    (set-lp 24 6 0 0 0)
    (push8 #xA8) (push16 2)
    (vertex 10 20 -2 #x00FF00FF 0 0)
    (vertex 20 20 -2 #x00FF00FF 0 0)
    (show "h-line 4px: (10,18) (19,21) inside, (10,17) (10,22) outside, px=40 (FF00FF00 FF00FF00 FF000000 FF000000 28)"
          (list (pix 10 18) (pix 19 21) (pix 10 17) (pix 10 22) (- (fl-pixels *g*) p0))))

  ;; 3. Half vertical aspect ratio (bit 22 = 1): horizontal 4 px becomes 2 px (y=29..30, 20 pixels),
  ;;    vertical 2 px (linesize = 12) stays 2 px wide (x=35..36, y=10..19, 20 pixels)
  (let ((p0 (fl-pixels *g*)))
    (set-lp 24 6 0 0 1)
    (push8 #xA8) (push16 2)
    (vertex 10 30 -2 #x0000FFFF 0 0)
    (vertex 20 30 -2 #x0000FFFF 0 0)
    (let ((ph (- (fl-pixels *g*) p0)))
      (set-lp 12 6 0 0 1)
      (push8 #xA8) (push16 2)
      (vertex 36 10 -2 #xFFFF00FF 0 0)
      (vertex 36 20 -2 #xFFFF00FF 0 0)
      (show "half-aspect h=2px v=2px: (10,29) (10,30) (10,28) (35,10) (36,19) (34,10) (37,10) px=(20 20) (FF0000FF FF0000FF FF000000 FFFFFF00 FFFFFF00 FF000000 FF000000 14 14)"
            (list (pix 10 29) (pix 10 30) (pix 10 28) (pix 35 10) (pix 36 19) (pix 34 10) (pix 37 10)
                  ph (- (fl-pixels *g*) p0 ph)))))

  ;; 4. Diagonal 1 px line: (40.5, 40.5) to (50.5, 50.5) covers (40,40)..(49,49) = 10 pixels
  (let ((p0 (fl-pixels *g*)))
    (set-lp 6 6 0 0 0)
    (push8 #xA8) (push16 2)
    (vertex 40.5 40.5 -2 #x00FFFFFF 0 0)
    (vertex 50.5 50.5 -2 #x00FFFFFF 0 0)
    (show "diag 1px: (40,40) (45,45) (49,49) inside, (40,41) (41,40) (50,50) outside, px=10 (FF00FFFF FF00FFFF FF00FFFF FF000000 FF000000 FF000000 A)"
          (list (pix 40 40) (pix 45 45) (pix 49 49) (pix 40 41) (pix 41 40) (pix 50 50) (- (fl-pixels *g*) p0))))

  ;; 5. LINE_STRIP (B0h): 3 vertices forming horizontal then vertical with colour gradient red -> green -> blue
  (let ((p0 (fl-pixels *g*)))
    (set-lp 6 6 0 0 0)
    (push8 #xB0) (push16 3)
    (vertex 10.5 40.5 -2 #xFF0000FF 0 0)
    (vertex 20.5 40.5 -2 #x00FF00FF 0 0)
    (vertex 20.5 50.5 -2 #x0000FFFF 0 0)
    (show "line strip 2 segs: (10,40) (15,40) (20,40) (20,45) (20,49) px=20 (FFFF0000 FF808000 FF00FF00 FF008080 FF001AE6 14)"
          (list (pix 10 40) (pix 15 40) (pix 20 40) (pix 20 45) (pix 20 49) (- (fl-pixels *g*) p0))))

  ;; 6. POINTS (B8h): 1x1 at (60.5, 10.5) and 4x4 at (70, 10) even with linehalf=1 (retail hardware keeps points square)
  (let ((p0 (fl-pixels *g*)))
    (set-lp 6 6 0 0 0)
    (push8 #xB8) (push16 1)
    (vertex 60.5 10.5 -2 #xFF00FFFF 0 0)
    (let ((p1 (- (fl-pixels *g*) p0)))
      (set-lp 6 24 0 0 1)
      (push8 #xB8) (push16 1)
      (vertex 70 10 -2 #x80C040FF 0 0)
      (show "points 1x1 & 4x4(half=1): (60,10) (61,10) (68,8) (71,11) (67,8) (72,11) px=(1 16) (FFFF00FF FF000000 FF80C040 FF80C040 FF000000 FF000000 1 10)"
            (list (pix 60 10) (pix 61 10) (pix 68 8) (pix 71 11) (pix 67 8) (pix 72 11) p1 (- (fl-pixels *g*) p0 p1)))))

  ;; 7. Textured point sprite (pointoff = GX_TO_ONE, SU_TS0 bit 19) and textured wide line (lineoff = GX_TO_ONE, bit 18)
  ;;    4 x 4 I8 texture at 10000h with texel(x, y) = 16*y + x + 16 (#x10..#x43)
  (dotimes (y 4)
    (dotimes (x 4)
      (mem-write 8 (+ #x10000 (* 8 y) x) (+ 16 (* 16 y) x))))
  (bp-load #x80 0)                                   ; clamp, nearest
  (bp-load #x88 (logior 3 (ash 3 10) (ash 1 20)))    ; 4 x 4, I8
  (bp-load #x94 (ash #x10000 -5))
  ;; SU_TS0 (BP 30h): scale 3 (width 4), line_enable bit 18 = 1, point_enable bit 19 = 1
  (bp-load #x30 (logior 3 (ash 1 18) (ash 1 19)))
  (bp-load #x31 3)
  (bp-load #x28 (logior 0 (ash 0 3) (ash 1 6)))
  (bp-load #xC0 (logior 8 (ash 15 4) (ash 15 8) (ash 15 12) (ash 1 19)))
  ;; 4x4 point sprite at (80, 20) -> covers x=78..81, y=18..21; corners map texels (0,0) (3,0) (0,3) (3,3)
  (set-lp 24 24 5 5 0)
  (push8 #xB8) (push16 1)
  (vertex 80 20 -2 #xFFFFFFFF 0 0)
  (show "point sprite I8 corners (0,0) (3,0) (0,3) (3,3) (FF101010 FF131313 FF404040 FF434343)"
        (list (pix 78 18) (pix 81 18) (pix 78 21) (pix 81 21)))
  ;; 4px wide horizontal line (80, 40) to (84, 40) with s=0, t=0..1 -> across width s=0..1 (x-texel 0..3), along length t=0..1 (y-texel 0..3)
  (push8 #xA8) (push16 2)
  (vertex 80 40 -2 #xFFFFFFFF 0 0)
  (vertex 84 40 -2 #xFFFFFFFF 0 1)
  (show "line texoffset I8 (80,38) (83,38) (80,41) (83,41) (FF101010 FF404040 FF131313 FF434343)"
        (list (pix 80 38) (pix 83 38) (pix 80 41) (pix 83 41)))
  (bp-load #x28 0) (bp-load #x30 3) (tev-pass)

  ;; 8. Immunity to backface culling (GX_CULL_ALL = 3 in BP 00h bits 14-15): line & point still draw, no +gap-cull+
  (bp-load #x00 (logior 1 (ash 1 4) (ash 3 14)))
  (set-lp 6 6 0 0 0)
  (push8 #xA8) (push16 2)
  (vertex 10 60.5 -2 #xAA5500FF 0 0)
  (vertex 14 60.5 -2 #xAA5500FF 0 0)
  (push8 #xB8) (push16 1)
  (vertex 20.5 60.5 -2 #x55AA00FF 0 0)
  (show "GX_CULL_ALL line & point drawn, gap-cull=0 (FFAA5500 FF55AA00 0)"
        (list (pix 12 60) (pix 20 60) (gx-gap-count *g* +gap-cull+)))
  (bp-load #x00 (logior 1 (ash 1 4)))

  ;; 9. Scissor, depth test and alpha blend
  (bp-load #x20 (logior (+ 70 342) (ash (+ 12 342) 12)))
  (bp-load #x21 (logior (+ 75 342) (ash (+ 15 342) 12)))
  (set-lp 6 6 0 0 0)
  (push8 #xA8) (push16 2)
  (vertex 10 72.5 -2 #x112233FF 0 0)
  (vertex 20 72.5 -2 #x112233FF 0 0)
  (bp-load #x20 (logior 342 (ash 342 12)))
  (bp-load #x21 (logior (+ 479 342) (ash (+ 639 342) 12)))
  ;; depth test: seed depth at z=-5 with always+write, then test < with z=-2 (closer -> overwrites) and z=-8 (farther -> rejected)
  (bp-load #x40 (logior 1 (ash 7 1) (ash 1 4)))
  (push8 #xA8) (push16 2)
  (vertex 30 72.5 -5 #x404040FF 0 0)
  (vertex 34 72.5 -5 #x404040FF 0 0)
  (bp-load #x40 (logior 1 (ash 1 1) (ash 1 4)))
  (push8 #xB8) (push16 1)
  (vertex 31.5 72.5 -2 #xC0C0C0FF 0 0)
  (push8 #xB8) (push16 1)
  (vertex 31.5 72.5 -8 #xFF0000FF 0 0)
  (bp-load #x40 0)
  ;; alpha blend: src_alpha (4), 1 - src_alpha (5) over (30, 72) which holds #x404040: blend #xC0C0C080 -> (192*129 + 64*127)>>8 = 128 (#x80)
  (bp-load #x41 (logior 1 8 (ash 4 8) (ash 5 5)))
  (push8 #xB8) (push16 1)
  (vertex 30.5 72.5 -2 #xC0C0C080 0 0)
  (bp-load #x41 8)
  (show "scissor/depth/blend: (11,72) (12,72) (15,72) (16,72) (31,72) (30,72) (FF000000 FF112233 FF112233 FF000000 FFC0C0C0 FF808080)"
        (list (pix 11 72) (pix 12 72) (pix 15 72) (pix 16 72) (pix 31 72) (pix 30 72)))

  ;; 10. Zero-size width/pointsize draws nothing; no primitive or opcode gaps
  (let ((p0 (fl-pixels *g*)))
    (set-lp 0 0 0 0 0)
    (push8 #xA8) (push16 2)
    (vertex 10 90.5 -2 #xFFFFFFFF 0 0) (vertex 20 90.5 -2 #xFFFFFFFF 0 0)
    (push8 #xB8) (push16 1)
    (vertex 10.5 90.5 -2 #xFFFFFFFF 0 0)
    (show "zero-size px=0, gaps primitive/opcode/cull=(0 0 0) (0 0 0 0)"
          (list (- (fl-pixels *g*) p0) (gx-gap-count *g* +gap-primitive+)
                (gx-gap-count *g* +gap-opcode+) (gx-gap-count *g* +gap-cull+))))

  (show "EFB 96x80 hash" (region-hash 0 0 96 80))
  nil)

(run-linept)
