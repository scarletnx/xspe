;;;; edges.lisp - GX edge cases: texgen source rows 1-4/12/13/31 and huge/non-finite texel coordinates.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Covers #3620:
;;;;   1. Texture coordinate generator source row 12 (the last valid vertex texcoord 7),
;;;;      rows 13 and 31 (must not read past ts[16] and must count +gap-texgen+),
;;;;      rows 1-4 with the regular kind (must count +gap-texgen+), and row 2 with
;;;;      colour kinds 2 and 3 (must not count a gap).
;;;;   2. Huge and non-finite texel coordinates (1e19, -1e19, +Inf, -Inf, NaN) under
;;;;      both nearest and linear filtering with clamped wrap mode, evaluated and lowered.

(in-package :isa.gx)

(declaim (type flipper *g*) (type u32 *bad*))
(defvar *g* (make-flipper))
(defparameter *bad* 0)

(defun want (what got value)
  (declare (type string what) (type u64 got value))
  (host-write-string (if (= got value) "ok " "FAIL "))
  (host-write-string what)
  (host-write-string " ")
  (host-write-hex got 1)
  (unless (= got value)
    (setq *bad* (wrap 32 (+ *bad* 1)))
    (host-write-string ", want ")
    (host-write-hex value 1))
  (host-newline)
  nil)

(defun f32w (f)
  (declare (type single-float f))
  (f32-bits f))

(defun push8 (b) (declare (type u32 b)) (gx-fifo-push *g* 1 b) nil)
(defun push16 (h) (declare (type u32 h)) (gx-fifo-push *g* 2 h) nil)
(defun push32 (w) (declare (type u32 w)) (gx-fifo-push *g* 4 w) nil)

(defun bp-load (reg v)
  (declare (type u32 reg v))
  (push8 #x61)
  (push32 (logior (ash reg 24) (logand v #xFFFFFF)))
  nil)

(defun cp-load (reg v)
  (declare (type u32 reg v))
  (push8 #x08) (push8 reg) (push32 v)
  nil)

(defun xf-load1 (addr w0)
  (declare (type u32 addr w0))
  (push8 #x10) (push16 0) (push16 addr) (push32 w0)
  nil)

(defun xf-load-id (addr)
  (declare (type u32 addr))
  (push8 #x10) (push16 11) (push16 addr)
  (push32 (f32w 1.0)) (push32 0) (push32 0) (push32 0)
  (push32 0) (push32 (f32w 1.0)) (push32 0) (push32 0)
  (push32 0) (push32 0) (push32 (f32w 1.0)) (push32 0)
  nil)

(defun pix (x y)
  (declare (type u32 x y))
  (gx-peek-color *g* x y 1))

(defun quad-raw (x0 y0 x1 y1 color sw tw)
  "draw a quad with identical raw IEEE-754 f32 words SW TW on every vertex"
  (declare (type single-float x0 y0 x1 y1) (type u32 color sw tw))
  (push8 #x80) (push16 4)
  (push32 (f32w x0)) (push32 (f32w y0)) (push32 (f32w -2.0)) (push32 color) (push32 sw) (push32 tw)
  (push32 (f32w x1)) (push32 (f32w y0)) (push32 (f32w -2.0)) (push32 color) (push32 sw) (push32 tw)
  (push32 (f32w x1)) (push32 (f32w y1)) (push32 (f32w -2.0)) (push32 color) (push32 sw) (push32 tw)
  (push32 (f32w x0)) (push32 (f32w y1)) (push32 (f32w -2.0)) (push32 color) (push32 sw) (push32 tw)
  nil)

(defun setup-base ()
  (gx-reset *g*)
  ;; 8 x 8 I8 texture at #x10000: texel (x, y) = #x10 + #x10 * y + x
  (dotimes (y 8)
    (dotimes (x 8)
      (mem-write 8 (+ #x10000 (* 32 (ash y -2)) (* 8 (logand y 3)) (logand x 7))
                 (+ #x10 (* #x10 y) x))))
  ;; position XYZ f32, colour 0 RGBA8, and texcoord 7 ST f32 (for row 12)
  (cp-load #x50 (logior (ash 1 9) (ash 1 13)))
  (cp-load #x60 (ash 1 14))
  (cp-load #x70 (logior 1 (ash 4 1) (ash 1 13) (ash 5 14) (ash 1 21) (ash 4 22)))
  (cp-load #x90 (ash (logior 1 (ash 4 1)) 23))
  ;; identity position and texture matrices (index 0 and GX_IDENTITY = 60 at #xF0)
  (xf-load-id 0)
  (xf-load-id #xF0)
  (xf-load1 #x1018 (ash 60 6))
  ;; guOrtho(0, 480, 0, 640, 0, 10) and viewport 640 x 480
  (push8 #x10) (push16 6) (push16 #x1020)
  (push32 (f32w (/ 2.0 640.0))) (push32 (f32w -1.0))
  (push32 (f32w (/ -1.0 240.0))) (push32 (f32w 1.0))
  (push32 (f32w -0.1)) (push32 (f32w -1.0)) (push32 1)
  (push8 #x10) (push16 5) (push16 #x101A)
  (push32 (f32w 320.0)) (push32 (f32w -240.0)) (push32 (f32w 16777215.0))
  (push32 (f32w 662.0)) (push32 (f32w 582.0)) (push32 (f32w 16777215.0))
  ;; two unlit colour channels (0 from vertex, 1 from material = white), one texgen
  (xf-load1 #x1009 2)
  (xf-load1 #x100D #xFFFFFFFF)
  (xf-load1 #x100E 1) (xf-load1 #x1010 1)
  (xf-load1 #x100F 0) (xf-load1 #x1011 0)
  (xf-load1 #x103F 1)
  ;; 1 texcoord, 2 channels, 1 TEV stage outputting texture map 0
  (bp-load #x00 (logior 1 (ash 2 4)))
  (bp-load #x20 (logior 342 (ash 342 12)))
  (bp-load #x21 (logior (+ 479 342) (ash (+ 639 342) 12)))
  (bp-load #x59 (logior 171 (ash 171 10)))
  (bp-load #xF6 4) (bp-load #xF7 (logior 2 (ash 3 2)))
  (bp-load #xF3 (logior (ash 7 16) (ash 7 19)))
  (bp-load #x41 8) (bp-load #x43 (ash 1 6))
  (bp-load #x80 0)                                     ; clamp, nearest
  (bp-load #x88 (logior 7 (ash 7 10) (ash 1 20)))      ; 8 x 8, I8
  (bp-load #x94 (ash #x10000 -5))
  (bp-load #x30 7) (bp-load #x31 7)
  (bp-load #x28 (logior 0 (ash 0 3) (ash 1 6)))
  (bp-load #xC0 (logior 8 (ash 15 4) (ash 15 8) (ash 15 12) (ash 1 19)))
  (bp-load #xC1 (logior (ash 5 4) (ash 7 7) (ash 7 10) (ash 7 13) (ash 1 19)))
  nil)

(defun check-sample-case (label mag sw tw expected)
  (declare (type string label) (type u32 mag sw tw expected))
  (bp-load #x80 (ash mag 4))
  (want label (tex-sample *g* 0 0 (bits-f32 sw) (bits-f32 tw)) expected)
  nil)

(defun check-coord-case (label mag sw tw expected)
  (declare (type string label) (type u32 mag sw tw expected))
  (bp-load #x80 (ash mag 4))
  (quad-raw 40.0 40.0 48.0 48.0 #xFFFFFFFF sw tw)
  (want label (pix 44 44) expected)
  nil)

(define-entry main "main" ()
  (setup-base)
  ;; 1. Source row 12 (texcoord 7, last valid slot ts[14..15]): (0.4375, 0.6875) -> texel (3, 5) = #x63
  (xf-load1 #x1040 (ash 12 7))
  (quad-raw 10.0 10.0 18.0 18.0 #xFFFFFFFF (f32w 0.4375) (f32w 0.6875))
  (want "row 12 pixel" (pix 14 14) #xFF636363)
  (want "row 12 texgen gaps" (gx-gap-count *g* +gap-texgen+) 0)

  ;; 2. Source row 13 (#x680) and row 31 (#xF80): must not read past ts, must count +gap-texgen+
  (let ((g0 (gx-gap-count *g* +gap-texgen+)))
    (declare (type u64 g0))
    (xf-load1 #x1040 #x680)
    (quad-raw 10.0 10.0 18.0 18.0 #xFFFFFFFF (f32w 0.4375) (f32w 0.6875))
    (want "row 13 pixel" (pix 14 14) #xFF101010)
    (want "row 13 texgen gaps" (- (gx-gap-count *g* +gap-texgen+) g0) 4))
  (let ((g0 (gx-gap-count *g* +gap-texgen+)))
    (declare (type u64 g0))
    (xf-load1 #x1040 #xF80)
    (quad-raw 10.0 10.0 18.0 18.0 #xFFFFFFFF (f32w 0.4375) (f32w 0.6875))
    (want "row 31 pixel" (pix 14 14) #xFF101010)
    (want "row 31 texgen gaps" (- (gx-gap-count *g* +gap-texgen+) g0) 4))

  ;; 3. Rows 1..4 with regular kind (kind 0): counted by +gap-texgen+
  (dotimes (i 4)
    (let ((row (+ i 1))
          (g0 (gx-gap-count *g* +gap-texgen+)))
      (declare (type u32 row) (type u64 g0))
      (xf-load1 #x1040 (ash row 7))
      (quad-raw 10.0 10.0 18.0 18.0 #xFFFFFFFF (f32w 0.4375) (f32w 0.6875))
      (want (case row (1 "row 1 regular texgen gaps") (2 "row 2 regular texgen gaps")
                      (3 "row 3 regular texgen gaps") (t "row 4 regular texgen gaps"))
            (- (gx-gap-count *g* +gap-texgen+) g0) 4)))

  ;; 4. Colour kinds (2 and 3) with row 2: do not read source, no gap
  (let ((g0 (gx-gap-count *g* +gap-texgen+)))
    (declare (type u64 g0))
    (xf-load1 #x1040 (logior (ash 2 4) (ash 2 7)))
    (quad-raw 10.0 10.0 18.0 18.0 #x60A000FF 0 0)
    (want "kind 2 row 2 pixel" (pix 14 14) #xFF636363)
    (want "kind 2 row 2 texgen gaps" (- (gx-gap-count *g* +gap-texgen+) g0) 0))
  (let ((g0 (gx-gap-count *g* +gap-texgen+)))
    (declare (type u64 g0))
    (xf-load1 #x1040 (logior (ash 3 4) (ash 2 7)))
    (quad-raw 10.0 10.0 18.0 18.0 #x60A000FF 0 0)
    (want "kind 3 row 2 pixel" (pix 14 14) #xFF878787)
    (want "kind 3 row 2 texgen gaps" (- (gx-gap-count *g* +gap-texgen+) g0) 0))

  ;; 5. Huge and non-finite texel coordinates (direct tex-sample + FIFO rasterizer, clamped wrap)
  ;; IEEE-754 single-float bit patterns: 1e19 = #x5F0AC723, -1e19 = #xDF0AC723,
  ;; +Inf = #x7F800000, -Inf = #xFF800000, qNaN = #x7FC00000
  (check-sample-case "nearest 1e19" 0 #x5F0AC723 #x5F0AC723 #x87878787)
  (check-sample-case "nearest -1e19" 0 #xDF0AC723 #xDF0AC723 #x10101010)
  (check-sample-case "nearest +inf" 0 #x7F800000 #x7F800000 #x87878787)
  (check-sample-case "nearest -inf" 0 #xFF800000 #xFF800000 #x10101010)
  (check-sample-case "nearest nan" 0 #x7FC00000 #x7FC00000 #x10101010)
  (check-sample-case "linear 1e19" 1 #x5F0AC723 #x5F0AC723 #x87878787)
  (check-sample-case "linear -1e19" 1 #xDF0AC723 #xDF0AC723 #x10101010)
  (check-sample-case "linear +inf" 1 #x7F800000 #x7F800000 #x87878787)
  (check-sample-case "linear -inf" 1 #xFF800000 #xFF800000 #x10101010)
  (check-sample-case "linear nan" 1 #x7FC00000 #x7FC00000 #x10101010)

  ;; End-to-end FIFO draw with 1e19 / -1e19 / NaN through vertex transform and rasterizer
  (cp-load #x60 1)
  (xf-load1 #x1040 (ash 5 7))
  (check-coord-case "fifo nearest 1e19" 0 #x5F0AC723 #x5F0AC723 #xFF878787)
  (check-coord-case "fifo linear -1e19" 1 #xDF0AC723 #xDF0AC723 #xFF101010)
  (check-coord-case "fifo linear nan" 1 #x7FC00000 #x7FC00000 #xFF101010)

  ;; 6. NaN-safe round8, round24, and W-NaN clipping in gx-triangle / gx-line / gx-point
  (want "round8 nan" (round8 (bits-f32 #x7FC00000)) 0)
  (want "round8 -inf" (round8 (bits-f32 #xFF800000)) 0)
  (want "round8 +inf" (round8 (bits-f32 #x7F800000)) 255)
  (want "round8 1e19" (round8 (bits-f32 #x5F0AC723)) 255)
  (want "round24 nan" (round24 (bits-f32 #x7FC00000)) 0)
  (want "round24 -inf" (round24 (bits-f32 #xFF800000)) 0)
  (want "round24 +inf" (round24 (bits-f32 #x7F800000)) #xFFFFFF)
  (want "round24 1e19" (round24 (bits-f32 #x5F0AC723)) #xFFFFFF)
  (want "round24 2^23 + 1" (round24 8388609.0) #x800001)
  (let ((c0 (gx-gap-count *g* +gap-clip+))
        (t0 (fl-triangles *g*)))
    (declare (type u64 c0 t0))
    (set-slot *g* 0 10.0 10.0 100.0 (bits-f32 #x7FC00000) #xFFFFFFFF #xFFFFFFFF)
    (set-slot *g* 1 30.0 10.0 100.0 1.0 #xFFFFFFFF #xFFFFFFFF)
    (set-slot *g* 2 30.0 30.0 100.0 1.0 #xFFFFFFFF #xFFFFFFFF)
    (gx-triangle *g* 0 1 2)
    (gx-line *g* 0 1)
    (gx-point *g* 0)
    (want "w-nan clip gaps" (- (gx-gap-count *g* +gap-clip+) c0) 3)
    (want "w-nan triangles drawn" (- (fl-triangles *g*) t0) 0))

  ;; A linear 32-wide I8 row starts in the next 8x4 tile. The IA8 lookup
  ;; (129,127), biased by 128, moves (0,1) by (+8,-1) to fetch byte 32.
  (setup-base)
  (bp-load #x88 #x100C1F)
  (bp-load #x30 31) (bp-load #x31 3)
  (bp-load #x89 #x300C03) (bp-load #x95 (ash #x11000 -5))
  (bp-load #x32 3) (bp-load #x33 3)
  (mem-write 8 #x10008 #x08) (mem-write 8 #x10020 #x20)
  (mem-write 8 #x11000 129) (mem-write 8 #x11001 127)
  (bp-load #x00 #x10002) (bp-load #x27 9)
  (bp-load #x06 #x400200) (bp-load #x07 #x420000) (bp-load #x08 #x400000)
  (setf (aref (fl-vt *g*) 0) 0.0 (aref (fl-vt *g*) 1) 0.25 (aref (fl-vt *g*) 2) 1.0
        (aref (fl-vt *g*) 3) 0.0 (aref (fl-vt *g*) 4) 0.0 (aref (fl-vt *g*) 5) 1.0)
  (bp-load #x10 #x270)
  (gx-derive *g* (fl-gfx *g*))
  (want "IA8 indirect I8" (pixel-texel *g* 0 1.0 0.0 0.0 1.0 1.0 1.0 0 0 0) #x20202020)
  ;; Stage 1 uses the high pair of shifts. Halve S to reach the same IA8 texel.
  (bp-load #x00 #x20002) (bp-load #x27 (ash 9 6)) (bp-load #x25 #x100)
  (setf (aref (fl-vt *g*) 3) 0.375)
  (bp-load #x10 #x271)
  (gx-derive *g* (fl-gfx *g*))
  (want "indirect stage 1 scale" (gfx-ref (fl-gfx *g*) tev-stage 0 ind-s) #x3F000000)
  (want "shifted IA8 indirect I8" (pixel-texel *g* 0 1.0 0.0 0.0 1.0 1.0 1.0 0 0 0) #x20202020)
  (bp-load #x10 0)
  (gx-derive *g* (fl-gfx *g*))
  (want "indirect map cleared" (gfx-ref (fl-gfx *g*) tev-stage 0 indirect) 0)
  (want "direct I8 restored" (pixel-texel *g* 0 1.0 0.0 0.0 1.0 1.0 1.0 0 0 0) #x08080808)
  ;; The FIFO rasterizer must prepare the matrix without a presenter.
  (cp-load #x60 1) (xf-load1 #x1040 (ash 5 7))
  (bp-load #x00 #x10001) (bp-load #x27 1) (bp-load #x25 #x10) (bp-load #x10 #x270)
  (check-coord-case "fifo indirect I8" 0 0 (f32w 0.25) #xFF202020)

  ;; Negative 11-bit coefficients (sext 11), IND_SCALE_1 (stage 2 & 3), matrices 2 & 3, and G channel (me/mf + bias bit 2).
  (setup-base)
  (bp-load #x88 #x100C1F) (bp-load #x30 31) (bp-load #x31 3)
  (bp-load #x89 #x300C03) (bp-load #x95 (ash #x11000 -5))
  (bp-load #x32 3) (bp-load #x33 3)
  (mem-write 8 #x10000 #x04) (mem-write 8 #x10008 #x08) (mem-write 8 #x10020 #x20)
  ;; Matrix 2 (regs #x09..#x0B) on stage 2 (IND_ORDER bits 12..17, IND_SCALE_1 #x26 low byte s0=1):
  ;; negative ma=-512 (0x600), positive mb=0, scale=21 (sA=1,sB=1,sC=1 -> factor=2^-6, ds=2^-11):
  ;; IA8 (129,128) biased A=+1 => du = -512*2^-11 = -0.25 (from s=0.25 back to s=0 -> byte 0 = #x04)
  (mem-write 8 #x11000 129) (mem-write 8 #x11001 128)
  (bp-load #x00 #x30002) ; 3 indirect stages
  (bp-load #x27 (ash 9 12)) ; stage 2: map=1, coord=1
  (bp-load #x26 #x01) ; stage 2 s0=1 (halve S)
  (bp-load #x09 (logior #x600 (ash 1 22))) (bp-load #x0A (ash 1 22)) (bp-load #x0B (ash 1 22))
  (setf (aref (fl-vt *g*) 0) 0.25 (aref (fl-vt *g*) 1) 0.0 (aref (fl-vt *g*) 2) 1.0
        (aref (fl-vt *g*) 3) 0.0  (aref (fl-vt *g*) 4) 0.0 (aref (fl-vt *g*) 5) 1.0)
  (bp-load #x10 (logior 2 (ash 3 4) (ash 2 9))) ; stage=2, bias=3, matrix=2
  (gx-derive *g* (fl-gfx *g*))
  (want "indirect stage 2 IND_SCALE_1" (gfx-ref (fl-gfx *g*) tev-stage 0 ind-s) #x3F000000)
  (want "matrix 2 neg ma I8" (pixel-texel *g* 0 1.0 0.0 0.0 1.0 1.0 1.0 0 0 0) #x04040404)

  ;; Matrix 3 (regs #x0C..#x0E) on stage 3 (IND_ORDER bits 18..23, IND_SCALE_1 #x26 high byte t1=1) using G channel (me/mf + bias bit 2).
  ;; IA8 texel (128, 129) has R=G=B=129, A=128 -> biased G = +1.
  ;; me=+512, mf=-512 (0x600), scale=21 (sA=1,sB=1,sC=1 -> ds=2^-11, dt=2^-8):
  ;; from (s=0, t=0.5), du = +512*2^-11 = +0.25 -> s=0.25 (x=8), dv = -512*2^-8 = -2? Use scale=19 (sA=3,sB=0,sC=1 -> factor=2^-8, ds=2^-13, dt=2^-10):
  ;; wait: me=+1023? Simpler: scale=20 (sA=0,sB=1,sC=1 -> factor=2^-7, ds=2^-12, dt=2^-9):
  ;; mf=-256 (0x700) => dv = -256*2^-9 = -0.5 -> t goes 0.5 -> 0.0; me=+1024? me=+512 with G=+2 (130): du = 2*512*2^-12 = +0.25 (x=8)!
  (mem-write 8 #x11000 128) (mem-write 8 #x11001 130) ; A=128, I=R=G=B=130 -> biased G = +2
  (bp-load #x00 #x40002) ; 4 indirect stages
  (bp-load #x27 (ash 9 18)) ; stage 3: map=1, coord=1
  (bp-load #x26 #x1000) ; stage 3 t1=1 (halve T)
  (bp-load #x0C (ash 0 22)) (bp-load #x0D (ash 1 22)) (bp-load #x0E (logior 512 (ash #x780 11) (ash 1 22))) ; me=+512, mf=-128 (0x780 -> dv=2*-128*2^-9=-0.5)
  (setf (aref (fl-vt *g*) 0) 0.0 (aref (fl-vt *g*) 1) 0.5 (aref (fl-vt *g*) 2) 1.0)
  (bp-load #x10 (logior 3 (ash 4 4) (ash 3 9))) ; stage=3, bias=4 (G only), matrix=3
  (gx-derive *g* (fl-gfx *g*))
  (want "indirect stage 3 IND_SCALE_1 t" (gfx-ref (fl-gfx *g*) tev-stage 0 ind-t) #x3F000000)
  (want "matrix 3 G channel I8" (pixel-texel *g* 0 1.0 0.0 0.0 1.0 1.0 1.0 0 0 0) #x20202020)

  ;; +gap-indirect+ accounting: unsupported modes count once in derive-indirect; stale matrix with GEN_MODE.indirect=0 does not.
  (let ((g0 (gx-gap-count *g* +gap-indirect+)))
    (declare (type u64 g0))
    ;; Stale matrix=5 with GEN_MODE.indirect=0 and wrap/add-prev=0 -> 0 gaps, indirect cleared
    (bp-load #x00 #x00002)
    (bp-load #x10 (ash 5 9))
    (gx-derive *g* (fl-gfx *g*))
    (want "stale matrix with ind=0 gaps" (- (gx-gap-count *g* +gap-indirect+) g0) 0)
    (want "stale matrix clears indirect" (gfx-ref (fl-gfx *g*) tev-stage 0 indirect) 0)
    ;; Dynamic matrix (m=5) with GEN_MODE.indirect=1 -> +1 gap
    (bp-load #x00 #x10002)
    (gx-derive *g* (fl-gfx *g*))
    (want "dynamic matrix gap" (- (gx-gap-count *g* +gap-indirect+) g0) 1)
    ;; wrap-s != 0 with matrix == 0 (GX_ITM_OFF) -> +1 gap
    (bp-load #x10 (ash 1 13))
    (gx-derive *g* (fl-gfx *g*))
    (want "wrap-s with m=0 gap" (- (gx-gap-count *g* +gap-indirect+) g0) 2)
    ;; add-prev != 0 with matrix == 0 -> +1 gap
    (bp-load #x10 (ash 1 20))
    (gx-derive *g* (fl-gfx *g*))
    (want "add-prev with m=0 gap" (- (gx-gap-count *g* +gap-indirect+) g0) 3)
    ;; Non-8-bit fmt != 0 with m=1 -> +1 gap
    (bp-load #x10 (logior (ash 1 2) (ash 1 9)))
    (gx-derive *g* (fl-gfx *g*))
    (want "non-8-bit fmt gap" (- (gx-gap-count *g* +gap-indirect+) g0) 4))

  (if (= *bad* 0)
      (host-write-string "all as wanted")
      (progn (host-write-udec *bad*) (host-write-string " wrong")))
  (host-newline)
  nil)
