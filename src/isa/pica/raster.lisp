;;;; raster.lisp - the reference PICA200: a batch's triangles clipped, rasterized and coloured into memory.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; What the PICA's rasterizer and fragment units do with the vertex batch
;;;; of draw.lisp, into the colour and depth buffers in memory (pica-read32,
;;;; pica-write32), as [SCARLETNX] raster.c, its port of Azahar's software
;;;; rasterizer (sw_rasterizer.cpp, sw_clipper.cpp) [AZAHAR], does. The rules
;;;; are instructions: a triangle's and a row's (PICA-TRI, prim.lisp), a
;;;; pixel's (PICA-PIX, frag-rules.lisp, pixel.lisp). Here is the order they
;;;; run in, on one state (PF, rstate.lisp), and what goes to memory and
;;;; comes from it in between: clipping (Sutherland-Hodgman, seven edges), the
;;;; screen, culling, the box, its rows and pixels.
;;;;
;;;; The frame buffer is in 8x8 tiles, its rows from the bottom (FB_SIZE).
;;;; Not described here, counted by PICA-RASTER-REFUSE and drawn without:
;;;; fragment lighting (its primary and secondary colours are 0), the
;;;; procedural texture (unit 3, black), cube and shadow textures and the
;;;; shadow pass, the custom clip plane.

(in-package :isa.pica)

(defconstant +pr-max-vertices+ 12)

(declaim (type (simple-array u32 (8)) *pr-refused*)
         (type u32 *pr-pixels* *pr-triangles*))
(defvar *pr-refused* (make-array 8 :element-type 'u32 :initial-element 0)
  "counts of what the reference does not describe: 0 lighting, 1 proctex, 2 cube or shadow, 3 the shadow pass,
   4 the clip plane")
(defvar *pr-pixels* 0)
(defvar *pr-triangles* 0)

(defun pica-raster-refuse (why)
  (declare (type u32 why))
  (setf (aref *pr-refused* why) (wrap 32 (+ (aref *pr-refused* why) 1)))
  nil)

;;; ---- the coverage, as a host asks it -------------------------------------------------------------

(defun pr-area (ax ay bx by cx cy)
  (declare (type s32 ax ay bx by cx cy))
  (- (* (- bx ax) (- cy ay)) (* (- by ay) (- cx ax))))

(defun pr-right-or-flat-bottom (vx vy ax ay bx by)
  "is the vertex V right of the edge A B, or below it when it is flat"
  (declare (type s32 vx vy ax ay bx by))
  (if (= ay by)
      (< vy ay)
      (< vx (+ ax (truncate (* (- bx ax) (- vy ay)) (- by ay))))))

(defun pica-covers (x0 y0 x1 y1 x2 y2 px py)
  "1 when the triangle of 12.4 vertices covers the pixel whose centre is (PX, PY) (12.4), as PR-PROCESS
   tests it with no culling: the vertices in the order of a positive area, each edge's weight with a bias
   of -1 when the third vertex is right of it or below it flat (PR-RIGHT-OR-FLAT-BOTTOM)"
  (declare (type s32 x0 y0 x1 y1 x2 y2 px py))
  (when (<= (pr-area x0 y0 x1 y1 x2 y2) 0)
    (return-from pica-covers (if (> (pr-area x0 y0 x2 y2 x1 y1) 0) (pica-covers x0 y0 x2 y2 x1 y1 px py) 0)))
  (let ((w0 (+ (if (pr-right-or-flat-bottom x0 y0 x1 y1 x2 y2) -1 0) (pr-area x1 y1 x2 y2 px py)))
        (w1 (+ (if (pr-right-or-flat-bottom x1 y1 x2 y2 x0 y0) -1 0) (pr-area x2 y2 x0 y0 px py)))
        (w2 (+ (if (pr-right-or-flat-bottom x2 y2 x0 y0 x1 y1) -1 0) (pr-area x0 y0 x1 y1 px py))))
    (declare (type s32 w0 w1 w2))
    (if (and (>= w0 0) (>= w1 0) (>= w2 0)) 1 0)))

;;; ---- memory ----------------------------------------------------------------------------------------

(defun pr-write-bytes (pa n v)
  "the N (1-4) low bytes of V at physical PA, little-endian"
  (declare (type u32 pa v) (type (unsigned-byte 3) n))
  (dotimes (i n)
    (let* ((a (wrap 32 (+ pa i))) (w (logand a (lognot 3))) (sh (* 8 (logand a 3))))
      (declare (type u32 a w sh))
      (pica-write32 w (logior (logand (pica-read32 w) (lognot (ash #xFF sh))) (ash (ldb (byte 8 (* 8 i)) v) sh)))))
  nil)

;;; ---- the colour buffer, as a host reads and writes it ------------------------------------------------

(defun pr-color-place (g p x y)
  "the colour buffer's format and the place of its pixel (X, Y) into P"
  (declare (type pica-gpu g) (type pf p) (type u32 x y))
  (pf-run p colour-format (pg-reg g +r-fb-color-format+))
  (setf (pf-x p) (wrap 32 (ash x 4)) (pf-y p) (wrap 32 (ash y 4)))
  (when (/= (pf-bpp p) 0)
    (pf-run p buffer-at (pg-reg g +r-fb-color-addr+))
    (pf-run p buffer-place (pg-reg g +r-fb-size+)))
  nil)

(defun pr-get-color (g x y)
  (declare (type pica-gpu g) (type u32 x y))
  (let ((p *pica-pf*))
    (declare (type pf p))
    (pr-color-place g p x y)
    (if (= (pf-bpp p) 0) 0
        (pf-decode p (pf-format p) (pica-read-bytes (pf-place p) (pf-bpp p))))))

(defun pr-put-color (g x y c)
  (declare (type pica-gpu g) (type u32 x y c))
  (let ((p *pica-pf*))
    (declare (type pf p))
    (pr-color-place g p x y)
    (unless (= (pf-bpp p) 0)
      (pr-write-bytes (pf-place p) (pf-bpp p) (pica-pixel-encode (pf-format p) c))))
  nil)

(defun pr-depth-read (g p)
  "the depth buffer's format into P, and its bytes at P's pixel (the stencil the fourth), 0 where it has no format"
  (declare (type pica-gpu g) (type pf p))
  (pf-run p z-format (pg-reg g +r-fb-depth-format+))
  (setf (pf-zword p) 0)
  (when (/= (pf-bpp p) 0)
    (pf-run p buffer-at (pg-reg g +r-fb-depth-addr+))
    (pf-run p buffer-place (pg-reg g +r-fb-size+))
    (setf (pf-zword p) (pica-read-bytes (pf-place p) (pf-bpp p))))
  nil)

(defun pr-depth-word (g x y)
  "the depth buffer's bytes at (X, Y), little-endian"
  (declare (type pica-gpu g) (type u32 x y))
  (let ((p *pica-pf*))
    (declare (type pf p))
    (setf (pf-x p) (wrap 32 (ash x 4)) (pf-y p) (wrap 32 (ash y 4)))
    (pr-depth-read g p)
    (pf-zword p)))

;;; ---- one rule by itself, as a test asks it ---------------------------------------------------------

(defun pica-tev-dot3 (a0 a1 a2 b0 b1 b2)
  "the dot product of TEV operations 6 and 7 on two colours' channels (TEV-COMBINE)"
  (declare (type u32 a0 a1 a2 b0 b1 b2))
  (let ((p *pica-pf*))
    (declare (type pf p))
    (setf (aref (pf-arg p) 0) (logior a0 (ash a1 8) (ash a2 16)) (aref (pf-arg p) 1) (logior b0 (ash b1 8) (ash b2 16)))
    (pf-run p tev-combine 6)
    (logand (pf-rgb p) 255)))

;;; ---- a pixel ---------------------------------------------------------------------------------------

(defmacro pr-reg (at) "the register AT of the PICA whose triangle is drawn" `(pg-reg g ,at))
(defmacro pr-float24 (at) "the bits of the float of the float24 register AT" `(pica-f24->f32 (ldb (byte 24 0) (pg-reg g ,at))))

(defun pr-texture (g p u)
  "unit U's texel at the pixel's coordinates, nearest, into its source (TextureColor, 2D and projected)"
  (declare (type pica-gpu g) (type pf p) (type u32 u))
  (let ((at (case u (0 +r-tex0+) (1 +r-tex1+) (otherwise +r-tex2+)))
        (fmt (ldb (byte 4 0) (pr-reg (case u (0 +r-tex0-format+) (1 +r-tex1-format+) (otherwise +r-tex2-format+))))))
    (declare (type u32 at fmt))
    (pf-run p tex-border (pr-reg at))
    (pf-run p tex-addr (pr-reg (+ at 4)))
    (pf-run p tex-size (pr-reg (+ at 1)))
    (pf-run p tex-wrap (pr-reg (+ at 2)))
    (when (= (pf-fetch p) 1)
      (pf-texel p fmt)
      (pf-run p tex-got))
    (case u (0 (pf-run p tex-store0)) (1 (pf-run p tex-store1)) (otherwise (pf-run p tex-store2))))
  nil)

(defmacro pr-each-unit (name u)
  `(case ,u (0 (pf-run p ,(intern (format nil "~A0" name) :isa.pica) main))
            (1 (pf-run p ,(intern (format nil "~A1" name) :isa.pica) main))
            (otherwise (pf-run p ,(intern (format nil "~A2" name) :isa.pica) main))))

(defun pr-textures (g p)
  (declare (type pica-gpu g) (type pf p))
  (let ((main (pr-reg +r-tex-main+)))
    (declare (type u32 main))
    (dotimes (u 3)
      (pr-each-unit unit u)
      (when (= (pf-on p) 1)
        (case (pf-coord p) (0 (pf-run p texcoord0)) (1 (pf-run p texcoord1)) (otherwise (pf-run p texcoord2)))
        (setf (pf-refuse p) 0)
        (when (= u 0) (pf-run p tex-kind (pr-reg (+ +r-tex0+ 2))))
        (cond ((= (pf-on p) 0) nil)
              ((= (pf-refuse p) 1) (pica-raster-refuse 2))
              (t (pr-texture g p u)))))
    (when (logbitp 3 main) (pica-raster-refuse 1)))
  nil)

(defun pr-combine (g p)
  "the six TEV stages on the sources; stages 0 to 3 may write the combiner buffer, which the next one reads"
  (declare (type pica-gpu g) (type pf p))
  (pf-run p tev-begin (pr-reg +r-tev-buffer-color+))
  (dotimes (s 6)
    (let ((at (case s (0 #x0c0) (1 #x0c8) (2 #x0d0) (3 #x0d8) (4 #x0f0) (otherwise #x0f8))))
      (declare (type u32 at))
      (pf-run p tev-constant (pr-reg (+ at 3)))
      (if (= s 0) (pf-run p tev-first (pr-reg at)) (pf-run p tev-source (pr-reg at)))
      (pf-run p tev-mods (pr-reg (+ at 1)))
      (pf-run p tev-combine (pr-reg (+ at 2)))
      (pf-run p tev-scale (pr-reg (+ at 4)))
      (let ((config (pr-reg +r-fog-mode+)))
        (declare (type u32 config))
        (case s (0 (pf-run p tev-latch0 config)) (1 (pf-run p tev-latch1 config)) (2 (pf-run p tev-latch2 config))
              (3 (pf-run p tev-latch3 config)) (4 (pf-run p tev-latch4 config))
              (otherwise nil)))))     ; no stage reads what the last one would leave
  (pf-run p tev-end)
  nil)

(defun pr-stencil-store (p)
  "the stencil that the action leaves, stored where depth and stencil may be written"
  (declare (type pf p))
  (pf-run p stencil-op)
  (when (= (pf-writes p) 1)
    (pr-write-bytes (wrap 32 (+ (pf-place p) 3)) 1 (pf-sbyte p)))
  nil)

(defun pr-depth-stencil (g p)
  "the stencil and depth tests at the pixel, and their writes [SCARLETNX] (raster.c depth_stencil)"
  (declare (type pica-gpu g) (type pf p))
  (pr-depth-read g p)
  (pf-run p z-writes (pr-reg +r-fb-depth-write+))
  (pf-run p z-value)
  (pf-run p stencil-ops (pr-reg +r-om-stencil-op+))
  (pf-run p stencil-test (pr-reg +r-om-stencil+))
  (pf-run p depth-test (pr-reg +r-om-depth-color+))
  (when (= (pf-zwrite p) 1)
    (pr-write-bytes (pf-place p) (if (= (pf-zf p) 0) 2 3) (pf-z p)))
  (when (= (pf-stencil p) 1) (pr-stencil-store p))
  nil)

(defun pr-output (g p)
  "blending or the logic op, the write mask, and the pixel stored"
  (declare (type pica-gpu g) (type pf p))
  (pf-run p colour-format (pr-reg +r-fb-color-format+))
  (when (/= (pf-bpp p) 0)
    (pf-run p buffer-at (pr-reg +r-fb-color-addr+))
    (pf-run p buffer-place (pr-reg +r-fb-size+))
    (pf-decode p (pf-format p) (pica-read-bytes (pf-place p) (pf-bpp p))))
  (pf-run p dst-read)
  (if (logbitp 8 (pr-reg +r-om-mode+))
      (progn (pf-run p blend-constant (pr-reg +r-om-blend-const+))
             (pf-run p blend (pr-reg +r-om-blend+)))
      (pf-run p logic (pr-reg +r-om-logic+)))
  (pf-run p write-mask (pr-reg +r-om-depth-color+))
  (when (/= (ldb (byte 4 0) (pr-reg +r-fb-color-write+)) 0)
    (unless (= (pf-bpp p) 0)
      (pf-run p to-pack)
      (case (pf-format p) (0 (pf-run p pack-rgba8)) (1 (pf-run p pack-rgb8)) (2 (pf-run p pack-rgb565)) (3 (pf-run p pack-rgb5a1))
            (4 (pf-run p pack-rgba4)) (otherwise (pf-run p pack-none)))
      (pr-write-bytes (pf-place p) (pf-bpp p) (pf-raw p)))
    (setq *pr-pixels* (wrap 32 (+ *pr-pixels* 1))))
  nil)

(defun pr-pixel (g p)
  "the pixel at (X, Y) of the triangle that was set up, where it is covered"
  (declare (type pica-gpu g) (type pf p))
  (pf-run p cover)
  (when (= (pf-keep p) 0) (return-from pr-pixel nil))
  (pf-run p weights)
  (pf-run p over-w)
  (pf-run p depth-z)
  (pf-run p depth-range (pr-float24 +r-depth-range+))
  (pf-run p depth-near (pr-float24 +r-depth-near+))
  (pf-run p depth-w (pr-reg +r-depthmap-enable+))
  (pf-run p depth-clamp)
  (pf-run p primary)
  (pr-textures g p)
  (when (= (ldb (byte 1 0) (pr-reg +r-lighting-disable+)) 0) (pica-raster-refuse 0))
  (pr-combine g p)
  (when (= (ldb (byte 2 0) (pr-reg +r-om-mode+)) 3)
    (pica-raster-refuse 3)
    (return-from pr-pixel nil))
  (pf-run p alpha-test (pr-reg +r-om-alpha-test+))
  (when (= (pf-keep p) 0) (return-from pr-pixel nil))
  (when (= (ldb (byte 3 0) (pr-reg +r-fog-mode+)) 5)
    (pf-run p fog-index (pr-reg +r-fog-mode+))
    (pf-run p fog-blend (pr-reg +r-fog-color+)))
  (pr-depth-stencil g p)
  (when (= (pf-keep p) 0) (return-from pr-pixel nil))
  (pr-output g p))

;;; ---- a triangle --------------------------------------------------------------------------------------

(defmacro pr-word (&rest fields) "the fields (VALUE POSITION) of an instruction's word" `(logior ,@(loop for (v at) in fields collect `(wrap 32 (ash ,v ,at)))))

(defun pr-clip (p e from n)
  "the N vertices of polygon FROM clipped against edge E into the other one -> their count"
  (declare (type pf p) (type u32 e from n))
  (let ((count 0) (ref (- n 1)))
    (declare (type u32 count ref))
    (dotimes (i n)
      (tri-run p distance (pr-word (e 0) (from 3) (i 5)))
      (tri-run p distance (pr-word (e 0) (from 3) (1 4) (ref 5)))
      (let ((vin (aref (pf-in p) 0)) (rin (aref (pf-in p) 1)))
        (declare (type u32 vin rin))
        (when (and (/= vin rin) (< count +pr-max-vertices+))
          (tri-run p lerp (pr-word (from 0) (i 1) (ref 5) (count 9)))
          (setq count (+ count 1)))
        (when (and (= vin 1) (< count +pr-max-vertices+))
          (tri-run p keep-vertex (pr-word (from 0) (i 1) (count 5)))
          (setq count (+ count 1))))
      (setq ref i))
    count))

(defun pr-process (g p i0 i1 i2)
  "the triangle I0 I1 I2 of the clipped polygon: culled, then its rows and pixels (ProcessTriangle)"
  (declare (type pica-gpu g) (type pf p) (type u32 i0 i1 i2))
  (tri-run p corner-of (pr-word (i0 2)))
  (tri-run p corner-of (pr-word (1 0) (i1 2)))
  (tri-run p corner-of (pr-word (2 0) (i2 2)))
  (tri-run p cull (logand (pr-reg +r-cull+) 3))
  (when (= (pf-turn p) 1)
    (tri-run p corner-of (pr-word (1 0) (i2 2)))
    (tri-run p corner-of (pr-word (2 0) (i1 2)))
    (tri-run p cull (logior (logand (pr-reg +r-cull+) 3) 4)))
  (when (= (pf-turn p) 2) (return-from pr-process nil))
  (setq *pr-triangles* (wrap 32 (+ *pr-triangles* 1)))
  (tri-run p scissor-mode (pr-reg +r-scissor-mode+))
  (tri-run p scissor-from (pr-reg +r-scissor-1+))
  (tri-run p scissor-to (pr-reg +r-scissor-2+))
  (tri-run p box)
  (tri-run p biases)
  (do ((y (wrap 32 (+ (pf-miny p) 8)) (wrap 32 (+ y 16)))) ((>= y (pf-maxy p)))
    (declare (type u32 y))
    (setf (pf-y p) y)
    (tri-run p row)
    (do ((x (wrap 32 (+ (pf-minx p) 8)) (wrap 32 (+ x 16)))) ((>= x (pf-maxx p)))
      (declare (type u32 x))
      (setf (pf-x p) x)
      (pr-pixel g p)))
  nil)

(defun pica-raster-triangle (g words at)
  "the triangle of the three vertices at word AT of WORDS (the batch's layout, +pica-vertex-words+ each):
   clipped, then rasterized into G's buffers (snx_ctr_raster_triangle)"
  (declare (type pica-gpu g) (type (simple-array (unsigned-byte 32) (73728)) words) (type u32 at))
  (let ((p *pica-pf*) (n 3) (from 0))
    (declare (type pf p) (type u32 n from))
    (dotimes (i 3)
      (dotimes (k 24) (setf (aref (pf-vb p) (+ (* i 27) k)) (aref words (+ at (* i 24) k)))))
    (dotimes (i 128) (setf (aref (pf-lut p) i) (aref (pg-lut-fog g) i)))
    (tri-run p quat1)
    (tri-run p quat2)
    ;; from VB to VA and back: seven edges, and it ends in VA
    (setq from 1)
    (dotimes (e 7)
      (setq n (pr-clip p e from n) from (logxor from 1))
      (when (< n 3) (return-from pica-raster-triangle nil)))
    (when (logbitp 0 (pg-reg g #x047)) (pica-raster-refuse 4))
    (tri-run p half-width (pr-float24 +r-viewport-x+))
    (tri-run p half-height (pr-float24 +r-viewport-y+))
    (tri-run p corner (pr-reg +r-viewport-corner+))
    (dotimes (i n) (tri-run p project (pr-word (i 2))))
    (dotimes (i (- n 2))
      (pr-process g p 0 (+ i 1) (+ i 2))))
  nil)

(defun pica-raster-batch (g b)
  "every triangle of the batch B drawn by the reference into G's buffers"
  (declare (type pica-gpu g) (type pica-batch b))
  (let ((i 0))
    (declare (type u32 i))
    (loop
      (when (> (+ i 3) (pb-count b)) (return))
      (pica-raster-triangle g (pb-words b) (* i +pica-vertex-words+))
      (setq i (+ i 3))))
  nil)
