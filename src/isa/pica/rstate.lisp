;;;; rstate.lisp - the reference PICA200's rasterizer: what a pixel and a texel hold, and the ISA of their rules.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Memory is the guest's, at physical addresses that the machine answers (PICA-READ32, cmd.lisp): the instructions say
;;;; where a thing lies and what its bytes mean, and the program that runs them (pixel.lisp) fetches and stores between.

(in-package :isa.pica)

(deftype pf-words (n) `(simple-array (unsigned-byte 32) (,n)))
(defmacro pf-words (n) `(make-array ,n :element-type '(unsigned-byte 32) :initial-element 0))

(defstruct (pf (:conc-name pf-))
  (tx 0 :type u32) (ty 0 :type u32) (width 0 :type u32) (address 0 :type u32)
  (base 0 :type u32) (at 0 :type u32) (word 0 :type u32) (bytes 0 :type u32) (half 0 :type u32) (bx 0 :type u32) (by 0 :type u32)
  (raw 0 :type u32) (raw2 0 :type u32)
  (c (pf-words 4) :type (pf-words 4))
  ;; the triangle: the clipping's two polygons of 12 vertices of 27 words, and what is worked out once
  (va (pf-words 324) :type (pf-words 324)) (vb (pf-words 324) :type (pf-words 324))
  (dist (pf-words 2) :type (pf-words 2)) (in (pf-words 2) :type (pf-words 2))
  (hx 0 :type u32) (hy 0 :type u32) (cx 0 :type u32) (cy 0 :type u32)
  (vert (pf-words 3) :type (pf-words 3)) (xs (pf-words 3) :type (pf-words 3)) (ys (pf-words 3) :type (pf-words 3)) (turn 0 :type u32)
  (bias (pf-words 3) :type (pf-words 3)) (minx 0 :type u32) (miny 0 :type u32) (maxx 0 :type u32) (maxy 0 :type u32)
  (scissor 0 :type u32) (sx1 0 :type u32) (sy1 0 :type u32) (sx2 0 :type u32) (sy2 0 :type u32)
  ;; a row
  (y 0 :type u32) (ry (pf-words 3) :type (pf-words 3))
  ;; a pixel
  (x 0 :type u32) (keep 0 :type u32) (w (pf-words 3) :type (pf-words 3)) (f (pf-words 3) :type (pf-words 3))
  (wsum 0 :type u32) (wi 0 :type u32) (depth 0 :type u32)
  (on 0 :type u32) (coord 0 :type u32) (refuse 0 :type u32) (s 0 :type u32) (tt 0 :type u32)
  (border 0 :type u32) (tw 0 :type u32) (th 0 :type u32) (ix 0 :type u32) (iy 0 :type u32) (fetch 0 :type u32)
  (src (pf-words 8) :type (pf-words 8))
  (prev 0 :type u32) (buffer 0 :type u32) (next 0 :type u32) (constant 0 :type u32)
  (pick (pf-words 3) :type (pf-words 3)) (apick (pf-words 3) :type (pf-words 3))
  (arg (pf-words 3) :type (pf-words 3)) (aarg (pf-words 3) :type (pf-words 3)) (rgb 0 :type u32) (alpha 0 :type u32)
  (colour 0 :type u32) (fog-index 0 :type u32) (fog-f 0 :type u32) (lut (pf-words 128) :type (pf-words 128))
  ;; the buffers
  (buf 0 :type u32) (bpp 0 :type u32) (format 0 :type u32) (place 0 :type u32)
  (zf 0 :type u32) (zword 0 :type u32) (zwrite 0 :type u32) (z 0 :type u32) (stored 0 :type u32) (writes 0 :type u32)
  (ops 0 :type u32) (stencil 0 :type u32) (ref 0 :type u32) (smask 0 :type u32) (action 0 :type u32) (sbyte 0 :type u32)
  (dst 0 :type u32) (blendk 0 :type u32) (out 0 :type u32))

(defregs pf
  (tx :width 32 :doc "a texel's column, and its row from the tiles' first one (the image's bottom)") (ty :width 32)
  (width :width 32 :doc "the texture's texels across, and the physical byte it begins at") (address :width 32)
  (base :width 32 :doc "the byte its 8 x 8 tile begins at") (at :width 32 :doc "the texel's first byte; of an ETC1 block, its alpha's")
  (word :width 32 :doc "an ETC1 block's colour word") (bytes :width 3 :storage 32 :doc "the bytes to fetch at AT")
  (half :width 1 :storage 32 :doc "1: the texel is the byte's upper half")
  (bx :width 2 :storage 32 :doc "its place in the 4 x 4 block") (by :width 2 :storage 32)
  (raw :width 32 :doc "the bytes fetched, little-endian; of an ETC1 block its colour word's lower half") (raw2 :width 32 :doc "and its upper half")
  (c :count 4 :width 8 :storage 32 :doc "a colour, R G B A")
  ;; ---- once a triangle (prim.lisp)
  (va :count 324 :width 32 :doc "the clipping's two polygons, 12 vertices of 27 floats: the batch's 24, then the screen's x y z") (vb :count 324 :width 32)
  (dist :count 2 :width 32 :doc "a vertex's distance from a clipping edge, and whether it is inside") (in :count 2 :width 1 :storage 32)
  (hx :width 32 :doc "the viewport: its half sizes, floats, and its corner") (hy :width 32) (cx :width 32) (cy :width 32)
  (vert :count 3 :width 4 :storage 32 :doc "the three vertices of the fan that is drawn") (xs :count 3 :width 16 :storage 32 :doc "their places, 12.4") (ys :count 3 :width 16 :storage 32)
  (turn :width 2 :storage 32 :doc "0 it is drawn, 1 its last two vertices change places first, 2 it is culled")
  (bias :count 3 :width 32 :doc "-1 on a right or flat-bottom edge, else 0")
  (minx :width 32 :doc "the pixels tried, 12.4") (miny :width 32) (maxx :width 32) (maxy :width 32)
  (scissor :width 2 :storage 32) (sx1 :width 32) (sy1 :width 32) (sx2 :width 32) (sy2 :width 32)
  ;; ---- a row's
  (y :width 32 :doc "the middle of the row, 12.4") (ry :count 3 :width 32 :doc "the part of each edge's weight that the row alone gives")
  ;; ---- a pixel's
  (x :width 32 :doc "the middle of the pixel, 12.4") (keep :width 1 :storage 32 :doc "1: nothing has thrown it away yet")
  (w :count 3 :width 32 :doc "its weights, integers, and as floats") (f :count 3 :width 32) (wsum :width 32) (wi :width 32 :doc "1 over the weighed 1/w")
  (depth :width 32 :doc "its depth, a float")
  (on :width 1 :storage 32 :doc "1: the unit is on") (coord :width 2 :storage 32 :doc "which coordinates it takes")
  (refuse :width 1 :storage 32 :doc "1: a kind of texture that is not described") (s :width 32 :doc "its texture coordinates, floats") (tt :width 32)
  (border :width 32 :doc "the unit's border colour") (tw :width 11 :storage 32) (th :width 11 :storage 32) (ix :width 32 :doc "the texel's place before wrapping") (iy :width 32)
  (fetch :width 1 :storage 32 :doc "1: the texel is in memory")
  (src :count 8 :width 32 :doc "the combiner's sources, R G B A from the lowest byte: 0 primary, 1 2 the fragment's, 3 to 6 the textures")
  (prev :width 32 :doc "the stage before") (buffer :width 32) (next :width 32) (constant :width 32)
  (pick :count 3 :width 32 :doc "a stage's three colours, and the three of its alpha") (apick :count 3 :width 32)
  (arg :count 3 :width 32 :doc "the same, modified") (aarg :count 3 :width 8 :storage 32) (rgb :width 32) (alpha :width 8 :storage 32)
  (colour :width 32 :doc "the fragment's colour") (fog-index :width 32) (fog-f :width 32) (lut :count 128 :width 32 :doc "the fog's table")
  ;; ---- the buffers
  (buf :width 32 :doc "a buffer's first byte") (bpp :width 3 :storage 32) (format :width 3 :storage 32) (place :width 32 :doc "the pixel's first byte in it")
  (zf :width 2 :storage 32 :doc "the depth buffer's format") (zword :width 32 :doc "its bytes at the pixel") (zwrite :width 1 :storage 32)
  (z :width 32 :doc "the fragment's depth as it is stored, and the one there") (stored :width 32) (writes :width 1 :storage 32 :doc "1: depth and stencil may be written")
  (ops :width 32 :doc "the stencil's three actions") (stencil :width 1 :storage 32) (ref :width 8 :storage 32) (smask :width 8 :storage 32)
  (action :width 3 :storage 32) (sbyte :width 8 :storage 32 :doc "the stencil that is stored")
  (dst :width 32 :doc "the colour in the buffer") (blendk :width 32 :doc "the blend's constant") (out :width 32))

;; at three rates: a stage's number (8 bits) above the 32 bits that rule it
(defisa pica-tri :width 40 :state pf :doc "the reference PICA200's set-up of a triangle, and of each of its rows")
(defisa pica-pix :width 40 :state pf :doc "the reference PICA200's rules of a texel and a pixel")
