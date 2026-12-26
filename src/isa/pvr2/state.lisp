;;;; state.lisp - the PowerVR2's drawing: what a triangle, a row and a pixel hold, and the ISAs of the three.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Video memory is the board's, 8 MiB in the guest's flat memory at +PV-VRAM-AT+, read by halfwords. The chip sees it in
;;;; two orders: textures lie in it as the 64-bit bus has it, the frame buffer as the 32-bit one does, whose words are the
;;;; other's low halves in the first 4 MiB and its high halves in the last (PV-BY-32, pixel.lisp). TARGET is VRAM again under the name
;;;; that a pixel's own place has. The depths are no video memory: the chip holds them for one tile at a time.
;;;;
;;;; A register that is said to be a float holds the bits of one, 32 of them (src/core/float.lisp).

(in-package :isa.pvr2)

(defconstant +pv-vram-at+ #x04000000 "where the board has video memory")
(defconstant +pv-depths+ 307200 "the depths there are: 640 x 480")

(deftype pv-words (n) `(simple-array (unsigned-byte 32) (,n)))
(defmacro pv-words (n) `(make-array ,n :element-type '(unsigned-byte 32) :initial-element 0))

(defstruct (pv (:conc-name pv-))
  (pal (pv-words 1024) :type (pv-words 1024)) (zbuf (pv-words 307200) :type (pv-words 307200))
  ;; the triangle as it was sent: its vertices and its parameter words
  (vx (pv-words 3) :type (pv-words 3)) (vy (pv-words 3) :type (pv-words 3)) (vz (pv-words 3) :type (pv-words 3))
  (vu (pv-words 3) :type (pv-words 3)) (vv (pv-words 3) :type (pv-words 3)) (vc (pv-words 3) :type (pv-words 3)) (vo (pv-words 3) :type (pv-words 3))
  (isp 0 :type u32) (tsp 0 :type u32) (tcw 0 :type u32)
  (list 0 :type u32) (textured 0 :type u32) (offset 0 :type u32)
  ;; the chip's registers that rule a stage, as the host last wrote them, and the picture's size
  (fb-w-ctrl 0 :type u32) (fb-w-linestride 0 :type u32) (fb-w-sof1 0 :type u32) (text-control 0 :type u32) (pal-ram-ctrl 0 :type u32) (pt-alpha-ref 0 :type u32)
  (wide 640 :type u32) (high 480 :type u32)
  ;; once a triangle
  (some 0 :type u32) (inv 0 :type u32) (x0 0 :type u32) (x1 0 :type u32) (y0 0 :type u32) (y1 0 :type u32)
  (ex (pv-words 2) :type (pv-words 2)) (ey (pv-words 2) :type (pv-words 2)) (uz (pv-words 3) :type (pv-words 3)) (vvz (pv-words 3) :type (pv-words 3))
  (lu 3 :type u32) (lv 3 :type u32) (pitch 8 :type u32) (base 0 :type u32) (sof 0 :type u32) (stride 0 :type u32)
  (plane 0 :type u32) (behind 0 :type u32)
  ;; once a row
  (y 0 :type u32) (first 0 :type u32) (past 0 :type u32) (ry (pv-words 2) :type (pv-words 2))
  ;; once a pixel
  (x 0 :type u32) (keep 0 :type u32) (at 0 :type u32) (w (pv-words 3) :type (pv-words 3)) (z 0 :type u32) (c (pv-words 4) :type (pv-words 4))
  (u 0 :type u32) (v 0 :type u32) (tu 0 :type u32) (tv 0 :type u32) (index 0 :type u32) (spot 0 :type u32) (raw 0 :type u32) (te (pv-words 4) :type (pv-words 4))
  (place 0 :type u32) (d (pv-words 3) :type (pv-words 3)))

(defregs pv
  (vram :count 4194304 :width 16 :memory +pv-vram-at+ :order :le)
  (target :count 4194304 :width 16 :alias (vram 0))
  (pal :count 1024 :width 32) (zbuf :count 307200 :width 32 :doc "1/W of each pixel, a float, the greater the nearer; 640 to a row, whatever the picture has")
  (vx :count 3 :width 32 :doc "the vertices' place, floats in pixels") (vy :count 3 :width 32) (vz :count 3 :width 32 :doc "their 1/W, a float")
  (vu :count 3 :width 32 :doc "their texture coordinates, floats: 1.0 is the texture's whole size") (vv :count 3 :width 32)
  (vc :count 3 :width 32 :doc "their base colour, A R G B from the top") (vo :count 3 :width 32 :doc "their offset colour, the same")
  (wide :width 10 :storage 32 :doc "the picture's columns and rows, 640 x 480 at most") (high :width 9 :storage 32)
  ;; ---- a triangle's, which PV-SETUP's instructions write (prim.lisp)
  (some :width 1 :storage 32 :doc "1: it has an area, neither next to nothing nor beyond all measure")
  (inv :width 32 :doc "1 / its area twice, a float; below 0 where its vertices go around the other way")
  (x0 :width 10 :storage 32 :doc "its columns and rows: the first, and the one past the last") (x1 :width 10 :storage 32) (y0 :width 9 :storage 32) (y1 :width 9 :storage 32)
  (ex :count 2 :width 32 :doc "the edge from vertex 1 to 2, and from 2 to 0, floats") (ey :count 2 :width 32)
  (uz :count 3 :width 32 :doc "the vertices' U / W and V / W, floats") (vvz :count 3 :width 32)
  (lu :width 4 :below 11 :storage 32 :doc "the texture has 2^LU texels across, 2^LV down") (lv :width 4 :below 11 :storage 32)
  (pitch :width 11 :storage 32 :doc "the texels from a row to the next where it lies row by row")
  (base :width 25 :storage 32 :doc "the byte of video memory that the texture's largest level begins at, not yet held within it")
  (sof :width 23 :storage 32 :doc "the frame buffer's first byte, and its bytes from a row to the next") (stride :width 12 :storage 32)
  (plane :width 23 :storage 32 :doc "the first byte of the scene's parameters, by the 32-bit bus") (behind :width 24 :storage 32 :doc "the colour behind the scene")
  ;; ---- a row's, which PV-ROW's write
  (y :width 9 :below 480 :storage 32) (first :width 10 :storage 32 :doc "the pixels tried: the first, and the one past the last") (past :width 10 :storage 32)
  (ry :count 2 :width 32 :doc "an edge's share of the row in its weight, a float")
  ;; ---- a pixel's
  (x :width 10 :below 640 :storage 32) (keep :width 1 :storage 32 :doc "1: nothing has thrown it away yet") (at :width 19 :below 307200 :storage 32 :doc "its depth's number")
  (w :count 3 :width 32 :doc "the vertices' weights, floats") (z :width 32 :doc "its 1/W, a float")
  (c :count 4 :width 8 :storage 32 :doc "its colour, R G B A")
  (u :width 32 :doc "its texture coordinates, floats") (v :width 32) (tu :width 10 :storage 32 :doc "its texel's column and row") (tv :width 10 :storage 32)
  (index :width 21 :storage 32 :doc "the texel's number in its level, or with VQ its cell's") (spot :width 22 :storage 32 :doc "its halfword of video memory")
  (raw :width 32 :doc "the texel as it is stored, or its entry of the palette") (te :count 4 :width 8 :storage 32 :doc "the texel, R G B A")
  (place :width 23 :storage 32 :doc "the pixel's byte offset in 32-bit video memory") (d :count 3 :width 8 :storage 32 :doc "the colour there, R G B"))

;;; at three rates: a stage's number (8 bits) above the 32 bits of the register or the parameter word that rules it
(defisa pv-setup :width 40 :state pv :doc "a triangle's set-up, once for it")
(defisa pv-row :width 40 :state pv :doc "a triangle's row, once for each")
(defisa pv-pixel :width 40 :state pv :doc "a triangle's pixel")
