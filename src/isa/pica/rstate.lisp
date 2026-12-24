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
  (c (pf-words 4) :type (pf-words 4)))

(defregs pf
  (tx :width 32 :doc "a texel's column, and its row from the tiles' first one (the image's bottom)") (ty :width 32)
  (width :width 32 :doc "the texture's texels across, and the physical byte it begins at") (address :width 32)
  (base :width 32 :doc "the byte its 8 x 8 tile begins at") (at :width 32 :doc "the texel's first byte; of an ETC1 block, its alpha's")
  (word :width 32 :doc "an ETC1 block's colour word") (bytes :width 3 :storage 32 :doc "the bytes to fetch at AT")
  (half :width 1 :storage 32 :doc "1: the texel is the byte's upper half")
  (bx :width 2 :storage 32 :doc "its place in the 4 x 4 block") (by :width 2 :storage 32)
  (raw :width 32 :doc "the bytes fetched, little-endian; of an ETC1 block its colour word's lower half") (raw2 :width 32 :doc "and its upper half")
  (c :count 4 :width 8 :storage 32 :doc "a colour, R G B A"))

;; a stage's number (8 bits) above the 32 bits that rule it
(defisa pica-pix :width 40 :state pf :doc "the reference PICA200's rules of a texel and a pixel")
