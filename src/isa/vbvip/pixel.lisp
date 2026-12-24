;;;; pixel.lisp - a pixel of a rectangle that the VB's video processor draws into its frame buffer, as instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A primitive is a rectangle for ONE eye: a world's window, or an object's cell of 8 x 8. What its pixels do is a chain
;;;; of rules: the place in the source, the map's cell there, the cell's dot, its colour through a palette, and the store of
;;;; 2 bits into the frame buffer. A normal, line shift or affine world takes its cells from a map; an object is one cell.
;;;;
;;;; An instruction's word is its stage's number (8 bits) above a register of the machine, 32 bits: the world's first word
;;;; (bits 12-13 the mode, 10-11 and 8-9 the map's width and height, 7 the over-plane, 0-3 the map's base), bit 16 the eye,
;;;; bit 17 set for an object. The bits choose the instruction and are its fields.
;;;;
;;;; The memories are the machine's own, seen as register files: CHR the characters, DRAM the maps and parameters, FB the
;;;; four frame buffers (BUFFER says which), 2 bits a dot, a column of 224 dots in 64 bytes. A rule that draws no pixel
;;;; (a dot 0) clears KEEP; the last instruction stores where KEEP is 1.

(in-package :isa.vbvip)

;; where they lie in the machine's memory: the machine's own names are these (src/sys/vb/sched.lisp)
(defconstant +chr-at+ #x40000)
(defconstant +dram-at+ #x50000)
(defconstant +fb-at+ #x20000)

(defstruct (vip (:conc-name vip-))
  ;; the primitive's
  (over 0 :type u32) (buffer 0 :type u32)
  (gplt (make-array 4 :element-type '(unsigned-byte 16) :initial-element 0) :type (simple-array (unsigned-byte 16) (4)))
  (jplt (make-array 4 :element-type '(unsigned-byte 16) :initial-element 0) :type (simple-array (unsigned-byte 16) (4)))
  (att (make-array 11 :element-type '(unsigned-byte 16) :initial-element 0) :type (simple-array (unsigned-byte 16) (11)))
  (x0 0 :type u32) (x1 0 :type u32) (y0 0 :type u32) (y1 0 :type u32) (gy 0 :type u32) (sxbase 0 :type u32)
  ;; the line's
  (dx0 0 :type u32) (sx0 0 :type u32) (py 0 :type u32)
  (fx 0 :type u32) (fy 0 :type u32) (adx 0 :type u32) (ady 0 :type u32)
  ;; the pixel's
  (px 0 :type u32) (sx 0 :type u32) (sy 0 :type u32) (cell 0 :type u32) (dot 0 :type u32) (colour 0 :type u32) (keep 0 :type u32)
  (program (make-array 5 :element-type '(unsigned-byte 64) :initial-element 0) :type (simple-array (unsigned-byte 64) (5)))
  (steps 0 :type u32))

(defregs vip
  (chr :count 16384 :width 16 :memory +chr-at+ :order :le)
  (dram :count 65536 :width 16 :memory +dram-at+ :order :le)
  (fb :count 98304 :width 8 :memory +fb-at+ :order :le)
  (over :width 16 :slot vip-over)           ; the over-plane's cell, as a map's word
  (buffer :width 2 :slot vip-buffer)        ; the frame buffer drawn into: twice the pair's number, and the eye
  (gplt :count 4 :width 16 :slot vip-gplt) (jplt :count 4 :width 16 :slot vip-jplt)
  (att :count 11 :width 16 :slot vip-att)   ; the world's entry, its first 11 words
  (x0 :width 32 :slot vip-x0) (x1 :width 32 :slot vip-x1)   ; the window's columns and lines on the picture, both ends in it
  (y0 :width 32 :slot vip-y0) (y1 :width 32 :slot vip-y1)
  (gy :width 32 :slot vip-gy) (sxbase :width 32 :slot vip-sxbase)
  (dx0 :width 32 :slot vip-dx0)             ; the window's first column, the parallax in it
  (sx0 :width 32 :slot vip-sx0)             ; the source's column there, on this line
  (py :width 8 :slot vip-py)
  (fx :width 32 :slot vip-fx) (fy :width 32 :slot vip-fy)       ; an affine line's source place, 23.9
  (adx :width 32 :slot vip-adx) (ady :width 32 :slot vip-ady)   ; and what a column adds to it
  (px :width 9 :slot vip-px) (sx :width 32 :slot vip-sx) (sy :width 32 :slot vip-sy)
  (cell :width 16 :slot vip-cell) (dot :width 2 :slot vip-dot) (colour :width 2 :slot vip-colour)
  (keep :width 1 :slot vip-keep))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *vbpx-stages* '(place cell dot colour store) "a pixel's stages, in their order; a stage's place is its number")
  (defun vbpx-stage (name)
    (or (position name *vbpx-stages*) (error "no pixel stage ~S (the stages: ~{~(~A~)~^ ~})" name *vbpx-stages*))))

(defisa vbpx :width 40 :state vip :doc "a pixel of a rectangle: a stage's number, then the machine's register")

(defmacro defvbpx (name stage encoding &body body)
  "the instruction NAME of STAGE where the machine's register is ENCODING (32 bits)"
  `(definsn vbpx ,name ,(format nil "~8,'0B ~A" (vbpx-stage stage) encoding) ,@body))

(defvbpx place-normal place "-------------- 0 - -- 0- ------------"
  (:doc "a normal world's (and a line shift's) pixel: its column from the line's first, the source row the line's")
  (set-reg sx (wrap 32 (+ (reg sx0) (- (reg px) (sext 32 (reg dx0)))))))

(defvbpx place-affine place "-------------- 0 - -- 10 ------------"
  (:doc "an affine world's pixel: the line's place, a step a column, the parts below the dot dropped")
  ;; inside a window the step is under 2048, the line's place has 23 bits and a sign, a column's step is a signed word
  (let* ((step (logand (wrap 32 (- (reg px) (sext 32 (reg dx0)))) #x7FF))
         (x (ash (+ (sext 24 (logand (reg fx) #xFFFFFF)) (* step (sext 16 (logand (reg adx) #xFFFF)))) -9))
         (y (ash (+ (sext 24 (logand (reg fy) #xFFFFFF)) (* step (sext 16 (logand (reg ady) #xFFFF)))) -9)))
    (set-reg sx (wrap 32 x))
    (set-reg sy (wrap 32 y))))

(defvbpx place-object place "-------------- 1 - ----------------"
  (:doc "an object's pixel: its column in the cell")
  (set-reg sx (wrap 32 (- (reg px) (sext 32 (reg dx0))))))

(defmacro map-cell (wx wy scx base)
  "the word of the map of BASE at the source place WX, WY inside it: maps of 512 x 512 dots, 64 x 64 cells, side by side"
  `(reg dram (ash (logand (+ (ash ,base 13)
                             (* 2 (logior (ash (ash ,wx -9) 12) (ash (ash ,wy -9) (+ 12 ,scx))
                                          (ash (logand (ash ,wy -3) 63) 6) (logand (ash ,wx -3) 63))))
                          #x1FFFE)
                 -1)))

(defvbpx cell-repeat cell "-------------- 0 - ---- scx:2 scy:2 0 --- base:4"
  (:doc "the map's cell at the source place, the map repeated beyond its sides")
  (let* ((wx (logand (reg sx) (- (ash 512 scx) 1))) (wy (logand (reg sy) (- (ash 512 scy) 1))))
    (set-reg cell (map-cell wx wy scx base))))

(defvbpx cell-over cell "-------------- 0 - ---- scx:2 scy:2 1 --- base:4"
  (:doc "the same, and the over-plane's cell beyond the map's sides")
  (let* ((wx (logand (reg sx) (- (ash 512 scx) 1))) (wy (logand (reg sy) (- (ash 512 scy) 1)))
         (inside (and (= wx (reg sx)) (= wy (reg sy)))))
    (set-reg cell (if inside (map-cell wx wy scx base) (reg over)))))

(defvbpx cell-object cell "-------------- 1 - ----------------"
  (:doc "an object's own word, as a map's: the character, the flips, the palette")
  (set-reg cell (reg att 3)))

(defvbpx dot-of-cell dot "--------------------------------"
  (:doc "the cell's character, mirrored as its bits 13 and 12 say: the dot there, 2 bits; 0 is no dot")
  (let* ((fx (logxor (logand (reg sx) 7) (* 7 (bit-at (reg cell) 13))))
         (fy (logxor (logand (reg sy) 7) (* 7 (bit-at (reg cell) 12))))
         (d (logand (ash (reg chr (+ (* 8 (logand (reg cell) #x7FF)) fy)) (- (* 2 fx))) 3)))
    (set-reg dot d) (set-reg keep (if (= d 0) 0 1))))

(defvbpx colour-world colour "-------------- 0 - ----------------"
  (:doc "a world's dot through its cell's palette")
  (set-reg colour (logand (ash (reg gplt (ash (reg cell) -14)) (- (* 2 (reg dot)))) 3)))

(defvbpx colour-object colour "-------------- 1 - ----------------"
  (:doc "an object's dot through its palette")
  (set-reg colour (logand (ash (reg jplt (ash (reg cell) -14)) (- (* 2 (reg dot)))) 3)))

(defvbpx store-dot store "--------------------------------"
  (:doc "the 2 bits into the buffer's byte: a column of the picture in 64 bytes, four dots a byte, the top one lowest")
  (when (= (reg keep) 1)
    (let* ((at (+ (* (reg buffer) #x6000) (* (min (reg px) 383) 64) (ash (reg py) -2)))
           (shift (* 2 (logand (reg py) 3))))
      (set-reg fb at (logior (logand (reg fb at) (lognot (ash 3 shift))) (ash (reg colour) shift))))))

(defun vbpx-illegal (cpu insn)
  (declare (type vip cpu) (type (unsigned-byte 40) insn) (ignore cpu))
  (host-write-string "vbvip: no instruction of a pixel has the word ") (host-write-hex insn 10) (host-newline)
  nil)
(define-executor vbpx-step vbpx :illegal vbpx-illegal)
