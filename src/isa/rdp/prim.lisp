;;;; prim.lisp - a primitive of the RDP as instructions: its edges and attributes, once for it.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The ISA RDP-SETUP takes the words of a triangle or rectangle command into the edges and attributes that the walker
;;;; reads ([N64BREW] "Reality Display Processor/Commands"). A word is a stage's number above what rules it: a lane of an
;;;; attribute block and where it goes. A number with a sign is held in two's complement in 32 bits; RDP-SETUP-TAKE hands
;;;; them to the primitive's context (state.lisp), which the walker and a card's side read.

(in-package :isa.rdp)

(defstruct (rdpp (:conc-name rdpp-))
  (cmd (make-array 22 :element-type '(unsigned-byte 64) :initial-element 0) :type (simple-array (unsigned-byte 64) (22)))
  (first 0 :type u64)
  (flip 0 :type u32) (yl 0 :type u32) (ym 0 :type u32) (yh 0 :type u32) (ystart 0 :type u32)
  (xl 0 :type u32) (xh 0 :type u32) (xm 0 :type u32) (dxldy 0 :type u32) (dxhdy 0 :type u32) (dxmdy 0 :type u32) (dxneg 0 :type u32)
  (v (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array (unsigned-byte 32) (8)))
  (dx (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array (unsigned-byte 32) (8)))
  (de (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array (unsigned-byte 32) (8)))
  (dy (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array (unsigned-byte 32) (8))))

(defregs rdpp
  (cmd :count 22 :width 64 :doc "the command's words")
  (first :width 64 :doc "a rectangle's first word")
  (flip :width 1 :storage 32 :doc "1: the major edge is on the left")
  (yl :width 32 :doc "quarter rows: the edges' ends, and the row where the walk begins") (ym :width 32) (yh :width 32) (ystart :width 32)
  (xl :width 32 :doc "the edges' places and slopes, s.16") (xh :width 32) (xm :width 32)
  (dxldy :width 32) (dxhdy :width 32) (dxmdy :width 32) (dxneg :width 1 :storage 32)
  (v :count 8 :width 32 :doc "R G B A S T W Z at the major edge, and their steps: a pixel right, along the edge, a row down")
  (dx :count 8 :width 32) (de :count 8 :width 32) (dy :count 8 :width 32))

(defisa rdp-setup :width 32 :state rdpp :doc "a primitive's edges and attributes, from its command")

(definsn rdp-setup clear "00000000 ------------------------" (:doc "nothing of the last primitive is left")
  (dotimes (k 8)
    (set-reg v k 0) (set-reg dx k 0) (set-reg de k 0) (set-reg dy k 0))
  (set-reg dxhdy 0) (set-reg dxmdy 0) (set-reg dxldy 0) (set-reg dxneg 0))

(definsn rdp-setup rows "00000001 ------------------------" (:doc "a triangle's rows and side, of its first word")
  (let ((w (reg cmd 0)))
    (set-reg flip (ldb (byte 1 55) w))
    (set-reg yl (wrap 32 (sext 14 (ldb (byte 14 32) w))))
    (set-reg ym (wrap 32 (sext 14 (ldb (byte 14 16) w))))
    (set-reg yh (wrap 32 (sext 14 (ldb (byte 14 0) w))))
    (set-reg ystart (wrap 32 (logand (sext 14 (ldb (byte 14 0) w)) (lognot 3))))))

(definsn rdp-setup edges "00000010 ------------------------" (:doc "its three edges: the place (s.16) and the slope")
  (let ((w1 (reg cmd 1)) (w2 (reg cmd 2)) (w3 (reg cmd 3)))
    (set-reg xl (wrap 32 (sext 28 (ldb (byte 32 32) w1))))
    (set-reg xh (wrap 32 (sext 28 (ldb (byte 32 32) w2))))
    (set-reg xm (wrap 32 (sext 28 (ldb (byte 32 32) w3))))
    (set-reg dxldy (wrap 32 (sext 30 (ldb (byte 32 0) w1))))
    (set-reg dxhdy (wrap 32 (sext 30 (ldb (byte 32 0) w2))))
    (set-reg dxmdy (wrap 32 (sext 30 (ldb (byte 32 0) w3))))
    (set-reg dxneg (ldb (byte 1 31) (ldb (byte 32 0) w2)))))

(defmacro attribute-half (i)
  "the 16 bits of LANE (0 the top) in word I of the attribute block at BASE, or (SAME) in the command's first word"
  `(logand (ash (reg cmd (if (= same 1) 0 (+ base ,i))) (- (- 48 (* 16 lane)))) #xFFFF))

(definsn rdp-setup attribute "00000011 ------------- same:1 lane:2 base:5 to:3"
  (:doc "one attribute of a block of eight words: words 0 and 2 the value's integer and fraction, 1 and 3 d/dx, 4 and 6 d/de,
         5 and 7 d/dy. SAME: every word reads as the command's first (a shade that a triangle does not bring)")
  (set-reg v to (logior (ash (attribute-half 0) 16) (attribute-half 2)))
  (set-reg dx to (logior (ash (attribute-half 1) 16) (attribute-half 3)))
  (set-reg de to (logior (ash (attribute-half 4) 16) (attribute-half 6)))
  (set-reg dy to (logior (ash (attribute-half 5) 16) (attribute-half 7))))

(definsn rdp-setup depth "00000100 ------------------- base:5" (:doc "a triangle's Z block: the value and its three steps")
  (let ((z0 (reg cmd base)) (z1 (reg cmd (+ base 1))))
    (set-reg v 7 (ash z0 -32)) (set-reg dx 7 (logand z0 #xFFFFFFFF))
    (set-reg de 7 (ash z1 -32)) (set-reg dy 7 (logand z1 #xFFFFFFFF))))

(definsn rdp-setup rectangle "00000101 ----------------------- whole:1"
  (:doc "a rectangle of its first word: two vertical edges, the left one major. WHOLE (fill and copy mode): the bottom row is
         drawn whole")
  (let* ((w (reg first))
         (yl (logior (ldb (byte 12 32) w) (if (= whole 1) 3 0)))
         (yh (ldb (byte 12 0) w)))
    (set-reg flip 1)
    (set-reg yl yl) (set-reg ym yl) (set-reg yh yh) (set-reg ystart (wrap 32 (logand yh (lognot 3))))
    (set-reg xl (ash (ldb (byte 12 44) w) 14)) (set-reg xm (ash (ldb (byte 12 44) w) 14))
    (set-reg xh (ash (ldb (byte 12 12) w) 14))))

(definsn rdp-setup texture "00000110 ----------------------- flip:1"
  (:doc "a texture rectangle's S and T (s10.5) and steps (s5.10), of its second word, as values with 21 fraction bits; FLIP:
         S and T change places")
  (let* ((w (reg cmd 1))
         (s (wrap 32 (ash (ldb (byte 16 48) w) 16)))
         (tt (wrap 32 (ash (ldb (byte 16 32) w) 16)))
         (ds (wrap 32 (ash (sext 16 (ldb (byte 16 16) w)) 11)))
         (dt (wrap 32 (ash (sext 16 (ldb (byte 16 0) w)) 11))))
    (set-reg v 4 s) (set-reg v 5 tt)
    (if (= flip 1)
        (progn (set-reg dx 5 dt) (set-reg de 4 ds) (set-reg dy 4 ds))
        (progn (set-reg dx 4 ds) (set-reg de 5 dt) (set-reg dy 5 dt)))))

(define-executor rdp-setup-step rdp-setup)

(defun rdp-setup-take (rdp s)
  "what the set-up left, into the primitive's context"
  (declare (type rdp rdp) (type rdpp s))
  (let ((px (rdp-px rdp)))
    (dotimes (k 8)
      (setf (aref (px-e-v px) k) (sext 32 (aref (rdpp-v s) k)) (aref (px-e-dx px) k) (sext 32 (aref (rdpp-dx s) k))
            (aref (px-e-de px) k) (sext 32 (aref (rdpp-de s) k)) (aref (px-e-dy px) k) (sext 32 (aref (rdpp-dy s) k))))
    (setf (px-flip px) (rdpp-flip s) (px-e-dxneg px) (rdpp-dxneg s)
          (px-e-yl px) (sext 32 (rdpp-yl s)) (px-e-ym px) (sext 32 (rdpp-ym s)) (px-e-yh px) (sext 32 (rdpp-yh s))
          (px-e-ystart px) (sext 32 (rdpp-ystart s))
          (px-e-xl px) (sext 32 (rdpp-xl s)) (px-e-xh px) (sext 32 (rdpp-xh s)) (px-e-xm px) (sext 32 (rdpp-xm s))
          (px-e-dxldy px) (sext 32 (rdpp-dxldy s)) (px-e-dxhdy px) (sext 32 (rdpp-dxhdy s))
          (px-e-dxmdy px) (sext 32 (rdpp-dxmdy s))))
  nil)
