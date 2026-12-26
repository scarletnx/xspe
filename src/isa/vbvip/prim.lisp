;;;; prim.lisp - a world as instructions: what is worked out once for one eye's window, and once for each of its lines ([BEETLE-VB]).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; VBSET runs once a primitive on the world's entry (ATT): the window's columns and lines on the picture, its first column
;;;; and the source's with the parallax of the eye. VBROW runs once a line PY: the source's line, and the column that the
;;;; line's first dot takes, a line shift added. A word is a stage's number above the same register as the pixel's.

(in-package :isa.vbvip)

(defisa vbset :width 40 :state vip :doc "a world's set-up, once for each eye: a stage's number, then the machine's register")
(defisa vbrow :width 40 :state vip :doc "a line of a world's window")

(defmacro signed (n v) `(sext ,n (logand ,v ,(1- (ash 1 n)))))
(defmacro word-of (k) `(reg att ,k))

(definsn vbset window "00000000 -------------- 0 eye:1 ----------------"
  (:doc "the window of an eye: its columns and lines inside the picture, and where the map's first dot is")
  (let* ((side (if (= eye 1) 1 -1))
         (left (+ (signed 11 (word-of 1)) (* side (signed 9 (word-of 2)))))
         (top (signed 11 (word-of 3)))
         (wide (signed 11 (word-of 7)))
         (high (logand (word-of 8) #x3FF)))
    (set-reg dx0 (wrap 32 left))
    (set-reg x0 (wrap 32 (max 0 left)))
    (set-reg x1 (wrap 32 (min 383 (+ left wide))))
    (set-reg y0 (wrap 32 (max 0 top)))
    (set-reg y1 (wrap 32 (min 223 (+ top high))))
    (set-reg gy (wrap 32 top))
    (set-reg sxbase (wrap 32 (+ (signed 16 (word-of 4)) (* side (signed 9 (word-of 5))))))))

(definsn vbset window-object "00000000 -------------- 1 eye:1 ----------------"
  (:doc "an object's cell for an eye, 8 x 8: ATT has its four words")
  (let* ((side (if (= eye 1) 1 -1))
         (left (+ (signed 10 (word-of 0)) (* side (logand (word-of 1) #x3FFF))))
         (top (logand (word-of 2) 255)))
    (set-reg dx0 (wrap 32 left))
    (set-reg x0 (wrap 32 (max 0 left)))
    (set-reg x1 (wrap 32 (min 383 (+ left 7))))
    (set-reg y0 top)
    (set-reg y1 (wrap 32 (min 223 (+ top 7))))
    (set-reg gy top)))

(definsn vbrow row-object "00000000 -------------- 1 - ----------------"
  (:doc "a line of an object's cell")
  (set-reg sy (wrap 32 (- (sext 32 (reg py)) (sext 32 (reg gy))))))

(definsn vbrow row-affine "00000000 -------------- 0 eye:1 -- 10 ------------"
  (:doc "an affine world's line: five signed words from the parameter table, the eye's parallax in the source column")
  (let* ((down (- (sext 32 (reg py)) (sext 32 (reg gy))))
         (at (+ (* 2 (logand (word-of 9) #xFFF0)) (* 16 down)))
         (mx (sext 16 (reg dram (ash (logand at #x1FFFE) -1))))
         (mp (sext 16 (reg dram (ash (logand (+ at 2) #x1FFFE) -1))))
         (my (sext 16 (reg dram (ash (logand (+ at 4) #x1FFFE) -1))))
         (dx (sext 16 (reg dram (ash (logand (+ at 6) #x1FFFE) -1))))
         (dy (sext 16 (reg dram (ash (logand (+ at 8) #x1FFFE) -1))))
         (side (if (= eye 1) 64 -64)))
    (set-reg fx (wrap 32 (+ (* 64 mx) (* side mp))))
    (set-reg fy (wrap 32 (* 64 my)))
    (set-reg adx (wrap 32 dx))
    (set-reg ady (wrap 32 dy))))

(definsn vbrow row-normal "00000000 -------------- 0 - -- 00 ------------"
  (:doc "a normal world's line")
  (let* ((down (- (sext 32 (reg py)) (sext 32 (reg gy)))))
    (set-reg sy (wrap 32 (+ (signed 16 (word-of 6)) down)))
    (set-reg sx0 (reg sxbase))))

(definsn vbrow row-shift "00000000 -------------- 0 eye:1 -- 01 ------------"
  (:doc "a line shift world's line: a signed word for each eye's column, from the parameter table")
  (let* ((down (- (sext 32 (reg py)) (sext 32 (reg gy))))
         (at (+ (* 2 (logand (word-of 9) #xFFF0)) (* 2 (+ (* 2 down) eye))))
         (shift (sext 16 (reg dram (ash (logand at #x1FFFE) -1)))))
    (set-reg sy (wrap 32 (+ (signed 16 (word-of 6)) down)))
    (set-reg sx0 (wrap 32 (+ (reg sxbase) shift)))))

(defun vbset-illegal (cpu insn)
  (declare (type vip cpu) (type (unsigned-byte 40) insn) (ignore cpu))
  (host-write-string "vbvip: no instruction of a set-up has the word ") (host-write-hex insn 10) (host-newline)
  nil)
(define-executor vbset-step vbset :illegal vbset-illegal)
(define-executor vbrow-step vbrow :illegal vbset-illegal)
