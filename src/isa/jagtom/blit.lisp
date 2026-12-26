;;;; blit.lisp - the Jaguar's blitter: its registers' set-up, a pixel and a row's end, as instructions ([JAG-SRM], [VJJAG]).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The command (B_CMD) says where a pixel comes from (bit 0: the source at A2, else the pattern) and what a row's end does
;;;; to each window's pointer (bits 9 and 10: its step is added, else X goes back by the row's pixels and Y one down). A
;;;; window's flags say its width in pixels (bits 14..9, a floating number: 4 bits of exponent, 2 of mantissa, 0 for 320);
;;;; A1's depth (bits 5..3) sets the pixel's size for both: 3 is a byte, 5 four bytes, any other two. A pixel is read and
;;;; written one after the other, so a source that lies in the target sees what was written before it.

(in-package :isa.jagtom)

(defstruct (blit (:conc-name blit-))
  (base1 0 :type u32) (base2 0 :type u32) (w1 0 :type u32) (w2 0 :type u32) (size 0 :type u32)
  (x1 0 :type u32) (y1 0 :type u32) (x2 0 :type u32) (y2 0 :type u32)
  (sx1 0 :type u32) (sy1 0 :type u32) (sx2 0 :type u32) (sy2 0 :type u32)
  (inner 0 :type u32) (outer 0 :type u32) (pattern 0 :type u32)
  (dst 0 :type u32) (src 0 :type u32) (value 0 :type u32))

(defregs blit
  (dram :count 2097152 :width 8 :memory 0 :order :be :doc "DRAM by bytes, at its place in guest memory")
  (base1 :width 32 :slot blit-base1) (base2 :width 32 :slot blit-base2)
  (w1 :width 32 :slot blit-w1 :doc "a window's width in pixels") (w2 :width 32 :slot blit-w2)
  (size :width 2 :storage 32 :slot blit-size :doc "a pixel's size: 0 a byte, 1 two, 2 four")
  (x1 :width 32 :slot blit-x1) (y1 :width 32 :slot blit-y1) (x2 :width 32 :slot blit-x2) (y2 :width 32 :slot blit-y2)
  (sx1 :width 32 :slot blit-sx1) (sy1 :width 32 :slot blit-sy1) (sx2 :width 32 :slot blit-sx2) (sy2 :width 32 :slot blit-sy2)
  (inner :width 16 :storage 32 :slot blit-inner :doc "pixels a row") (outer :width 16 :storage 32 :slot blit-outer)
  (pattern :width 32 :slot blit-pattern) (dst :width 32 :slot blit-dst) (src :width 32 :slot blit-src)
  (value :width 32 :slot blit-value))

;;; ---- the set-up: a stage's number, then the machine's register ------------------------------------------

(defisa blit-setup :width 40 :state blit :doc "a blit's registers, once before its rows")

(definsn blit-setup window-1 "00000000 ----------------- exp:4 man:2 --- depth:3 ---" (:doc "A1_FLAGS: the width and the pixel's size")
  (set-reg w1 (if (= (logior exp man) 0) 320 (ash (logior 4 man) (if (>= exp 2) (- exp 2) 0))))
  (set-reg size (case depth (3 0) (5 2) (t 1))))
(definsn blit-setup window-2 "00000001 ----------------- exp:4 man:2 ---------" (:doc "A2_FLAGS: the source's width")
  (set-reg w2 (if (= (logior exp man) 0) 320 (ash (logior 4 man) (if (>= exp 2) (- exp 2) 0)))))
(definsn blit-setup pointer-1 "00000010 y:16 x:16" (:doc "A1_PIXEL")
  (set-reg x1 (wrap 32 (sext 16 x))) (set-reg y1 (wrap 32 (sext 16 y))))
(definsn blit-setup pointer-2 "00000011 y:16 x:16" (:doc "A2_PIXEL")
  (set-reg x2 (wrap 32 (sext 16 x))) (set-reg y2 (wrap 32 (sext 16 y))))
(definsn blit-setup step-1 "00000100 y:16 x:16" (:doc "A1_STEP")
  (set-reg sx1 (wrap 32 (sext 16 x))) (set-reg sy1 (wrap 32 (sext 16 y))))
(definsn blit-setup step-2 "00000101 y:16 x:16" (:doc "A2_STEP")
  (set-reg sx2 (wrap 32 (sext 16 x))) (set-reg sy2 (wrap 32 (sext 16 y))))
(definsn blit-setup count "00000110 outer:16 inner:16" (:doc "B_COUNT: pixels a row, and rows (0 is one)")
  (set-reg inner inner) (set-reg outer (if (= outer 0) 1 outer)))

(define-executor blit-setup-step blit-setup)

;;; ---- a row's end: the command -----------------------------------------------------------------------

(defisa blit-row :width 32 :word 32 :endian :big :state blit :doc "after a row, by B_CMD")

(definsn blit-row row "--------------------- upda2:1 upda1:1 ---------" (:doc "the pointers go on to the next row")
  (if (= upda1 1)
      (progn (set-reg x1 (wrap 32 (+ (reg x1) (reg sx1)))) (set-reg y1 (wrap 32 (+ (reg y1) (reg sy1)))))
      (progn (set-reg x1 (wrap 32 (- (reg x1) (reg inner)))) (set-reg y1 (wrap 32 (+ (reg y1) 1)))))
  (if (= upda2 1)
      (progn (set-reg x2 (wrap 32 (+ (reg x2) (reg sx2)))) (set-reg y2 (wrap 32 (+ (reg y2) (reg sy2)))))
      (progn (set-reg x2 (wrap 32 (- (reg x2) (reg inner)))) (set-reg y2 (wrap 32 (+ (reg y2) 1))))))

(define-executor blit-row-step blit-row)

;;; ---- a pixel: a stage's number, then the command's SRCEN and the size ---------------------------------

(defisa blit-pixel :width 16 :word 16 :endian :big :state blit :doc "a pixel of a blit: a stage's number, SRCEN, the size")

(defmacro blit-place (base x y w)
  "the address of the pixel at X, Y of a window of W pixels a row at BASE, a pixel of 2^SIZE bytes"
  `(wrap 32 (+ (reg ,base) (ash (wrap 32 (+ (reg ,x) (wrap 32 (* (reg ,y) (reg ,w))))) (reg size)))))
(defmacro blit-half (a) "the halfword at the even address A, its high byte first" `(logior (ash (reg dram ,a) 8) (reg dram (+ ,a 1))))

(definsn blit-pixel place "00000000 ----- - --" (:doc "where the pixel goes, and where it comes from")
  (set-reg dst (blit-place base1 x1 y1 w1))
  (set-reg src (blit-place base2 x2 y2 w2)))
(definsn blit-pixel pattern "00000001 ----- 0 --" (:doc "the pattern, as wide as the pixel")
  (set-reg value (case (reg size) (0 (logand (reg pattern) 255)) (1 (logand (reg pattern) #xFFFF)) (t (reg pattern)))))
(definsn blit-pixel source-8 "00000001 ----- 1 00" (:doc "a byte of the source")
  (set-reg value (reg dram (logand (reg src) #x1FFFFF))))
(definsn blit-pixel source-16 "00000001 ----- 1 01" (:doc "two bytes of it")
  (let* ((a (logand (reg src) #x1FFFFE))) (set-reg value (blit-half a))))
(definsn blit-pixel source-32 "00000001 ----- 1 10" (:doc "four")
  (let* ((a (logand (reg src) #x1FFFFC))) (set-reg value (logior (ash (blit-half a) 16) (blit-half (+ a 2))))))
(definsn blit-pixel store-8 "00000010 ----- - 00" (:doc "a byte into the target")
  (set-reg dram (logand (reg dst) #x1FFFFF) (logand (reg value) 255)))
(definsn blit-pixel store-16 "00000010 ----- - 01" (:doc "two bytes")
  (let* ((a (logand (reg dst) #x1FFFFE)))
    (set-reg dram a (logand (ash (reg value) -8) 255)) (set-reg dram (+ a 1) (logand (reg value) 255))))
(definsn blit-pixel store-32 "00000010 ----- - 10" (:doc "four")
  (let* ((a (logand (reg dst) #x1FFFFC)) (v (reg value)))
    (set-reg dram a (logand (ash v -24) 255)) (set-reg dram (+ a 1) (logand (ash v -16) 255))
    (set-reg dram (+ a 2) (logand (ash v -8) 255)) (set-reg dram (+ a 3) (logand v 255))))
(definsn blit-pixel next "00000011 ----- - --" (:doc "both pointers a pixel to the right")
  (set-reg x1 (wrap 32 (+ (reg x1) 1))) (set-reg x2 (wrap 32 (+ (reg x2) 1))))

(define-executor blit-pixel-step blit-pixel)
