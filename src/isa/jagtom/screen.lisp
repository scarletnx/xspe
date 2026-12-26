;;;; screen.lisp - the Jaguar's line buffer to the screen: one pixel, by VMODE ([JAG-SRM], [VJJAG]).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; An instruction's word is VMODE's bits that say what a 16-bit pixel is: MODE (bits 2 and 1) and VARMOD (bit 8). CRY16
;;;; holds two chromas and an intensity (bits 15..12 red, 11..8 green, 7..0 Y), RGB16 holds R5, B5 and G6 from the top
;;;; down. Under VARMOD a CRY16 pixel with bit 0 set is RGB16. A 24-bit pixel (bit 24 of the line buffer's word) is the
;;;; colour itself, whatever the mode. BORD1 and BORD2 colour no pixel yet.

(in-package :isa.jagtom)

(defisa op-screen :width 16 :word 16 :endian :big :state op :doc "a pixel of the line: VMODE's MODE and VARMOD")

(defmacro rgb16-colour (c)
  "R5 (bits 15..11), B5 (10..6) and G6 (5..0) widened to #xRRGGBB"
  `(let ((r5 (logand (ash ,c -11) 31)) (b5 (logand (ash ,c -6) 31)) (g6 (logand ,c 63)))
     (logior (ash (logior (ash r5 3) (ash r5 -2)) 16) (ash (logior (ash g6 2) (ash g6 -4)) 8) (logior (ash b5 3) (ash b5 -2)))))

(defmacro cry16-colour (c)
  "the chromas' red, green and blue of 255, each scaled by the intensity"
  `(let* ((cr (logand (ash ,c -12) 15)) (cg (logand (ash ,c -8) 15)) (y (logand ,c 255))
          (cb (if (> cr cg) cr cg))
          (rc (if (>= cr 8) 255 (* cr 34)))
          (gc (if (>= cg 8) 255 (* cg 34)))
          (bc (if (<= cb 8) 255 (* (- 15 cb) 36))))
     (logior (ash (floor (* rc y) 255) 16) (ash (floor (* gc y) 255) 8) (floor (* bc y) 255))))

(defmacro screen-pixel-of (colour)
  "RGB of the line buffer's word at X: what it holds where it is 24 bits, else COLOUR of the halfword C"
  `(let* ((p (logand (reg x) #x1FF))
          (w (if (< p 320) (reg line p) 0))
          (c (logand w #xFFFF)))
     (set-reg rgb (if (logbitp 24 w) (logand w #xFFFFFF) ,colour))))

(definsn op-screen rgb16 "------- - ----- 1- -" (:doc "MODE 2 and 3: RGB16")
  (screen-pixel-of (rgb16-colour c)))
(definsn op-screen cry16 "------- 0 ----- 00 -" (:doc "MODE 0: CRY16")
  (screen-pixel-of (cry16-colour c)))
(definsn op-screen varmod "------- 1 ----- 00 -" (:doc "MODE 0 with VARMOD: bit 0 of a pixel says which")
  (screen-pixel-of (if (= (logand c 1) 1) (rgb16-colour c) (cry16-colour c))))
(definsn op-screen mode-1 "------- - ----- 01 -" (:doc "MODE 1, a 24-bit mode's number: 16-bit pixels are CRY16")
  (screen-pixel-of (cry16-colour c)))

(define-executor op-screen-step op-screen)

(defun op-screen-insn (vmode)
  "the word of the screen's instruction under VMODE"
  (declare (type u32 vmode))
  (logand vmode #x0106))
