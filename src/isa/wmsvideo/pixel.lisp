;;;; pixel.lisp - a pixel of the Williams 6809 board's picture as a program of instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; 304 x 256 dots from video RAM, two to a byte, the left one in the upper four bits. The bytes lie by columns: the
;;;; byte of dot X, Y is at (X / 2) * 256 + Y. A dot's four bits are a number in the 16 bytes of palette RAM, each a
;;;; colour of 3 bits of red, 3 of green and 2 of blue, red the lowest, which the converter widens by their own upper bits.
;;;;
;;;; An instruction's word is its step's number. From the same bodies come the processor's code (SCREEN-STEP) and a
;;;; graphics chip's graph (DEFINE-PIXEL-NODES).

(in-package :isa.wmsvideo)

(defconstant +screen-steps+ 3 "the instructions of a picture's program")
(defconstant +memory-bytes+ 65536 "what a column and a line reach")

(defstruct (screen (:conc-name screen-))
  (memory (make-array 65536 :element-type '(unsigned-byte 8) :initial-element 0) :type (simple-array (unsigned-byte 8) (65536)))
  (palette (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0) :type (simple-array (unsigned-byte 8) (16)))
  (x 0 :type u32) (y 0 :type u32) (data 0 :type u32) (colour 0 :type u32) (rgb 0 :type u32))

(defregs screen
  (memory :count 65536 :width 8 :doc "video RAM, by columns")
  (palette :count 16 :width 8 :doc "palette RAM, BBGGGRRR")
  (x :width 9 :storage 32) (y :width 8 :storage 32)
  (data :width 8 :storage 32 :doc "the dot's byte") (colour :width 8 :storage 32 :doc "the dot's palette byte")
  (rgb :width 24 :storage 32))

(defisa screen :width 8 :word 8 :endian :big :state screen
  :doc "a pixel of the Williams board's picture: a step")

(definsn screen fetch "00000000" (:doc "the byte of the column and the line")
  (set-reg data (reg memory (logand (+ (ash (ash (reg x) -1) 8) (logand (reg y) 255)) #xFFFF))))
(definsn screen pick "00000001" (:doc "the upper four bits are the left dot's")
  (set-reg colour (reg palette (logand (ash (reg data) (- (ash (logxor (logand (reg x) 1) 1) 2))) 15))))

(defmacro wide3 (v) `(logior (ash ,v 5) (ash ,v 2) (ash ,v -1)))
(defmacro colour-of (c)
  `(logior (ash (wide3 (logand ,c 7)) 16) (ash (wide3 (logand (ash ,c -3) 7)) 8) (* (logand (ash ,c -6) 3) #x55)))
(definsn screen expand "00000010" (:doc "3, 3 and 2 bits to 8 each")
  (let ((c (reg colour))) (set-reg rgb (colour-of c))))

(defun rgb332 (c)
  "a palette byte's colour, #xRRGGBB"
  (declare (type u32 c))
  (colour-of c))

(defun screen-insn (k)
  "instruction K of a picture's program"
  (declare (type u32 k))
  k)

(defun screen-illegal (cpu insn)
  (declare (type screen cpu) (type (unsigned-byte 8) insn) (ignore cpu))
  (host-write-string "wmsvideo: no instruction of a pixel has the word ") (host-write-hex insn 2) (host-newline)
  nil)
(define-executor screen-step screen :illegal screen-illegal)
