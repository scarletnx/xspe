;;;; pixel.lisp - a pixel of the Atari ST's picture as a program of instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; 640 x 400 dots. The memory is the frame from the video base on: 16384 words of 16 bits. Three modes: low (320 x 200,
;;;; four planes of words side by side, every dot and line twice), medium (640 x 200, two planes, every line twice) and
;;;; high (640 x 400, one plane, black and white, turned over by bit 0 of the first colour; mode 3 is it too). A
;;;; program reads a plane's bit at a time into the pen's number, most significant dot in bit 15, and then makes the
;;;; colour: the pen's 9 bits (0RRR 0GGG 0BBB), each part spread to 8.
;;;;
;;;; An instruction's word is its step's number above the mode. From the same bodies come the processor's code
;;;; (SCREEN-STEP) and a graphics chip's graph (DEFINE-PIXEL-NODES).

(in-package :isa.stshift)

(defconstant +screen-width+ 640)
(defconstant +screen-height+ 400)
(defconstant +screen-steps+ 5 "the instructions of a picture's program")
(defconstant +window-words+ 16384 "the words from the video base on that a picture can read")

(defstruct (screen (:conc-name screen-))
  (memory (make-array 16384 :element-type '(unsigned-byte 16) :initial-element 0) :type (simple-array (unsigned-byte 16) (16384)))
  (palette (make-array 16 :element-type '(unsigned-byte 16) :initial-element 0) :type (simple-array (unsigned-byte 16) (16)))
  (x 0 :type u32) (y 0 :type u32) (inverse 0 :type u32) (index 0 :type u32) (rgb 0 :type u32))

(defregs screen
  (memory :count 16384 :width 16 :doc "the frame from the video base on")
  (palette :count 16 :width 16 :doc "the 16 colours, 0RRR0GGG0BBB")
  (x :width 10 :storage 32) (y :width 9 :storage 32) (inverse :width 1 :storage 32 :doc "high mode: bit 0 of colour 0")
  (index :width 4 :storage 32 :doc "the pen") (rgb :width 24 :storage 32))

(defisa screen :width 8 :word 8 :endian :big :state screen
  :doc "a pixel of the Atari ST's picture: a step's number, then the mode")

(defmacro plane (address dot)
  "bit 15 - DOT of the word at ADDRESS of the frame"
  `(logand (ash (logand (ash (reg memory (logand ,address #x3FFF)) (logand ,dot 15)) #xFFFF) -15) 1))

(defmacro low (p)
  `(plane (+ (* (ash (reg y) -1) 80) (* (ash (reg x) -5) 4) ,p) (ash (reg x) -1)))
(defmacro medium (p)
  `(plane (+ (* (ash (reg y) -1) 80) (* (ash (reg x) -4) 2) ,p) (reg x)))

(definsn screen low0 "000000 00" (:doc "low: the pen's bit 0, a word of each group of 4 for 32 dots")
  (set-reg index (low 0)))
(definsn screen low1 "000001 00" (:doc "low: bit 1")
  (set-reg index (logior (reg index) (ash (low 1) 1))))
(definsn screen low2 "000010 00" (:doc "low: bit 2")
  (set-reg index (logior (reg index) (ash (low 2) 2))))
(definsn screen low3 "000011 00" (:doc "low: bit 3")
  (set-reg index (logior (reg index) (ash (low 3) 3))))
(definsn screen med0 "000000 01" (:doc "medium: the pen's bit 0, a word of each pair for 16 dots")
  (set-reg index (medium 0)))
(definsn screen med1 "000001 01" (:doc "medium: bit 1")
  (set-reg index (logior (reg index) (ash (medium 1) 1))))
(definsn screen high "000000 1 -" (:doc "high: the line's one plane, 40 words")
  (set-reg index (plane (+ (* (reg y) 40) (ash (reg x) -4)) (reg x))))

(defmacro spread (c)
  "3 bits of a colour part to 8"
  `(logior (ash ,c 5) (ash ,c 2) (ash ,c -1)))

(definsn screen colour4 "000100 00" (:doc "low: the pen's colour")
  (let ((e (reg palette (reg index))))
    (set-reg rgb (logior (ash (spread (logand (ash e -8) 7)) 16) (ash (spread (logand (ash e -4) 7)) 8) (spread (logand e 7))))))
(definsn screen colour2 "000010 01" (:doc "medium: the pen's colour")
  (let ((e (reg palette (reg index))))
    (set-reg rgb (logior (ash (spread (logand (ash e -8) 7)) 16) (ash (spread (logand (ash e -4) 7)) 8) (spread (logand e 7))))))
(definsn screen colour1 "000001 1 -" (:doc "high: white when the dot's bit equals the inversion")
  (set-reg rgb (if (= (reg index) (reg inverse)) #xFFFFFF 0)))

(defun screen-planes (mode)
  (declare (type u32 mode))
  (cond ((= mode 0) 4) ((= mode 1) 2) (t 1)))

(defun screen-insn (k mode)
  "instruction K of the program of a line of MODE: a bit of each plane, then the colour, which stands to the end"
  (declare (type u32 k mode))
  (let ((planes (screen-planes mode)))
    (declare (type u32 planes))
    (logior (ash (if (< k planes) k planes) 2) (logand mode 3))))

(defun screen-first (y mode)
  "the first word that line Y of MODE reads"
  (declare (type u32 y mode))
  (if (< mode 2) (* (ash y -1) 80) (* y 40)))

(defun screen-words (mode)
  (declare (type u32 mode))
  (if (< mode 2) 80 40))

(defun screen-illegal (cpu insn)
  (declare (type screen cpu) (type (unsigned-byte 8) insn) (ignore cpu))
  (host-write-string "stshift: no instruction of a pixel has the word ") (host-write-hex insn 2) (host-newline)
  nil)
(define-executor screen-step screen :illegal screen-illegal)
