;;;; pixel.lisp - a pixel of a line of the 3DO's picture as a program of instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; What a line shows is the display list's to say (the machine walks it). A line is 320 dots.
;;;;   +BLACK+   black: the display is off
;;;;   +FILL+    the background colour, as it stands
;;;;   +LINEAR+  16 bits a dot from the line's address, little-endian
;;;;   +TOP+     LRFORM, two lines in one: 32 bits a dot, the upper line in the lower 16
;;;;   +BOTTOM+  and the lower line in the upper 16
;;;; A dot is 0RRRRRGGGGGBBBBB, each channel through its own column of the 32 entries of the colour table. The memory is
;;;; DRAM and, from 2 MiB on, VRAM; a dot past 3 MiB reads 0, which goes through the table as any other.
;;;;
;;;; An instruction's word is its step's number above the line's kind. From the same bodies come the processor's code
;;;; (SCREEN-STEP) and a graphics chip's graph (DEFINE-PIXEL-NODES).

(in-package :isa.vdl)

(defconstant +screen-steps+ 2 "the instructions of a line's program")
(defconstant +black+ 0)
(defconstant +fill+ 1)
(defconstant +linear+ 2)
(defconstant +top+ 3)
(defconstant +bottom+ 4)
(defconstant +memory-bytes+ #x300000 "DRAM and VRAM")

(defstruct (screen (:conc-name screen-))
  (memory (make-array 1048576 :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array (unsigned-byte 32) (1048576)))
  (clut (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array (unsigned-byte 32) (32)))
  (x 0 :type u32) (y 0 :type u32) (kind 0 :type u32) (addr 0 :type u32) (bg 0 :type u32) (data 0 :type u32) (rgb 0 :type u32))

(defregs screen
  (memory :count 1048576 :width 32 :doc "DRAM, then VRAM; the last quarter is nothing")
  (clut :count 32 :width 24 :storage 32 :doc "the colour table, #xRRGGBB")
  (x :width 9 :storage 32) (y :width 9 :storage 32 :doc "the picture's line: no instruction reads it, the list says what it shows")
  (kind :width 3 :storage 32) (addr :width 32 :doc "the line's first byte")
  (bg :width 24 :storage 32) (data :width 16 :storage 32 :doc "the dot") (rgb :width 24 :storage 32))

(defisa screen :width 8 :word 8 :endian :big :state screen
  :doc "a pixel of a line of the 3DO's picture: a step's number, then the line's kind")

(defmacro at (n) "the byte of the dot, N bytes a dot" `(logand (+ (reg addr) (* (reg x) ,n)) #xFFFFFFFF))
(defmacro word-at (a) `(reg memory (logand (ash ,a -2) #xFFFFF)))
(defmacro long-dot (shift)
  `(let ((a (logand (at 4) #xFFFFFFFC)))
     (set-reg data (logand (ash (if (< a +memory-bytes+) (word-at a) 0) ,shift) #xFFFF))))

(definsn screen fetch-black "00000 000" (:doc "nothing is read") (set-reg data 0))
(definsn screen fetch-fill "00000 001" (:doc "nothing is read") (set-reg data 0))
(definsn screen fetch-linear "00000 010" (:doc "a halfword, at an even byte")
  (let ((a (logand (at 2) #xFFFFFFFE)))
    (set-reg data (logand (ash (if (< a +memory-bytes+) (word-at a) 0) (- (ash (logand a 2) 3))) #xFFFF))))
(definsn screen fetch-top "00000 011" (:doc "the lower half of the dot's word") (long-dot 0))
(definsn screen fetch-bottom "00000 100" (:doc "the upper half") (long-dot -16))

(defmacro entry (at) "the table's entry of the 5 bits of the dot from AT on"
  `(reg clut (logand (ash (reg data) (- ,at)) 31)))
(defmacro through () "the dot through the table"
  `(set-reg rgb (logior (logand (entry 10) #xFF0000) (logand (entry 5) #x00FF00) (logand (entry 0) #x0000FF))))
(definsn screen colour-black "00001 000" (:doc "black") (set-reg rgb 0))
(definsn screen colour-fill "00001 001" (:doc "the background") (set-reg rgb (reg bg)))
(definsn screen colour-linear "00001 010" (:doc "through the table") (through))
(definsn screen colour-top "00001 011" (:doc "through the table") (through))
(definsn screen colour-bottom "00001 100" (:doc "through the table") (through))

(defun screen-insn (k kind)
  "instruction K of the program of a line of KIND"
  (declare (type u32 k kind))
  (logior (ash k 3) kind))

(defun screen-illegal (cpu insn)
  (declare (type screen cpu) (type (unsigned-byte 8) insn) (ignore cpu))
  (host-write-string "vdl: no instruction of a pixel has the word ") (host-write-hex insn 2) (host-newline)
  nil)
(define-executor screen-step screen :illegal screen-illegal)
