;;;; pixel.lisp - a pixel of the Amiga's bitplanes as a program of instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; 320 x 256 dots of low resolution. The memory is what the bitplanes' DMA fetched for each line: 256 bytes a line, 40 of
;;;; them a plane, five planes, the planes that are off all zero. A dot's bit of plane P, most significant in bit 7, is bit
;;;; P of its number among the 32 colours, and a colour's 4 bits of red, green and blue are spread to 8.
;;;;
;;;; An instruction's word is its step's number. From the same bodies come the processor's code (SCREEN-STEP) and a
;;;; graphics chip's graph (DEFINE-PIXEL-NODES).

(in-package :isa.denise)

(defconstant +screen-width+ 320)
(defconstant +screen-height+ 256)
(defconstant +planes+ 5)
(defconstant +plane-bytes+ 40 "a plane's bytes of a line")
(defconstant +line-bytes+ 256 "a line's place in the memory")
(defconstant +screen-steps+ 6 "the instructions of a picture's program")

(defstruct (screen (:conc-name screen-))
  (memory (make-array 65536 :element-type '(unsigned-byte 8) :initial-element 0) :type (simple-array (unsigned-byte 8) (65536)))
  (palette (make-array 32 :element-type '(unsigned-byte 16) :initial-element 0) :type (simple-array (unsigned-byte 16) (32)))
  (x 0 :type u32) (y 0 :type u32) (index 0 :type u32) (rgb 0 :type u32))

(defregs screen
  (memory :count 65536 :width 8 :doc "a line's fetched bytes at 256 times its number, a plane's at 40 times its own")
  (palette :count 32 :width 16 :doc "the 32 colours, 4 bits of red, green and blue")
  (x :width 9 :storage 32) (y :width 8 :storage 32) (index :width 5 :storage 32 :doc "the colour's number")
  (rgb :width 24 :storage 32))

(defisa screen :width 8 :word 8 :endian :big :state screen
  :doc "a pixel of the Amiga's bitplanes: a step's number")

(defmacro plane (p)
  "the dot's bit of plane P"
  `(logand (ash (logand (ash (reg memory (+ (ash (reg y) 8) (* ,p 40) (ash (reg x) -3))) (logand (reg x) 7)) #xFF) -7) 1))

(definsn screen plane0 "00000000" (:doc "the colour's bit 0")
  (set-reg index (plane 0)))
(definsn screen plane1 "00000001" (:doc "bit 1")
  (set-reg index (logior (reg index) (ash (plane 1) 1))))
(definsn screen plane2 "00000010" (:doc "bit 2")
  (set-reg index (logior (reg index) (ash (plane 2) 2))))
(definsn screen plane3 "00000011" (:doc "bit 3")
  (set-reg index (logior (reg index) (ash (plane 3) 3))))
(definsn screen plane4 "00000100" (:doc "bit 4")
  (set-reg index (logior (reg index) (ash (plane 4) 4))))
(definsn screen colour "00000101" (:doc "the number's colour, each 4 bits spread to 8")
  (let ((c (reg palette (reg index))))
    (set-reg rgb (logior (ash (* (logand (ash c -8) 15) 17) 16) (ash (* (logand (ash c -4) 15) 17) 8) (* (logand c 15) 17)))))

(defun screen-insn (k)
  "instruction K of a line's program"
  (declare (type u32 k))
  k)

(defun screen-illegal (cpu insn)
  (declare (type screen cpu) (type (unsigned-byte 8) insn) (ignore cpu))
  (host-write-string "denise: no instruction of a pixel has the word ") (host-write-hex insn 2) (host-newline)
  nil)
(define-executor screen-step screen :illegal screen-illegal)
