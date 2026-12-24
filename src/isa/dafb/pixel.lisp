;;;; pixel.lisp - a pixel of the Quadra 800's picture as a program of instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; 640 x 480 dots from VRAM, 1, 8, 16 or 32 bits a dot (depths 0 to 3), big-endian, a line STRIDE bytes after the one
;;;; above. 1 bit a dot is black and white (a set bit is black, the leftmost dot in bit 7), 8 bits are a number in the
;;;; RAMDAC's 256 colours, 16 are 5 bits of red, green and blue, and 32 are 8 bits each under one that says nothing. A
;;;; dot whose bytes do not all lie in VRAM reads 0. The memory is VRAM from the display's start on, in words of 32 bits,
;;;; the first byte the highest. A dot may straddle two words, as the start of a line may lie at any byte.
;;;;
;;;; An instruction's word is its step's number above the depth, +OFF+ while the display is disabled. From the same bodies
;;;; come the processor's code (SCREEN-STEP) and a graphics chip's graph (DEFINE-PIXEL-NODES).

(in-package :isa.dafb)

(defconstant +screen-width+ 640)
(defconstant +screen-height+ 480)
(defconstant +screen-steps+ 3 "the instructions of a picture's program")
(defconstant +off+ 4 "the depth while the display is disabled")
(defconstant +memory-words+ 262144 "1 MiB of VRAM")

(defstruct (screen (:conc-name screen-))
  (memory (make-array 262144 :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array (unsigned-byte 32) (262144)))
  (palette (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array (unsigned-byte 32) (256)))
  (x 0 :type u32) (y 0 :type u32) (stride 0 :type u32) (limit 0 :type u32) (data 0 :type u32) (rgb 0 :type u32))

(defregs screen
  (memory :count 262144 :width 32 :doc "VRAM from the display's start on")
  (palette :count 256 :width 24 :storage 32 :doc "the RAMDAC's colours, #xRRGGBB")
  (x :width 10 :storage 32) (y :width 9 :storage 32)
  (stride :width 16 :storage 32 :doc "bytes from a line to the next") (limit :width 21 :storage 32 :doc "VRAM's bytes from the display's start on")
  (data :width 32 :doc "the bytes from the dot's on, the first the highest") (rgb :width 24 :storage 32))

(defisa screen :width 8 :word 8 :endian :big :state screen
  :doc "a pixel of the Quadra 800's picture: a step's number, then the depth")

(defmacro place (n) "the byte of the dot, N bytes a dot" `(+ (* (reg y) (reg stride)) (* (reg x) ,n)))
(defmacro place1 () "1 bit a dot" `(+ (* (reg y) (reg stride)) (ash (reg x) -3)))
(defmacro word (a) `(reg memory (logand (ash ,a -2) #x3FFFF)))
(defmacro next-word (a) `(reg memory (logand (+ (ash ,a -2) 1) #x3FFFF)))
(defmacro fetch (a) `(set-reg data (logand (ash (word ,a) (* 8 (logand ,a 3))) #xFFFFFFFF)))
(defmacro join (a) "the rest of the dot, from the word after" `(set-reg data (logior (reg data) (ash (ash (next-word ,a) -1) (- (logxor (* 8 (logand ,a 3)) 31))))))

(definsn screen fetch1 "00000 000" (:doc "1 bit: the dot's byte") (fetch (place1)))
(definsn screen fetch8 "00000 001" (:doc "8 bits") (fetch (place 1)))
(definsn screen fetch16 "00000 010" (:doc "16 bits") (fetch (place 2)))
(definsn screen fetch32 "00000 011" (:doc "32 bits") (fetch (place 4)))
(definsn screen fetch-off "00000 100" (:doc "disabled: nothing is read") (set-reg data 0))
(definsn screen join1 "00001 000" (:doc "1 bit: one byte, in one word") (set-reg data (reg data)))
(definsn screen join8 "00001 001" (:doc "8 bits: one byte") (set-reg data (reg data)))
(definsn screen join16 "00001 010" (:doc "16 bits may go on in the next word") (join (place 2)))
(definsn screen join32 "00001 011" (:doc "32 bits too") (join (place 4)))
(definsn screen join-off "00001 100" (:doc "disabled") (set-reg data 0))

(defmacro whole (a n) "the N bytes from A on all lie in VRAM" `(<= (+ ,a ,n) (reg limit)))
(defmacro five (at) "5 bits of the data from AT on, widened by their own upper bits"
  `(let ((v (logand (ash (reg data) (- ,at)) 31))) (logior (ash v 3) (ash v -2))))

(definsn screen colour1 "00010 000" (:doc "a set bit is black")
  (set-reg rgb (if (= (logand (ash (if (whole (place1) 1) (reg data) 0) (- (logxor (logand (reg x) 7) 31))) 1) 1) 0 #xFFFFFF)))
(definsn screen colour8 "00010 001" (:doc "the RAMDAC's colour of the byte")
  (set-reg rgb (reg palette (if (whole (place 1) 1) (ash (reg data) -24) 0))))
(definsn screen colour16 "00010 010" (:doc "0RRRRRGGGGGBBBBB")
  (set-reg rgb (if (whole (place 2) 2) (logior (ash (five 26) 16) (ash (five 21) 8) (five 16)) 0)))
(definsn screen colour32 "00010 011" (:doc "the upper 8 bits say nothing")
  (set-reg rgb (if (whole (place 4) 4) (logand (reg data) #xFFFFFF) 0)))
(definsn screen black "00010 100" (:doc "disabled") (set-reg rgb 0))

(defun screen-insn (k depth)
  "instruction K of the program of a picture of DEPTH, or +OFF+"
  (declare (type u32 k depth))
  (logior (ash k 3) depth))

(defun screen-bytes (depth width)
  "the bytes that a line of WIDTH dots takes"
  (declare (type u32 depth width))
  (case depth (0 (ash width -3)) (1 width) (2 (* 2 width)) (3 (* 4 width)) (t 0)))

(defun screen-illegal (cpu insn)
  (declare (type screen cpu) (type (unsigned-byte 8) insn) (ignore cpu))
  (host-write-string "dafb: no instruction of a pixel has the word ") (host-write-hex insn 2) (host-newline)
  nil)
(define-executor screen-step screen :illegal screen-illegal)
