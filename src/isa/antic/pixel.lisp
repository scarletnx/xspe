;;;; pixel.lisp - a pixel of a line of the Atari 800's picture as a program of instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; What a line shows is the display list's to say (the machine walks it): its kind, the address its 40 bytes lie at, the
;;;; scan line of its row of characters and the base of the character set. A line is 320 dots.
;;;;   +BLANK+  the background colour
;;;;   +TEXT+   mode 2: a byte a character, bit 7 inverts it, its 8 glyph bytes at the set's base
;;;;   +FOUR+   modes D and E: 2 bits a dot, each two dots wide, the background and three playfield colours
;;;;   +TWO+    mode F: a bit a dot
;;;; A colour is GTIA's byte, 4 bits of hue and 3 of luminance above a bit that says nothing; hue and luminance 0 is
;;;; black, else each channel is the hue's weight times 32 x luminance + 24, over 128, at most 255.
;;;;
;;;; An instruction's word is its step's number above the line's kind. From the same bodies come the processor's code
;;;; (SCREEN-STEP) and a graphics chip's graph (DEFINE-PIXEL-NODES).

(in-package :isa.antic)

(defconstant +screen-steps+ 4 "the instructions of a line's program")
(defconstant +blank+ 0)
(defconstant +text+ 1)
(defconstant +four+ 2)
(defconstant +two+ 3)

(declaim (type (simple-array u8 (48)) *hue-weights*))
(defparameter *hue-weights*
  (make-array 48 :element-type 'u8 :initial-contents
              '(128 128 128  160 144 48  192 128 32  224 96 32  240 64 64  208 48 128  144 48 192  80 64 240
                48 96 240  32 144 208  32 176 144  48 192 80  80 192 48  128 176 32  160 160 32  192 144 48))
  "red, green and blue of each of the 16 hues, at the most luminance")

(defstruct (screen (:conc-name screen-))
  (memory (make-array 65536 :element-type '(unsigned-byte 8) :initial-element 0) :type (simple-array (unsigned-byte 8) (65536)))
  (hues (make-array 48 :element-type '(unsigned-byte 8) :initial-element 0) :type (simple-array (unsigned-byte 8) (48)))
  (colours (make-array 4 :element-type '(unsigned-byte 8) :initial-element 0) :type (simple-array (unsigned-byte 8) (4)))
  (x 0 :type u32) (y 0 :type u32) (kind 0 :type u32) (scan 0 :type u32) (row 0 :type u32) (glyphs 0 :type u32)
  (data 0 :type u32) (bits 0 :type u32) (colour 0 :type u32) (rgb 0 :type u32))

(defregs screen
  (memory :count 65536 :width 8 :doc "the 6502's memory")
  (hues :count 48 :width 8 :doc "the hues' weights")
  (colours :count 4 :width 8 :doc "COLBK and COLPF0 to COLPF2")
  (x :width 9 :storage 32) (y :width 9 :storage 32 :doc "the picture's line: no instruction reads it, the list says what it shows")
  (kind :width 2 :storage 32) (scan :width 16 :storage 32 :doc "the line's first byte")
  (row :width 3 :storage 32) (glyphs :width 16 :storage 32 :doc "the character set's base")
  (data :width 8 :storage 32 :doc "the byte of the dot's eight") (bits :width 8 :storage 32 :doc "a character's glyph byte")
  (colour :width 8 :storage 32) (rgb :width 24 :storage 32))

(defisa screen :width 8 :word 8 :endian :big :state screen
  :doc "a pixel of a line of the Atari 800's picture: a step's number, then the line's kind")

(defmacro byte-at (a) `(reg memory (logand ,a #xFFFF)))
(defmacro of-scan () "the byte of the dot's column" `(byte-at (+ (reg scan) (ash (reg x) -3))))

(definsn screen fetch-blank "000000 00" (:doc "nothing is read") (set-reg data 0))
(definsn screen fetch-text "000000 01" (:doc "the character") (set-reg data (of-scan)))
(definsn screen fetch-four "000000 10" (:doc "four dots' pairs of bits") (set-reg data (of-scan)))
(definsn screen fetch-two "000000 11" (:doc "eight dots' bits") (set-reg data (of-scan)))
(definsn screen glyph-blank "000001 00" (:doc "no glyph") (set-reg bits 0))
(definsn screen glyph-text "000001 01" (:doc "the glyph's byte of this scan line, inverted by bit 7 of the character")
  (set-reg bits (logxor (byte-at (+ (reg glyphs) (* (logand (reg data) 127) 8) (reg row))) (* (ash (reg data) -7) 255))))
(definsn screen glyph-four "000001 10" (:doc "no glyph") (set-reg bits (reg data)))
(definsn screen glyph-two "000001 11" (:doc "no glyph") (set-reg bits (reg data)))

(defmacro dot () "the dot's bit of the byte, the leftmost in bit 7"
  `(logand (ash (reg bits) (- (logxor (logand (reg x) 7) 7))) 1))
(defmacro colour-is (i) `(set-reg colour (reg colours (logand ,i 3))))
(definsn screen pick-blank "000010 00" (:doc "the background") (colour-is 0))
(definsn screen pick-text "000010 01" (:doc "COLPF1 where the glyph has a bit, else COLPF2") (colour-is (- 3 (dot))))
(definsn screen pick-four "000010 10" (:doc "two bits a pair of dots")
  (colour-is (ash (reg bits) (- (logxor (logand (reg x) 6) 6)))))
(definsn screen pick-two "000010 11" (:doc "COLPF1 where the bit is set, else COLPF2") (colour-is (- 3 (dot))))

(defmacro channel (c)
  "channel C of the colour: its hue's weight at its luminance"
  `(let ((v (ash (* (reg hues (logand (+ (* (ash (reg colour) -4) 3) ,c) 63))
                    (+ (* (logand (ash (reg colour) -1) 7) 32) 24))
                 -7)))
     (if (< v 255) v 255)))
(definsn screen convert "000011 00" (:doc "GTIA's colour")
  (set-reg rgb (if (= (logand (reg colour) #xFE) 0) 0 (logior (ash (channel 0) 16) (ash (channel 1) 8) (channel 2)))))

(defun screen-insn (k kind)
  "instruction K of the program of a line of KIND"
  (declare (type u32 k kind))
  (if (= k 3) #x0C (logior (ash k 2) kind)))

(defun screen-illegal (cpu insn)
  (declare (type screen cpu) (type (unsigned-byte 8) insn) (ignore cpu))
  (host-write-string "antic: no instruction of a pixel has the word ") (host-write-hex insn 2) (host-newline)
  nil)
(define-executor screen-step screen :illegal screen-illegal)
