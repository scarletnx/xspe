;;;; pixel.lisp - a pixel of a standard VGA's picture as a program of instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; What is drawn is [QEMU-PC]'s (hw/display/vga.c vga_draw_text, vga_draw_graphic and vga-helpers.h, read for facts);
;;;; the machine's side (src/dev/video/vga/draw.lisp) reads the registers and says each line's. A line is of one kind:
;;;;   +BLANK+                       black
;;;;   +TEXT8+ +TEXT9+ +TEXT16+      character cells 8, 9 or 16 dots wide (16: each of 8 twice), the character and
;;;;                                 attribute in the two low bytes of a word of memory, the glyph's line in another byte
;;;;   +PLANAR16+ +PLANAR4+          four planes in a word, 4 bits a dot from all four; or 2 bits a dot from planes 0
;;;;                                 and 2, then 1 and 3, and their high bits from the pair
;;;;   +C256+                        a byte a dot through the DAC, each dot twice
;;;;   +VBE8+ ... +VBE32+            8 (the DAC), 15 (5:5:5), 16 (5:6:5), 24 and 32 bits a dot, little-endian
;;;; A kind's dots may each stand twice (the DOUBLE program of the first step).
;;;;
;;;; The memory is the video memory in words of 32 bits, little-endian; VMASK is its size less 1 and a byte's address is
;;;; taken with it. DAC is the DAC's 256 colours and ATT the 16 that a 16-colour index names through the Attribute
;;;; Controller, both #xRRGGBB.
;;;;
;;;; An instruction's word is its step's number above its number in the step: in step 0 whether the dots are doubled,
;;;; after it the line's kind. From the same bodies come the processor's code (SCREEN-STEP) and a graphics chip's graph
;;;; (DEFINE-PIXEL-NODES).

(in-package :isa.vga)

(defconstant +screen-width+ 2560 "the most dots a line")
(defconstant +screen-height+ 1600 "and lines")
(defconstant +screen-steps+ 4 "the instructions of a line's program")
(defconstant +memory-words+ #x400000 "16 MiB")

(defconstant +blank+ 0)
(defconstant +text8+ 1)
(defconstant +text9+ 2)
(defconstant +text16+ 3)
(defconstant +planar16+ 4)
(defconstant +planar4+ 5)
(defconstant +c256+ 6)
(defconstant +vbe8+ 7)
(defconstant +vbe15+ 8)
(defconstant +vbe16+ 9)
(defconstant +vbe24+ 10)
(defconstant +vbe32+ 11)

(defstruct (screen (:conc-name screen-))
  (memory (make-array 4194304 :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array (unsigned-byte 32) (4194304)))
  (dac (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array (unsigned-byte 32) (256)))
  (att (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array (unsigned-byte 32) (16)))
  (x 0 :type u32) (y 0 :type u32) (addr 0 :type u32) (row 0 :type u32) (font0 0 :type u32) (font1 0 :type u32)
  (cursor 0 :type u32) (flags 0 :type u32) (planes 0 :type u32) (vmask 0 :type u32)
  (dot 0 :type u32) (col 0 :type u32) (at 0 :type u32) (data 0 :type u32) (rgb 0 :type u32))

(defregs screen
  (memory :count 4194304 :width 32 :doc "the video memory")
  (dac :count 256 :width 24 :storage 32 :doc "the DAC's colours, #xRRGGBB")
  (att :count 16 :width 24 :storage 32 :doc "the 16 colours of a 16-colour index")
  (x :width 12 :storage 32) (y :width 11 :storage 32 :doc "the picture's line: the line's registers say what it shows")
  (addr :width 32 :doc "where the line's bytes begin")
  (row :width 5 :storage 32 :doc "the line's number in its character cell")
  (font0 :width 32 :doc "where the character map of attribute bit 3 clear begins") (font1 :width 32 :doc "and set")
  (cursor :width 32 :doc "the address of the cell that the cursor is on in this line, #xFFFFFFFF for none")
  (flags :width 2 :storage 32 :doc "bit 0: the attribute's bit 7 blinks and names no background; bit 1: the ninth dot of B0h-DFh")
  (planes :width 32 :doc "the planes that are enabled, a byte each")
  (vmask :width 32 :doc "the memory's size less 1")
  (dot :width 12 :storage 32) (col :width 5 :storage 32 :doc "the dot's number in its cell")
  (at :width 32 :doc "the address of the cell or of the dot") (data :width 32) (rgb :width 24 :storage 32))

(defisa screen :width 8 :word 8 :endian :big :state screen
  :doc "a pixel of a standard VGA's picture: a step's number, then whether dots are doubled or the line's kind")

;;; a word of memory and the next one, by a byte's address
(defmacro word (a) `(reg memory (logand (ash (logand ,a (reg vmask)) -2) #x3FFFFF)))
(defmacro next-word (a) `(reg memory (logand (ash (logand (logand (+ ,a 4) #xFFFFFFFF) (reg vmask)) -2) #x3FFFFF)))
(defmacro byte-at (a) "the byte at A" `(logand (ash (word ,a) (- (ash (logand ,a 3) 3))) #xFF))

(definsn screen dot-plain "0000 0000" (:doc "a dot of memory a dot") (set-reg dot (reg x)))
(definsn screen dot-double "0000 0001" (:doc "each twice") (set-reg dot (ash (reg x) -1)))

;; step 1: the cell or the bytes
(defmacro cell (cx width) "the cell of the dot: its address and the dot's place in it"
  `(let ((cx ,cx))
     (set-reg col (logand (- (reg dot) (* cx ,width)) 31))
     (set-reg at (logand (+ (reg addr) (ash cx 2)) #xFFFFFFFF))
     (set-reg data (word (logand (+ (reg addr) (ash cx 2)) #xFFFFFFFF)))))
(definsn screen cell-blank "0001 0000" (:doc "nothing is read") (set-reg data 0))
(definsn screen cell-text8 "0001 0001" (:doc "8 dots a cell") (cell (ash (reg dot) -3) 8))
(definsn screen cell-text9 "0001 0010" (:doc "9: the cell is DOT / 9, by a multiplication that is exact below 4096")
  (cell (ash (* (reg dot) 7282) -16) 9))
(definsn screen cell-text16 "0001 0011" (:doc "16") (cell (ash (reg dot) -4) 16))

(defmacro fetch (address) "the bytes from ADDRESS on, the lowest first: what the address's word has of them"
  `(let ((a (logand ,address #xFFFFFFFF)))
     (set-reg at a)
     (set-reg data (ash (word a) (- (ash (logand a 3) 3))))))
;; four planes in a word of the first 256 KiB
(defmacro four () "the word of planes that has the dot"
  `(let ((a (logand (+ (reg addr) (ash (ash (reg dot) -3) 2)) #x3FFFC)))
     (set-reg col (logand (reg dot) 7))
     (set-reg data (logand (word a) (reg planes)))))
(definsn screen fetch-planar16 "0001 0100" (:doc "8 dots a word") (four))
(definsn screen fetch-planar4 "0001 0101" (:doc "8 dots a word") (four))
(definsn screen fetch-c256 "0001 0110" (:doc "a byte for two dots") (fetch (+ (reg addr) (ash (reg dot) -1))))
(definsn screen fetch-vbe8 "0001 0111" (:doc "a byte") (fetch (+ (reg addr) (reg dot))))
(definsn screen fetch-vbe15 "0001 1000" (:doc "2 bytes") (fetch (+ (reg addr) (* (reg dot) 2))))
(definsn screen fetch-vbe16 "0001 1001" (:doc "2 bytes") (fetch (+ (reg addr) (* (reg dot) 2))))
(definsn screen fetch-vbe24 "0001 1010" (:doc "3 bytes") (fetch (+ (reg addr) (* (reg dot) 3))))
(definsn screen fetch-vbe32 "0001 1011" (:doc "4 bytes") (fetch (+ (reg addr) (* (reg dot) 4))))

;; step 2: the glyph's byte, the dot's index, or the bytes that the next word has
(defmacro glyph () "the character's line of the map that its attribute names; the character and attribute stay below it"
  `(let ((a (logand (+ (if (logbitp 11 (reg data)) (reg font1) (reg font0)) (* 128 (logand (reg data) #xFF)) (* 4 (reg row)))
                    #xFFFFFFFF)))
     (set-reg data (logior (logand (reg data) #xFFFF) (ash (byte-at a) 16)))))
(definsn screen glyph-blank "0010 0000" (:doc "nothing") (set-reg data (reg data)))
(definsn screen glyph-text8 "0010 0001" (:doc "the glyph's byte") (glyph))
(definsn screen glyph-text9 "0010 0010" (:doc "the glyph's byte") (glyph))
(definsn screen glyph-text16 "0010 0011" (:doc "the glyph's byte") (glyph))
(definsn screen index-planar16 "0010 0100" (:doc "bit 7 - COL of each plane")
  (let ((v (ash (reg data) (- (logxor (reg col) 7)))))
    (set-reg data (logior (logand v 1) (logand (ash v -7) 2) (logand (ash v -14) 4) (logand (ash v -21) 8)))))
(definsn screen index-planar4 "0010 0101" (:doc "2 bits of planes 0 and 2, or 1 and 3 from the fourth dot on")
  (let ((v (ash (reg data) (- (+ (ash (logand (reg col) 4) 1) (logxor (ash (logand (reg col) 3) 1) 6))))))
    (set-reg data (logior (logand v 3) (logand (ash v -14) #xC)))))
(defmacro join () "the bytes from the next word on, above the ones of this word"
  `(set-reg data (logior (reg data) (logand (ash (ash (next-word (reg at)) 1) (logxor (ash (logand (reg at) 3) 3) 31)) #xFFFFFFFF))))
(definsn screen join-c256 "0010 0110" (:doc "one byte, in one word") (set-reg data (reg data)))
(definsn screen join-vbe8 "0010 0111" (:doc "one byte") (set-reg data (reg data)))
(definsn screen join-vbe15 "0010 1000" (:doc "2 bytes may go on in the next word") (join))
(definsn screen join-vbe16 "0010 1001" (:doc "2 bytes too") (join))
(definsn screen join-vbe24 "0010 1010" (:doc "3") (join))
(definsn screen join-vbe32 "0010 1011" (:doc "4") (join))

;; step 3: the colour
(defmacro glyph-colour (bit) "the foreground where BIT of the glyph's byte is set or the cursor is, else the background"
  `(let ((attr (logand (ash (reg data) -8) #xFF)))
     (set-reg rgb (if (> (+ (reg at) 2) (+ (reg vmask) 1))
                      0
                      (if (or (= (reg at) (reg cursor)) (= ,bit 1))
                          (reg att (logand attr 15))
                          (reg att (logand (ash attr -4) (if (logbitp 0 (reg flags)) 7 15))))))))
(defmacro glyph-bit (n) "bit N of the glyph's byte, 0 the leftmost dot" `(logand (ash (reg data) (- (+ 16 (logxor ,n 7)))) 1))
(definsn screen colour-blank "0011 0000" (:doc "black") (set-reg rgb 0))
(definsn screen colour-text8 "0011 0001" (:doc "8 dots a cell") (glyph-colour (glyph-bit (logand (reg col) 7))))
(definsn screen colour-text9 "0011 0010" (:doc "the ninth is the background's, or the eighth again for B0h-DFh")
  (glyph-colour (if (< (reg col) 8)
                    (glyph-bit (logand (reg col) 7))
                    (let ((c (logand (reg data) #xFF)))
                      (if (and (>= c #xB0) (<= c #xDF) (logbitp 1 (reg flags))) (logand (ash (reg data) -16) 1) 0)))))
(definsn screen colour-text16 "0011 0011" (:doc "each bit twice") (glyph-colour (glyph-bit (logand (ash (reg col) -1) 7))))
(definsn screen colour-planar16 "0011 0100" (:doc "through the Attribute Controller") (set-reg rgb (reg att (logand (reg data) 15))))
(definsn screen colour-planar4 "0011 0101" (:doc "through it too") (set-reg rgb (reg att (logand (reg data) 15))))
(definsn screen colour-c256 "0011 0110" (:doc "the DAC") (set-reg rgb (reg dac (logand (reg data) #xFF))))
(definsn screen colour-vbe8 "0011 0111" (:doc "the DAC") (set-reg rgb (reg dac (logand (reg data) #xFF))))
(definsn screen colour-vbe15 "0011 1000" (:doc "xRRRRRGGGGGBBBBB")
  (set-reg rgb (logior (ash (logand (ash (reg data) -7) #xF8) 16) (ash (logand (ash (reg data) -2) #xF8) 8)
                       (logand (ash (reg data) 3) #xF8))))
(definsn screen colour-vbe16 "0011 1001" (:doc "RRRRRGGGGGGBBBBB")
  (set-reg rgb (logior (ash (logand (ash (reg data) -8) #xF8) 16) (ash (logand (ash (reg data) -3) #xFC) 8)
                       (logand (ash (reg data) 3) #xF8))))
(definsn screen colour-vbe24 "0011 1010" (:doc "B, G, R") (set-reg rgb (logand (reg data) #xFFFFFF)))
(definsn screen colour-vbe32 "0011 1011" (:doc "B, G, R, x") (set-reg rgb (logand (reg data) #xFFFFFF)))

(defun screen-insn (k kind double)
  "instruction K of the program of a line of KIND, its dots DOUBLE (1) or not"
  (declare (type u32 k kind double))
  (if (= k 0) double (logior (ash k 4) kind)))

(defun screen-illegal (cpu insn)
  (declare (type screen cpu) (type (unsigned-byte 8) insn) (ignore cpu))
  (host-write-string "vga: no instruction of a pixel has the word ") (host-write-hex insn 2) (host-newline)
  nil)
(define-executor screen-step screen :illegal screen-illegal)
