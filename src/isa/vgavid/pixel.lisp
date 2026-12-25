;;;; pixel.lisp - a pixel of a standard VGA with Bochs VBE extensions as an instruction.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Each scanline carries its VRAM byte offset (ROW) and mode/palette registers,
;;;; executing one instruction selecting the active display mode: blank, text
;;;; (8-, 9-, or 16-dot cells with plane-2 font maps, 9th-dot line-drawing
;;;; repeat, blink, and hardware cursor), 16-colour or 4-colour planar, 256-colour
;;;; doubled-dot chain-4, or Bochs VBE 8/15/16/24/32-bpp linear framebuffer.
;;;;
;;;; From the same instruction bodies come the processor executor (SCREEN-STEP) and
;;;; the GPU compute graph (DEFINE-PIXEL-NODES).

(in-package :isa.vgavid)

(defconstant +screen-steps+ 1 "the instructions of a pixel's program")

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defconstant +mode-blank+   0  "display blanked (Attribute Controller PAS bit 5 clear)")
  (defconstant +mode-text8+   1  "text mode, 8-dot cells")
  (defconstant +mode-text9+   2  "text mode, 9-dot cells (9th dot repeat on B0h-DFh with AR10 bit 2)")
  (defconstant +mode-text16+  3  "text mode, 16-dot doubled cells (SR1 bit 3)")
  (defconstant +mode-planar4+ 4  "16-colour 4-plane graphics (GR5 shift mode 0)")
  (defconstant +mode-planar2+ 5  "4-colour CGA-style 4-plane graphics (GR5 shift mode 1)")
  (defconstant +mode-chain4+  6  "256-colour VGA graphics with doubled dots (GR5 shift mode 2/3)")
  (defconstant +mode-vbe8+    7  "Bochs VBE 8bpp indexed colour through DAC")
  (defconstant +mode-vbe15+   8  "Bochs VBE 15bpp little-endian 0RRRRRGGGGGBBBBB")
  (defconstant +mode-vbe16+   9  "Bochs VBE 16bpp little-endian RRRRRGGGGGGBBBBB")
  (defconstant +mode-vbe24+   10 "Bochs VBE 24bpp B, G, R")
  (defconstant +mode-vbe32+   11 "Bochs VBE 32bpp B, G, R, x"))

(defstruct (screen (:conc-name screen-))
  (vram (make-array 4194304 :element-type '(unsigned-byte 32) :initial-element 0)
        :type (simple-array (unsigned-byte 32) (4194304)))
  (dac (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0)
       :type (simple-array (unsigned-byte 32) (256)))
  (ar (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0)
      :type (simple-array (unsigned-byte 32) (16)))
  (row 0 :type u32) (vmask #xFFFFFF :type u32) (pmask #xFFFFFFFF :type u32)
  (dbl 0 :type u32) (dac8 0 :type u32) (p54s 0 :type u32) (ar14 0 :type u32)
  (line 0 :type u32) (font0 2 :type u32) (font1 2 :type u32)
  (blink 0 :type u32) (dup9 0 :type u32) (cur #x1000000 :type u32) (vsize #x1000000 :type u32)
  (x 0 :type u32) (y 0 :type u32) (rgb 0 :type u32))

(defregs screen
  (vram :count 4194304 :width 32 :doc "up to 16 MiB video memory as little-endian 32-bit words")
  (dac :count 256 :width 24 :storage 32 :doc "256-entry DAC raw RGB: R in 23..16, G in 15..8, B in 7..0")
  (ar :count 16 :width 6 :storage 32 :doc "Attribute Controller 16-entry palette AR0-AR15")
  (row :width 25 :storage 32 :doc "scanline start byte offset in VRAM (clamped at 16 MiB)")
  (vmask :width 24 :storage 32 :doc "VRAM byte wrap mask (vsize - 1, <= #xFFFFFF)")
  (pmask :width 32 :storage 32 :doc "4-plane byte enable mask from AR12 bits 3..0")
  (dbl :width 1 :storage 32 :doc "1 when planar dots are horizontally doubled (SR1 bit 3)")
  (dac8 :width 1 :storage 32 :doc "1 for 8-bit DAC entries (VBE), 0 for 6-bit widened entries")
  (p54s :width 1 :storage 32 :doc "Attribute Controller AR10 bit 7 (P5, P4 select)")
  (ar14 :width 4 :storage 32 :doc "Attribute Controller AR14 colour select bits 3..0")
  (line :width 5 :storage 32 :doc "scanline within the current text character cell (0..31)")
  (font0 :width 18 :storage 32 :doc "plane-2 byte offset of text character map 0")
  (font1 :width 18 :storage 32 :doc "plane-2 byte offset of text character map 1")
  (blink :width 1 :storage 32 :doc "AR10 bit 3: 1 clears background attribute bit 3")
  (dup9 :width 1 :storage 32 :doc "AR10 bit 2: 1 repeats 8th dot into 9th for B0h-DFh")
  (cur :width 25 :storage 32 :doc "active cursor cell byte offset on this scanline, or #x1000000")
  (vsize :width 25 :storage 32 :doc "video memory size in bytes (<= 16 MiB)")
  (x :width 14 :storage 32)
  (y :width 14 :storage 32 :doc "scanline number; no instruction reads it")
  (rgb :width 24 :storage 32))

(defisa screen :width 8 :word 8 :endian :big :state screen
  :doc "a pixel of a standard VGA with Bochs VBE extensions: mode opcode")

(defmacro vram-byte (off)
  "little-endian VRAM byte at masked byte offset OFF (< 16 MiB)"
  `(let ((a ,off))
     (logand (ash (reg vram (ash a -2)) (- (ash (logand a 3) 3))) #xFF)))

(defmacro c6-to-8 (v)
  "widen a 6-bit DAC channel to 8 bits (v << 2 | b0 << 1 | b0)"
  `(let* ((c (logand ,v #x3F))
          (b (logand c 1)))
     (logior (ash c 2) (ash b 1) b)))

(defmacro dac-rgb (idx wide)
  "DAC entry IDX as #x00RRGGBB (8-bit channels when WIDE is 1, else 6-bit widened)"
  `(let* ((raw (reg dac (logand ,idx #xFF)))
          (r0 (logand (ash raw -16) #xFF))
          (g0 (logand (ash raw -8) #xFF))
          (b0 (logand raw #xFF))
          (w ,wide)
          (r (if (= w 0) (c6-to-8 r0) r0))
          (g (if (= w 0) (c6-to-8 g0) g0))
          (b (if (= w 0) (c6-to-8 b0) b0)))
     (logior (ash r 16) (ash g 8) b)))

(defmacro colour16-rgb (idx)
  "16-colour index IDX through AR0-AR15 and AR14 into the 6-bit DAC"
  `(let* ((x (reg ar (logand ,idx 15)))
          (d (if (= (reg p54s) 1)
                 (logior (ash (reg ar14) 4) (logand x #xF))
                 (logior (ash (logand (reg ar14) #xC) 4) (logand x #x3F)))))
     (dac-rgb d 0)))

(defmacro text-body (cx-form col-form bit-form)
  `(let* ((cx ,cx-form)
          (col ,col-form)
          (a (+ (reg row) (ash cx 2)))
          (c (vram-byte (logand a (reg vmask))))
          (attr (vram-byte (logand (+ a 1) (reg vmask))))
          (fbase (if (= (logand (ash attr -3) 1) 0) (reg font0) (reg font1)))
          (font (vram-byte (logand (+ fbase (ash c 7) (ash (reg line) 2)) (reg vmask))))
          (b0 ,bit-form)
          (b1 (if (= a (reg cur)) 1 b0))
          (fg (logand attr 15))
          (bg (if (= (reg blink) 1) (logand (ash attr -4) 7) (logand (ash attr -4) 15)))
          (colour (colour16-rgb (if (= b1 1) fg bg))))
     (set-reg rgb (if (<= (+ a 2) (reg vsize)) colour 0))))

(definsn screen blank "0000 0000" (:doc "blanked display: black")
  (set-reg rgb 0))

(definsn screen text8 "0000 0001" (:doc "text mode, 8-dot character cells")
  (text-body (ash (reg x) -3)
             (logand (reg x) 7)
             (logand (ash font (- (- 7 col))) 1)))

(definsn screen text9 "0000 0010" (:doc "text mode, 9-dot character cells with B0h-DFh 9th-dot repeat")
  (text-body (floor (reg x) 9)
             (mod (reg x) 9)
             (if (< col 8)
                 (logand (ash font (- (- 7 (logand col 7)))) 1)
                 (if (and (>= c #xB0) (<= c #xDF) (= (reg dup9) 1))
                     (logand font 1)
                     0))))

(definsn screen text16 "0000 0011" (:doc "text mode, 16-dot horizontally doubled character cells")
  (text-body (ash (reg x) -4)
             (logand (reg x) 15)
             (logand (ash font (- (- 7 (ash col -1)))) 1)))

(definsn screen planar4 "0000 0100" (:doc "16-colour 4-plane graphics")
  (let* ((px (ash (reg x) (- (reg dbl))))
         (a (logand (+ (reg row) (ash (ash px -3) 2)) #x3FFFC))
         (d (logand (reg vram (ash a -2)) (reg pmask)))
         (s (- 7 (logand px 7)))
         (i (logior (logand (ash d (- s)) 1)
                    (ash (logand (ash d (- (+ 8 s))) 1) 1)
                    (ash (logand (ash d (- (+ 16 s))) 1) 2)
                    (ash (logand (ash d (- (+ 24 s))) 1) 3))))
    (set-reg rgb (colour16-rgb i))))

(definsn screen planar2 "0000 0101" (:doc "4-colour CGA-style 4-plane graphics")
  (let* ((px (ash (reg x) (- (reg dbl))))
         (a (logand (+ (reg row) (ash (ash px -3) 2)) #x3FFFC))
         (d (logand (reg vram (ash a -2)) (reg pmask)))
         (k (logand px 7))
         (lo (if (< k 4) 0 1))
         (s (- 6 (ash (logand k 3) 1)))
         (sh0 (+ (ash lo 3) s))
         (sh1 (+ (ash (+ lo 2) 3) s))
         (i (logior (logand (ash d (- sh0)) 3)
                    (ash (logand (ash d (- sh1)) 3) 2))))
    (set-reg rgb (colour16-rgb i))))

(definsn screen chain4 "0000 0110" (:doc "256-colour VGA graphics with doubled dots")
  (let ((a (logand (+ (reg row) (ash (reg x) -1)) (reg vmask))))
    (set-reg rgb (dac-rgb (vram-byte a) (reg dac8)))))

(definsn screen vbe8 "0000 0111" (:doc "Bochs VBE 8bpp indexed colour through DAC")
  (let ((a (logand (+ (reg row) (reg x)) (reg vmask))))
    (set-reg rgb (dac-rgb (vram-byte a) (reg dac8)))))

(definsn screen vbe15 "0000 1000" (:doc "Bochs VBE 15bpp little-endian 0RRRRRGGGGGBBBBB")
  (let* ((b0 (+ (reg row) (ash (reg x) 1)))
         (p (logior (vram-byte (logand b0 (reg vmask)))
                    (ash (vram-byte (logand (+ b0 1) (reg vmask))) 8)))
         (r (logand (ash p -7) #xF8))
         (g (logand (ash p -2) #xF8))
         (b (logand (ash p 3) #xF8)))
    (set-reg rgb (logior (ash r 16) (ash g 8) b))))

(definsn screen vbe16 "0000 1001" (:doc "Bochs VBE 16bpp little-endian RRRRRGGGGGGBBBBB")
  (let* ((b0 (+ (reg row) (ash (reg x) 1)))
         (p (logior (vram-byte (logand b0 (reg vmask)))
                    (ash (vram-byte (logand (+ b0 1) (reg vmask))) 8)))
         (r (logand (ash p -8) #xF8))
         (g (logand (ash p -3) #xFC))
         (b (logand (ash p 3) #xF8)))
    (set-reg rgb (logior (ash r 16) (ash g 8) b))))

(definsn screen vbe24 "0000 1010" (:doc "Bochs VBE 24bpp B, G, R")
  (let* ((b0 (+ (reg row) (* (reg x) 3)))
         (b (vram-byte (logand b0 (reg vmask))))
         (g (vram-byte (logand (+ b0 1) (reg vmask))))
         (r (vram-byte (logand (+ b0 2) (reg vmask)))))
    (set-reg rgb (logior (ash r 16) (ash g 8) b))))

(definsn screen vbe32 "0000 1011" (:doc "Bochs VBE 32bpp B, G, R, x")
  (let* ((b0 (+ (reg row) (ash (reg x) 2)))
         (b (vram-byte (logand b0 (reg vmask))))
         (g (vram-byte (logand (+ b0 1) (reg vmask))))
         (r (vram-byte (logand (+ b0 2) (reg vmask)))))
    (set-reg rgb (logior (ash r 16) (ash g 8) b))))

(defun screen-illegal (cpu insn)
  (declare (type screen cpu) (type (unsigned-byte 8) insn) (ignore cpu))
  (host-write-string "vgavid: no instruction of a pixel has the word ")
  (host-write-hex insn 2) (host-newline)
  nil)

(define-executor screen-step screen :illegal screen-illegal)
