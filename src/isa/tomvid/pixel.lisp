;;;; pixel.lisp - a pixel of the Atari Jaguar Tom 320x240 display as instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Each visible scanline carries VMODE (MODE, VARMOD), BG, the 256-entry 16-bit
;;;; CLUT, 2 MiB DRAM, and up to 64 active Object Processor bitmap spans in OBJS
;;;; (two 32-bit words per slot: W0 = xpos+2048 | iwidth<<12 | pitch<<22 | trans<<25,
;;;; W1 = data phrase index in 2 MiB DRAM). A line's program starts with BG-OFF or
;;;; BG-ON and then applies each active bitmap span (8bpp CLUT, 16bpp CRY16/RGB16,
;;;; or 24bpp direct) in painter's order, terminated by IDLE (0).
;;;;
;;;; From the same instruction bodies come the processor executor (SCREEN-STEP) and
;;;; the GPU compute graph (DEFINE-PIXEL-NODES).

(in-package :isa.tomvid)

(defconstant +screen-width+ 320)
(defconstant +screen-height+ 240)
(defconstant +max-objs+ 64 "maximum active Object Processor bitmap spans per scanline")
(defconstant +screen-steps+ 65 "background instruction plus up to 64 bitmap span instructions")

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defconstant +op-idle+   #x00 "end of line program")
  (defconstant +op-bg-off+ #x01 "VIDEN=0: black background")
  (defconstant +op-bg-on+  #x02 "VIDEN=1: background pixel through VMODE (CRY16/RGB16/VARMOD)")
  (defconstant +op-clut8+  #x40 "8bpp CLUT bitmap span (base opcode, OR with 6-bit slot)")
  (defconstant +op-pix16+  #x80 "16bpp CRY16/RGB16 bitmap span (base opcode, OR with 6-bit slot)")
  (defconstant +op-rgb24+  #xC0 "24bpp/32-bit direct bitmap span (base opcode, OR with 6-bit slot)"))

(defstruct (screen (:conc-name screen-))
  (dram (make-array 524288 :element-type '(unsigned-byte 32) :initial-element 0)
        :type (simple-array (unsigned-byte 32) (524288)))
  (clut (make-array 256 :element-type '(unsigned-byte 16) :initial-element 0)
        :type (simple-array (unsigned-byte 16) (256)))
  (objs (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0)
        :type (simple-array (unsigned-byte 32) (128)))
  (bg 0 :type u32) (mode 0 :type u32) (varmod 0 :type u32)
  (x 0 :type u32) (y 0 :type u32) (rgb 0 :type u32))

(defregs screen
  (dram :count 524288 :width 32 :doc "2 MiB DRAM as big-endian 32-bit words")
  (clut :count 256 :width 16 :storage 16 :doc "256-entry 16-bit CRY16/RGB16 CLUT")
  (objs :count 128 :width 32 :doc "up to 64 active OP bitmap span descriptors (2 words each)")
  (bg :width 16 :storage 32 :doc "Tom BG register (16-bit CRY16/RGB16)")
  (mode :width 2 :storage 32 :doc "VMODE bits 2..1 (0 = CRY16, 2/3 = RGB16)")
  (varmod :width 1 :storage 32 :doc "VMODE bit 8 (per-pixel CRY16/RGB16 select when MODE=0)")
  (x :width 9 :storage 32)
  (y :width 8 :storage 32 :doc "scanline number; no instruction reads it")
  (rgb :width 24 :storage 32))

(defisa screen :width 8 :word 8 :endian :big :state screen
  :doc "a pixel of the Jaguar Tom 320x240 display: background plus active Object Processor spans")

(defmacro dram-byte (addr)
  "big-endian DRAM byte at byte address ADDR (already masked to #x1FFFFF)"
  `(let ((a ,addr))
     (logand (ash (reg dram (ash a -2)) (- (ash (- 3 (logand a 3)) 3))) #xFF)))

(defmacro dram-half (addr)
  "big-endian DRAM 16-bit halfword at even byte address ADDR (already masked to #x1FFFFE)"
  `(let* ((a ,addr)
          (w (reg dram (ash a -2))))
     (if (= (logand a 2) 0) (logand (ash w -16) #xFFFF) (logand w #xFFFF))))

(defmacro rgb16-rgb (c)
  "Jaguar 16-bit RGB16 (bits 15..11 R5, 10..6 B5, 5..0 G6) widened to #x00RRGGBB"
  `(let* ((p ,c)
          (r5 (logand (ash p -11) 31))
          (b5 (logand (ash p -6) 31))
          (g6 (logand p 63))
          (r (logior (ash r5 3) (ash r5 -2)))
          (g (logior (ash g6 2) (ash g6 -4)))
          (b (logior (ash b5 3) (ash b5 -2))))
     (logior (ash r 16) (ash g 8) b)))

(defmacro cry16-rgb (c)
  "Jaguar 16-bit CRY (bits 15..12 red chroma, 11..8 green chroma, 7..0 Y) to #x00RRGGBB"
  `(let* ((p ,c)
          (cr (logand (ash p -12) 15))
          (cg (logand (ash p -8) 15))
          (lv (logand p #xFF))
          (cb (if (> cr cg) cr cg))
          (rc (if (>= cr 8) 255 (* cr 34)))
          (gc (if (>= cg 8) 255 (* cg 34)))
          (bc (if (<= cb 8) 255 (* (- 15 cb) 36)))
          (r (floor (* rc lv) 255))
          (g (floor (* gc lv) 255))
          (b (floor (* bc lv) 255)))
     (logior (ash (logand r #xFF) 16) (ash (logand g #xFF) 8) (logand b #xFF))))

(defmacro pixel-to-rgb (pix)
  "convert 16-bit Tom pixel PIX according to MODE and VARMOD"
  `(let ((px ,pix))
     (if (or (= (reg mode) 2)
             (= (reg mode) 3)
             (and (= (reg mode) 0) (= (reg varmod) 1) (= (logand px 1) 1)))
         (rgb16-rgb px)
         (cry16-rgb px))))

(definsn screen idle "0000 0000" (:doc "nothing: the line's program is over")
  (set-reg rgb (reg rgb)))

(definsn screen bg-off "0000 0001" (:doc "display disabled (VIDEN=0): black")
  (set-reg rgb 0))

(definsn screen bg-on "0000 0010" (:doc "display enabled: BG pixel through VMODE")
  (set-reg rgb (pixel-to-rgb (reg bg))))

(definsn screen obj-clut8 "01 slot:6" (:doc "8bpp CLUT Object Processor bitmap span at SLOT")
  (let* ((w0 (reg objs (ash slot 1)))
         (w1 (reg objs (+ (ash slot 1) 1)))
         (xpos (logand w0 #xFFF))
         (iwidth (logand (ash w0 -12) #x3FF))
         (pitch (logand (ash w0 -22) 7))
         (trans (logand (ash w0 -25) 1))
         (data-p (logand w1 #x3FFFF))
         (xb (+ (reg x) 2048))
         (in (and (>= xb xpos) (< xb (+ xpos (ash iwidth 3)))))
         (dx (if in (- xb xpos) 0))
         (addr (logand (+ (ash data-p 3) (* (ash dx -3) (ash pitch 3)) (logand dx 7)) #x1FFFFF))
         (idx (dram-byte addr))
         (pix (reg clut idx)))
    (when (and in (or (= trans 0) (/= idx 0)))
      (set-reg rgb (pixel-to-rgb pix)))))

(definsn screen obj-pix16 "10 slot:6" (:doc "16bpp CRY16/RGB16 Object Processor bitmap span at SLOT")
  (let* ((w0 (reg objs (ash slot 1)))
         (w1 (reg objs (+ (ash slot 1) 1)))
         (xpos (logand w0 #xFFF))
         (iwidth (logand (ash w0 -12) #x3FF))
         (pitch (logand (ash w0 -22) 7))
         (trans (logand (ash w0 -25) 1))
         (data-p (logand w1 #x3FFFF))
         (xb (+ (reg x) 2048))
         (in (and (>= xb xpos) (< xb (+ xpos (ash iwidth 2)))))
         (dx (if in (- xb xpos) 0))
         (addr (logand (+ (ash data-p 3) (* (ash dx -2) (ash pitch 3)) (ash (logand dx 3) 1)) #x1FFFFE))
         (pix (dram-half addr)))
    (when (and in (or (= trans 0) (/= pix 0)))
      (set-reg rgb (pixel-to-rgb pix)))))

(definsn screen obj-rgb24 "11 slot:6" (:doc "24bpp/32-bit direct Object Processor bitmap span at SLOT")
  (let* ((w0 (reg objs (ash slot 1)))
         (w1 (reg objs (+ (ash slot 1) 1)))
         (xpos (logand w0 #xFFF))
         (iwidth (logand (ash w0 -12) #x3FF))
         (pitch (logand (ash w0 -22) 7))
         (trans (logand (ash w0 -25) 1))
         (data-p (logand w1 #x3FFFF))
         (xb (+ (reg x) 2048))
         (in (and (>= xb xpos) (< xb (+ xpos (ash iwidth 1)))))
         (dx (if in (- xb xpos) 0))
         (addr (logand (+ (ash data-p 3) (* (ash dx -1) (ash pitch 3)) (ash (logand dx 1) 2)) #x1FFFFC))
         (w (reg dram (ash addr -2))))
    (when (and in (or (= trans 0) (/= w 0)))
      (set-reg rgb (logand w #xFFFFFF)))))

(defun screen-illegal (cpu insn)
  (declare (type screen cpu) (type (unsigned-byte 8) insn) (ignore cpu))
  (host-write-string "tomvid: no instruction of a pixel has the word ")
  (host-write-hex insn 2) (host-newline)
  nil)

(define-executor screen-step screen :illegal screen-illegal)
