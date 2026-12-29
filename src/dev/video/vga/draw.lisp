;;;; draw.lisp - the std VGA's picture, pixel by pixel: text, the planar and 256-colour modes, the VBE modes.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; What [QEMU-PC]'s display update draws (hw/display/vga.c vga_draw_text,
;;;; vga_draw_graphic and vga-helpers.h, read for facts). A pixel is
;;;; ISA.VGA's instructions (src/isa/vga/pixel.lisp); here the registers say
;;;; each line's kind and registers (DEFINE-PICTURE-ROWS). A machine shows
;;;; VGA-PICTURE's size (width + 65536 x height) and then VGA-PIXEL
;;;; (#xRRGGBBAA). At most 2560 x 1600: what is larger is cut, and it is said.
;;;;
;;;; - Blank while the Attribute Controller's index has PAS (bit 5) clear:
;;;;   the last size, black.
;;;; - Text (GR6 bit 0 clear): cells of 8 or 9 dots (SR1 bit 0; 16 with SR1
;;;;   bit 3) by CR9's scan lines, CR1 + 1 columns; the character and its
;;;;   attribute in planes 0 and 1, the font in plane 2 (32 bytes a
;;;;   glyph, its two maps by SR3), the ninth dot repeated for B0h-DFh with
;;;;   AR10 bit 2, blink (AR10 bit 3) as the background's high bit gone,
;;;;   the cursor (CRA-CRF) drawn in the foreground. Blinking text and the
;;;;   cursor are shown in their visible phase: the picture has no clock.
;;;; - Graphics: GR5's shift mode: 16 colours from the four planes, 4
;;;;   colours (CGA), 256 colours one byte a pixel; doubled dots by SR1
;;;;   bit 3 (and for the 256-colour mode outside VBE); CR9's scan lines
;;;;   and double scan, the CRTC's CGA and Hercules addressing (CR17 bits 0
;;;;   and 1), the line compare (from line 0 again).
;;;; - VBE: XRES x YRES of 8 (the DAC), 15, 16 (5:6:5), 24 (B, G, R) or 32
;;;;   (B, G, R, x) bits from the mode's start, the virtual width's bytes a
;;;;   line.
;;;; - The colours: a 16-colour index through AR0-AR15 and AR14 into the
;;;;   DAC; the DAC's 6-bit values widened as QEMU does (v << 2 | b0 << 1 |
;;;;   b0), its 8-bit values (VBE's DAC bit) as they are.
;;;;
;;;; Not drawn: horizontal pel panning (AR13), the 4-bit VBE mode's
;;;; quirks beyond the planar drawing.

(in-package :dev.video.vga)

(defun c6-to-8 (x)
  (declare (type u32 x))
  (let ((b (logand x 1)) (v (logand x #x3F)))
    (declare (type u32 b v))
    (logior (ash v 2) (ash b 1) b)))

(defun dac-colour (v i wide)
  "DAC entry I as #xRRGGBBFF, its values 8 bits when WIDE is 1, else 6"
  (declare (type vga v) (type u32 i wide))
  (let ((r (rf v (+ +pal+ (* i 3)))) (g (rf v (+ +pal+ (* i 3) 1))) (b (rf v (+ +pal+ (* i 3) 2))))
    (declare (type u32 r g b))
    (when (= wide 0) (setq r (c6-to-8 r) g (c6-to-8 g) b (c6-to-8 b)))
    (logior (ash (logand r #xFF) 24) (ash (logand g #xFF) 16) (ash (logand b #xFF) 8) #xFF)))

(defun colour16 (v i)
  "the 16-colour index I through the Attribute Controller's palette into the DAC ([QEMU-PC] update_palette16)"
  (declare (type vga v) (type u32 i))
  (let ((x (ar v (logand i 15))))
    (declare (type u32 x))
    (dac-colour v (if (logbitp 7 (ar v #x10))
                      (logior (ash (logand (ar v #x14) #xF) 4) (logand x #xF))
                      (logior (ash (logand (ar v #x14) #xC) 4) (logand x #x3F)))
                0)))

(defun vga-text-p (v)
  "the text mode: GR6 bit 0 clear"
  (declare (type vga v))
  (not (logbitp 0 (gr v 6))))

(defun blank-p (v)
  (declare (type vga v))
  (not (logbitp 5 (vga-ari v))))

(defun cell-width (v)
  (declare (type vga v))
  (let ((s1 (seq v 1)))
    (declare (type u32 s1))
    (cond ((logbitp 3 s1) 16) ((logbitp 0 s1) 8) (t 9))))

(defun cell-height (v)
  (declare (type vga v))
  (+ (logand (cr v 9) #x1F) 1))

(defun disp-lines (v)
  "the CRTC's displayed lines"
  (declare (type vga v))
  (+ (logior (cr v #x12) (ash (logand (cr v 7) 2) 7) (ash (logand (cr v 7) #x40) 3)) 1))

(defun text-rows (v)
  (declare (type vga v))
  (if (= (cr v 6) 100) 100 (floor (disp-lines v) (cell-height v))))

(defun shift-mode (v)
  (declare (type vga v))
  (logand (ash (gr v 5) -5) 3))

(defun planar-double-p (v)
  "the 16- and 4-colour modes with SR1 bit 3: each dot twice"
  (declare (type vga v))
  (and (< (shift-mode v) 2) (logbitp 3 (seq v 1))))

(defun drawn-size (v)
  "the size of the mode as it is set, blank or not"
  (declare (type vga v))
  (let ((w 0) (h 0))
    (declare (type u32 w h))
    (cond ((vga-vbe-p v) (setq w (vbe v +vbe-xres+) h (vbe v +vbe-yres+)))
          ((vga-text-p v) (setq w (* (+ (cr v 1) 1) (cell-width v)) h (* (text-rows v) (cell-height v))))
          (t (setq w (* (+ (cr v 1) 1) 8) h (disp-lines v))
             (when (planar-double-p v) (setq w (* w 2)))))
    (logior (logand w #xFFFF) (ash (logand h #xFFFF) 16))))

(defun vga-size (v)
  "the picture's size, width + 65536 x height: the mode's, the last one while blanked"
  (declare (type vga v))
  (unless (blank-p v)
    (setf (vga-lastsize v) (drawn-size v)))
  (vga-lastsize v))

;;; ---- a line's registers --------------------------------------------------------------------

(defun font-base (v map)
  "the byte of plane 2 where character map MAP (0 or 1, the attribute's bit 3) starts"
  (declare (type vga v) (type u32 map))
  (let* ((s3 (seq v 3))
         (sel (if (= map 0)
                  (logior (logand (ash s3 -4) 1) (logand (ash s3 1) 6))
                  (logior (logand (ash s3 -5) 1) (logand (ash s3 -1) 6)))))
    (declare (type u32 s3 sel))
    (+ (* sel 32768) 2)))

(defun cell-line-addr (v y)
  "the memory byte where the row of text cells that has line Y starts"
  (declare (type vga v) (type u32 y))
  (let* ((ch (cell-height v)) (cy (floor y ch))
         (lo (ash (cr v #x13) 3)) (start (logior (ash (cr v #xC) 8) (cr v #xD)))
         (lc (logior (cr v #x18) (ash (logand (cr v 7) #x10) 4) (ash (logand (cr v 9) #x40) 3)))
         (split (floor (+ lc (- ch 1)) ch)))
    (declare (type u32 ch cy lo start lc split))
    (if (and (> lc 0) (>= cy split)) (* (- cy split) lo) (+ (* start 4) (* cy lo)))))

(defun cursor-addr (v y)
  "the memory byte of the cell that the cursor shows on in line Y of a text mode, #xFFFFFFFF for none"
  (declare (type vga v) (type u32 y))
  (let* ((ch (cell-height v)) (line (mod y ch))
         (cur (logior (ash (cr v #xE) 8) (cr v #xF))) (ls (logand (cr v #xA) #x1F))
         (le (min (logand (cr v #xB) #x1F) (- ch 1))))
    (declare (type u32 ch line cur ls le))
    (if (and (not (logbitp 5 (cr v #xA))) (>= le ls) (< ls ch) (>= line ls) (<= line le)) (* cur 4) #xFFFFFFFF)))

;;; ---- graphics ------------------------------------------------------------------------------

(defun lines-counted (n mask)
  "the lines K below N with K & MASK = MASK: the CRTC's line address steps"
  (declare (type u32 n mask))
  (let ((r (* (ash n -2) (case mask (0 4) (3 1) (t 2)))))
    (declare (type u32 r))
    (dotimes (j (logand n 3))
      (when (= (logand (+ (logand n #xFFFFFFFC) j) mask) mask) (setq r (+ r 1))))
    r))

(defun line-addr (v y)
  "the memory byte where line Y of a graphics mode starts ([QEMU-PC] vga_draw_graphic's addr)"
  (declare (type vga v) (type u32 y))
  (let* ((vbe (vga-vbe-p v))
         (lo (if vbe (vga-vline v) (ash (cr v #x13) 3)))
         (start (if vbe (vga-vstart v) (logior (ash (cr v #xC) 8) (cr v #xD))))
         (lc (if vbe 65535 (logior (cr v #x18) (ash (logand (cr v 7) #x10) 4) (ash (logand (cr v 9) #x40) 3))))
         (ds (ash (cr v 9) -7))
         (ms (if (logbitp 0 (cr v #x17)) (- (ash (+ (logand (cr v 9) #x1F) 1) ds) 1) ds))
         (mask (logxor (logand (cr v #x17) 3) 3))
         (y1 (floor y (+ ms 1)))
         (a (if (> y lc)
                (* lo (- (lines-counted y1 mask) (lines-counted (floor (+ lc 1) (+ ms 1)) mask)))
                (+ (* start 4) (* lo (lines-counted y1 mask))))))
    (declare (type u32 lo start lc ds ms mask y1 a))
    (unless (logbitp 0 (cr v #x17))
      (let ((sh (+ 14 (logand (ash (cr v #x17) -6) 1))))
        (declare (type u32 sh))
        (setq a (logior (logand a (wrap 32 (lognot (ash 1 sh)))) (ash (logand y1 1) sh)))))
    (unless (logbitp 1 (cr v #x17))
      (setq a (logior (logand a #xFFFF7FFF) (ash (logand y1 2) 14))))
    (wrap 32 a)))

;;; ---- the picture ---------------------------------------------------------------------------

(defun line-kind (v)
  "the kind of the picture's lines, ISA.VGA's"
  (declare (type vga v))
  (let ((sm (shift-mode v)))
    (declare (type u32 sm))
    (cond ((blank-p v) isa.vga:+blank+)
          ((vga-vbe-p v)
           (case (vbe v +vbe-bpp+)
             (8 isa.vga:+vbe8+)
             (15 isa.vga:+vbe15+)
             (16 isa.vga:+vbe16+)
             (24 isa.vga:+vbe24+)
             (32 isa.vga:+vbe32+)
             (t (if (= sm 0) isa.vga:+planar16+ isa.vga:+planar4+))))
          ((vga-text-p v)
           (case (cell-width v) (8 isa.vga:+text8+) (9 isa.vga:+text9+) (t isa.vga:+text16+)))
          ((>= sm 2) isa.vga:+c256+)
          ((= sm 0) isa.vga:+planar16+)
          (t isa.vga:+planar4+))))

(defun dots-doubled (v)
  "1: each dot of memory is two of the picture"
  (declare (type vga v))
  (if (and (planar-double-p v) (or (vga-vbe-p v) (not (vga-text-p v)))) 1 0))

(defun row-addr (v y)
  "the memory byte where line Y of the picture begins"
  (declare (type vga v) (type u32 y))
  (cond ((and (not (vga-vbe-p v)) (vga-text-p v)) (wrap 32 (cell-line-addr v y)))
        (t (line-addr v y))))

(defun words-read (v)
  "how many words of the video memory the picture can read, from its first one on; it starts again past its last one"
  (declare (type vga v))
  (let* ((all (ash (vga-vsize v) -2)) (kind (line-kind v)) (s (drawn-size v))
         (w (min (logand s #xFFFF) 2560)) (h (min (ash s -16) 1600)) (end 0))
    (declare (type u32 all kind s w h end))
    (cond ((or (= kind isa.vga:+blank+) (= h 0)) 0)
          ;; fonts lie in the first 256 KiB; text cells can reach further via CRTC start/offset
          ((<= kind isa.vga:+text16+)
           (let ((cw (cell-width v)))
             (declare (type u32 cw))
             (dotimes (y h) (setq end (max end (cell-line-addr v y))))
             (setq end (wrap 32 (+ end (* 4 (+ (floor w cw) 1)))))
             (if (> end (vga-vsize v)) all (min all (max #x10000 (ash (+ end 3) -2))))))
          ((<= kind isa.vga:+planar4+) #x10000)
          (t (dotimes (y h)
               (setq end (max end (logand (line-addr v y) (- (vga-vsize v) 1)))))
             ;; a line that reaches past the memory's end goes on at its start
             (min #x400000 (+ (ash end -2) w 2))))))

;; The picture is made when the display is shown: the video memory and the registers as they are then. The rows read
;; them out of the variables below, which VGA-PICTURE sets (a kit cannot replace a struct global by the VGA given).
(declaim (type u32 *shown-size* *shown-width* *shown-lines* *shown-kind* *shown-doubled* *shown-height* *shown-font0* *shown-font1* *shown-flags*
               *shown-planes* *shown-vmask* *shown-vram* *shown-words* *line-addr* *line-byte* *line-row* *line-cursor*)
         (type (simple-array u32 (256)) *shown-dac*) (type (simple-array u32 (16)) *shown-att*))
(defparameter *shown-size* 0 "the picture's size, width + 65536 x height")
(defparameter *shown-width* 0) (defparameter *shown-lines* 0)
(defparameter *shown-kind* 0) (defparameter *shown-doubled* 0) (defparameter *shown-height* 1)
(defparameter *shown-font0* 0) (defparameter *shown-font1* 0) (defparameter *shown-flags* 0) (defparameter *shown-planes* 0)
(defparameter *shown-vmask* 0) (defparameter *shown-vram* 0 "the flat address of the video memory")
(defparameter *shown-words* 0 "how many of its words the picture can read")
(defparameter *line-addr* 0) (defparameter *line-byte* 0) (defparameter *line-row* 0) (defparameter *line-cursor* 0)
(defvar *shown-dac* (make-array 256 :element-type 'u32 :initial-element 0))
(defvar *shown-att* (make-array 16 :element-type 'u32 :initial-element 0))
(define-run-variables *shown-size* *shown-width* *shown-lines* *shown-kind* *shown-doubled* *shown-height*
                      *shown-font0* *shown-font1* *shown-flags* *shown-planes*
                      *shown-vmask* *shown-vram* *shown-words*
                      *line-addr* *line-byte* *line-row* *line-cursor* *shown-dac* *shown-att*)

(define-picture-rows vga-rows
  :isa isa.vga:screen :step isa.vga:screen-step :state (isa.vga:make-screen)
  :size (2560 1600) :now (*shown-width* *shown-lines*)
  :x isa.vga::x :y isa.vga::y :colour isa.vga::rgb
  :program (4 k (isa.vga:screen-insn k *shown-kind* *shown-doubled*))
  :values ((isa.vga::addr *line-addr*)
           (isa.vga::byte *line-byte*)
           (isa.vga::row *line-row*)
           (isa.vga::font0 *shown-font0*)
           (isa.vga::font1 *shown-font1*)
           (isa.vga::cursor *line-cursor*)
           (isa.vga::flags *shown-flags*)
           (isa.vga::planes *shown-planes*)
           (isa.vga::wmask (ash *shown-vmask* -2)))
  :memories ((isa.vga::memory #x400000 i (mem-read 32 (+ *shown-vram* (logand (* 4 i) (- *shown-vmask* 3))) :le)
                             :words *shown-words*)
             (isa.vga::dac 256 i (aref *shown-dac* i))
             (isa.vga::att 16 i (aref *shown-att* i))))

(defun vga-shown-size (v)
  "the last picture's size (VGA-PICTURE), clamped to the row buffer's 2560 x 1600"
  (declare (type vga v) (ignore v))
  *shown-size*)

(defun vga-picture (v)
  "a new picture, by the registers and the memory as they are now -> its clamped size, width + 65536 x height"
  (declare (type vga v))
  (let* ((s (vga-size v)) (w (logand s #xFFFF)) (h (ash s -16)))
    (declare (type u32 s w h))
    (setq *shown-width* w *shown-lines* h
          *shown-kind* (line-kind v) *shown-doubled* (dots-doubled v)
          *shown-height* (cell-height v) *shown-font0* (font-base v 0) *shown-font1* (font-base v 1)
          *shown-flags* (logior (if (logbitp 3 (ar v #x10)) 1 0) (if (logbitp 2 (ar v #x10)) 2 0))
          *shown-planes* (mask16 (logand (ar v #x12) #xF)) *shown-vmask* (- (vga-vsize v) 1)
          *shown-vram* (vga-vram v) *shown-words* (words-read v))
    (dotimes (i 256) (setf (aref *shown-dac* i) (ash (dac-colour v i (vga-dac8 v)) -8)))
    ;; an index of 4 planes has none of the bits of those that are off
    (let ((on (if (= *shown-kind* isa.vga:+planar16+) (logand (ar v #x12) #xF) #xF)))
      (declare (type u32 on))
      (dotimes (i 16) (setf (aref *shown-att* i) (ash (colour16 v (logand i on)) -8))))
    (if (= h 0)
        (vga-rows-line 0)
        (let ((lines (min h 1600)))
          (declare (type u32 lines))
          (dotimes (y lines)
            (let ((a (row-addr v y)))
              (declare (type u32 a))
              ;; a line of text past the memory's end is black, another goes on at its start
              (setq *line-addr* (if (<= *shown-kind* isa.vga:+text16+)
                                    (min (ash a -2) #x400000)
                                    (ash (logand a *shown-vmask*) -2))
                    *line-byte* (logand a 3) *line-row* (mod y *shown-height*)
                    *line-cursor* (min (ash (cursor-addr v y) -2) #x7FFFFF)))
            (vga-rows-line y))))
    (setq *shown-size* (logior *vga-rows-wide* (ash *vga-rows-high* 16)))
    *shown-size*))

(defun vga-pixel (v x y)
  "the last picture's (VGA-PICTURE) pixel at X, Y as #xRRGGBBAA"
  (declare (type vga v) (type u32 x y) (ignore v))
  (logior (ash (vga-rows-pixel x y) 8) #xFF))
