;;;; own.lisp - who has a part of VRAM, the processor or the card, from what each command reads and writes.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A machine with a presenter keeps a copy of VRAM on the card and defines VRAM-CARD-MOVE and VRAM-CARD-DRAW
;;;; (src/sys/ps1/show.lisp); the test does it with a second array (tests/isa/psxgpu/own.lisp). The hooks of draw.lisp are
;;;; defined here: before a command touches VRAM, the rectangles that its side lacks are copied to it (src/core/gfx/gpuown.lisp);
;;;; nothing is copied before that. With *VRAM-CARD* 1 the processor draws every primitive as well as the card, so the two
;;;; copies of a primitive's rectangle stay equal. With 2 the card alone draws what it takes, and a read by the processor (a
;;;; download, a copy's source, a texture or colour table of a primitive that the processor draws, the picture it shows)
;;;; brings it back first. GPUSTAT's count of pixels drawn is then the processor's part alone.

(in-package :isa.psxgpu)

(declaim (type u8 *vram-card*) (type core:gpuown-rects *vram-own*))
(defparameter *vram-card* 0)            ; 0: no card; 1: the card draws beside the processor; 2: the card alone where it can
(defparameter *vram-own* (core:make-gpuown-rects))

(declaim (notinline vram-card-move vram-card-draw))
(defun vram-card-move (to x y w h)
  "VRAM's rectangle to the side TO from the other"
  (declare (type u8 to) (type u32 x y w h) (ignorable to x y w h))
  nil)
(defun vram-card-draw (p command from to)
  "the card draws the part of P's primitive in the rows FROM to before TO -> 1, 0 where it covers no pixel, 2 where it does not"
  (declare (type prim p) (type u32 command) (type s32 from to) (ignorable p command from to))
  2)

(core:define-gpuown-commands (vram *vram-own* vram-card-move)
  (primitive (bx by bw bh tx ty tw th) (:read tx ty tw th) (:write bx by bw bh))
  (clut (x y w) (:read x y w 1))
  (fill (x y w h) (:whole x y w h))
  (copy (sx sy x y w h) (:read sx sy w h) (:write x y w h))
  (upload (x y w h) (:whole x y w h))
  (upload-masked (x y w h) (:write x y w h))          ; the mask test reads what is there
  (download (x y w h) (:read x y w h))
  (display (x y w h) (:read x y w h)))

(defun vram-new ()
  "both copies of VRAM are equal"
  (core:gpuown-rect-configure *vram-own* 1024 512 5 5)
  nil)

(defun vram-primitive-by (side p command from to)
  "the rows FROM to before TO of P's primitive are about to be drawn by SIDE: its texture page is read, the drawing area's
   columns of these rows are written"
  (declare (type u8 side) (type prim p) (type u32 command) (type s32 from to))
  (let* ((gfx (gpu-gfx p))
         (textured (and (/= (bit-field command 29 3) 2) (= (gs texture 0 enable) 1)))
         (address (if textured (gs texture 0 address) 0))
         (format (if textured (gs texture 0 format) 0))
         (tw (cond ((not textured) 0) ((= format (texfmt-code index4)) 64) ((= format (texfmt-code index8)) 128) (t 256)))
         (bw (max 0 (- (+ (gpu-ax2 p) 1) (the s32 (gpu-ax1 p))))))
    (declare (type u32 address format tw) (type s32 bw))
    (vram-primitive side (gpu-ax1 p) (wrap 32 from) (wrap 32 bw) (wrap 32 (max 0 (- to from)))
                    (logand (ash address -1) 1023) (ash address -11) tw (if textured 256 0)))
  nil)

(defun gpu-before-take (p command)
  "the processor reads a textured primitive's colour table, for itself and for the card"
  (declare (type prim p) (type u32 command) (ignorable command))
  (let ((gfx (gpu-gfx p)))
    (when (and (> *vram-card* 0) (= (gs texture 0 enable) 1) (< (bit-field (gpu-stat p) 7 2) 2))
      (let ((clut (ash (gs texture 0 clut-address) -1)))
        (declare (type u32 clut))
        (vram-clut 1 (logand clut 1023) (logand (ash clut -10) 511) (if (= (bit-field (gpu-stat p) 7 2) 0) 16 256)))))
  nil)

(defun gpu-card-part (p command from to)
  "-> 1 when the card alone draws this part"
  (declare (type prim p) (type u32 command) (type s32 from to))
  (cond ((= *vram-card* 0) 0)
        ;; a download whose halfwords are still to be read reads VRAM as it then is
        ((and (= *vram-card* 2) (>= (gpu-rd-i p) (gpu-rd-n p)))
         (vram-primitive-by 2 p command from to)
         (px-assemble p command 1)
         (let ((r (vram-card-draw p command from to)))
           (declare (type u8 r))
           (px-assemble p command 0)
           ;; a line's columns are set up once, and the card's rows have taken their place
           (when (= (bit-field command 29 3) 2) (setf (pixel-y p) (wrap 32 from)) (px-row-step p command))
           (if (= r 2)
               (progn (vram-primitive-by 1 p command from to) 0)
               1)))
        (t (vram-primitive-by (if (= *vram-card* 1) 3 1) p command from to)
           0)))

(defun gpu-before-block (p command sx sy x y w h)
  "a fill or a copy within VRAM, which the processor does"
  (declare (type prim p) (type u32 command sx sy x y w h) (ignorable p))
  (when (> *vram-card* 0)
    (if (= (bit-field command 29 3) 0)
        (vram-fill 1 x y w h)
        (vram-copy 1 sx sy x y w h)))
  nil)

(defun gpu-before-transfer (p command x y w h)
  "an upload or a download begins"
  (declare (type prim p) (type u32 command x y w h))
  (when (> *vram-card* 0)
    (cond ((= (bit-field command 29 3) 6) (vram-download 1 x y w h))
          ((logbitp 12 (gpu-stat p)) (vram-upload-masked 1 x y w h))
          (t (vram-upload 1 x y w h))))
  nil)

(defun gpu-written (gpu x y w h)
  "the processor has written the rectangle: a fill, a copy, an upload that is complete"
  (declare (type gpu gpu) (type u32 x y w h) (ignorable gpu))
  (when (> *vram-card* 0)
    (vram-upload-masked 1 x y w h))
  nil)

(defun gpu-processor-reads (gpu x y w h)
  "the processor is about to read the rectangle other than by a command: the picture it hashes or shows"
  (declare (type gpu gpu) (type u32 x y w h) (ignorable gpu))
  (when (> *vram-card* 0)
    (vram-display 1 x y w h))
  nil)
