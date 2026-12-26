;;;; gxcard.lisp - the DS's 3D picture by the graphics chip from the rendering engine's rules, into the card's memory.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; With *GX-CARD* 1 (--raster 1) every polygon is drawn by DEFINE-PIXEL-DRAWS (src/present/pixeldraws.lisp) from the
;;;; engine's set-up, row and pixel instructions (src/isa/ndsgx/prim.lisp, pixel.lisp), and the rear plane, edge marking and fog
;;;; as two draws of the whole picture (pass.lisp). Then the picture comes back into GX-COL, where the 2D engine takes its
;;;; layer from, as after the processor. A picture that has a polygon or a pass the card does not draw is the processor's,
;;;; whole. --raster-check N draws every N-th picture both ways and says how many pixels differ; the processor's stays.
;;;;
;;;; The card's memory is rows of 1024 words of 32 bits: the colour from word 0 (a word a pixel, at Y*256+X), the depth from
;;;; 65536, the attributes from 131072, the palette from 262144 and the texture image from 524288, a halfword a word.

(in-package :isa.ndsgx)

(export '(gx-card-open gx-card-invalidate *gx-card* *gx-card-check*))

(declaim (type u8 *gx-card* *gx-card-drawing* *gx-card-missed* *gx-card-said*) (type u32 *gx-card-bound*)
         (type u64 *gx-card-check* *gx-card-frames*))
(defparameter *gx-card* 0 "1: the graphics chip draws the picture")
(defparameter *gx-card-drawing* 0 "1 while GX-RENDER-PICTURE draws it there")
(defparameter *gx-card-missed* 0 "1 when a part of the picture was the processor's")
(defparameter *gx-card-said* 0 "1: that was said")
(defparameter *gx-card-bound* 0 "*PX-BOUND* when the card had the two memories last")
(defparameter *gx-card-check* 0 "every how many pictures the two ways are compared, 0: never")
(defparameter *gx-card-frames* 0)

;; the card's copy of a picture, to compare the processor's with
(declaim (type (simple-array u32 (49152)) *gx-card-col* *gx-card-dep* *gx-card-att*))
(defvar *gx-card-col* (make-array 49152 :element-type 'u32 :initial-element 0))
(defvar *gx-card-dep* (make-array 49152 :element-type 'u32 :initial-element 0))
(defvar *gx-card-att* (make-array 49152 :element-type 'u32 :initial-element 0))

;;; ---- the draws --------------------------------------------------------------------------------------

(present:define-pixel-draws (ds-px (p prim) swap)
  :nodes core::ndsgx-px-nodes :words (20 k (aref (pixel-program p) k)) :steps (pixel-steps p)
  :primitive (pltt-base tolerance)
  :rows (left len rim (end-w 0) (end-w 1) (end-z 0) (end-z 1) (end-c 0) (end-c 1) (end-c 2) (end-c 3) (end-c 4) (end-c 5)
         (end-t 0) (end-t 1) (end-t 2) (end-t 3))
  :row (y (px-row-run p swap (wrap 32 y)))
  :span ((pixel-left p) (min (+ (pixel-left p) (pixel-len p)) 256))
  :start ((keep 1))
  :x x :y y
  :memories ((target :card 1024) (target-z :card 1024 :at 65536) (target-att :card 1024 :at 131072)
             (palette :card 1024 :at 262144) (texture :card 1024 :at 524288)
             (toon :table 32 i (aref (pixel-toon p) i))))

(present:define-pixel-draws (ds-pass (p prim) end)
  :nodes core::ndsgx-pass-nodes :words (20 k (aref (pixel-program p) k)) :steps (pixel-steps p)
  :primitive (fog-color fog-offset)
  :rows ()
  :row (y)
  :span (0 256)
  :start ()
  :x x :y y
  :memories ((target :card 1024) (target-z :card 1024 :at 65536) (target-att :card 1024 :at 131072)
             (texture :card 1024 :at 524288)
             (edge-color :table 8 i (aref (picture-edge-color p) i)) (fog-table :table 32 i (aref (picture-fog-table p) i))))

;;; ---- the hooks --------------------------------------------------------------------------------------

(defun gx-polygon (p i)
  "polygon I of polygon RAM into the picture, by the card while it draws it"
  (declare (type prim p) (type u32 i))
  (if (= *gx-card-drawing* 1)
      (let ((swap (px-say p i)))
        (declare (type u32 swap))
        (when (= (ds-px p swap (wrap 32 (prim-row0 p)) (wrap 32 (min (prim-row1 p) 192))) 2)
          (setq *gx-card-missed* 1)))
      (px-polygon p i))
  nil)

(defun gx-pass (p end)
  "the picture before the first polygon, or after the last one (END 1), by the card while it draws it"
  (declare (type prim p) (type u8 end))
  (if (= *gx-card-drawing* 1)
      (progn
        (if (= end 1) (pass-assemble-end p) (pass-assemble-rear p))
        (when (> (pixel-steps p) 0)
          (when (= (ds-pass p end 0 192) 2) (setq *gx-card-missed* 1))))
      (px-pass p end))
  nil)

;;; ---- the card's memory ------------------------------------------------------------------------------

(defun gx-card-invalidate ()
  "Force re-upload of texture and palette memories to the card before the next render (e.g. after save-state load)."
  (setq *gx-card-bound* (wrap 32 (- *px-bound* 1)))
  nil)

(defun gx-card-open ()
  "the card's memory -> 0, or negative (the processor draws then)"
  (let ((r (present:pixel-raster-open-memory 1024 1024 32)))
    (declare (type s32 r))
    (if (/= r 0)
        (setq *gx-card* 0)
        (setq *gx-card* 1 *gx-card-bound* (wrap 32 (- *px-bound* 1))))
    r))

(defun gx-card-memories (p)
  "the texture image and the palette of P to the card, when P has bound them since -> 1, or 0 on upload failure"
  (declare (type prim p))
  (when (/= *gx-card-bound* *px-bound*)
    (let ((at (present:present-raster-upload-begin 1024 256)))
      (declare (type u32 at))
      (when (= at #xFFFFFFFF)
        (setq *gx-card-missed* 1)
        (return-from gx-card-memories 0))
      (dotimes (i 262144) (present:present-raster-put32 (+ at (* 4 i)) (aref (pixel-texture p) i)))
      (present:present-raster-upload 0 512 1024 256 at))
    (let ((at (present:present-raster-upload-begin 1024 128)))
      (declare (type u32 at))
      (when (= at #xFFFFFFFF)
        (setq *gx-card-missed* 1)
        (return-from gx-card-memories 0))
      (dotimes (i 131072) (present:present-raster-put32 (+ at (* 4 i)) (aref (pixel-palette p) i)))
      (present:present-raster-upload 0 256 1024 128 at))
    (setq *gx-card-bound* *px-bound*))
  1)

(defun gx-card-fetch (row words)
  "the 49152 words of the card's memory from row ROW on into WORDS -> 1, or 0 when they were not read"
  (declare (type u32 row) (type (simple-array u32 (49152)) words))
  (if (/= (present:present-raster-read 0 row 1024 48) 0)
      0
      (progn
        (dotimes (i 49152) (setf (aref words i) (present:present-raster-get (* 4 i) 4)))
        1)))

(defun gx-card-compare (p)
  "the card's picture, fetched, against the processor's in P: how many pixels differ, and the first"
  (declare (type prim p))
  (let ((n 0) (first 0))
    (declare (type u32 n first))
    (dotimes (i 49152)
      (unless (and (= (aref *gx-card-col* i) (aref (gx-col p) i)) (= (aref *gx-card-dep* i) (aref (gx-dep p) i))
                   (= (aref *gx-card-att* i) (aref (gx-att p) i)))
        (when (= n 0) (setq first i))
        (setq n (+ n 1))))
    (host-write-string "nds: raster check, picture ") (host-write-udec *gx-card-frames*)
    (if (= n 0)
        (host-write-string ": equal")
        (progn (host-write-string ": ") (host-write-udec n) (host-write-string " pixels differ, the first at ")
               (host-write-udec (logand first 255)) (host-write-string ",") (host-write-udec (ash first -8))
               (host-write-string ": card col ") (host-write-hex (aref *gx-card-col* first) 8)
               (host-write-string " dep ") (host-write-hex (aref *gx-card-dep* first) 8)
               (host-write-string " att ") (host-write-hex (aref *gx-card-att* first) 8)
               (host-write-string ", processor col ") (host-write-hex (aref (gx-col p) first) 8)
               (host-write-string " dep ") (host-write-hex (aref (gx-dep p) first) 8)
               (host-write-string " att ") (host-write-hex (aref (gx-att p) first) 8)))
    (host-newline))
  nil)

(defun gx-card-render (p)
  "the picture by the card -> 1, or 0 when the processor is to draw it"
  (declare (type prim p))
  (when (= *gx-card* 0) (return-from gx-card-render 0))
  (setq *gx-card-missed* 0)
  (when (= (gx-card-memories p) 0)
    (when (= *gx-card-said* 0)
      (setq *gx-card-said* 1)
      (host-write-string "nds: the card does not draw a picture of the 3D engine; the processor draws it") (host-newline))
    (return-from gx-card-render 0))
  (let ((draws-before (gx-draws p)))
    (declare (type u64 draws-before))
    (setq *gx-card-frames* (wrap 64 (+ *gx-card-frames* 1)) *gx-card-drawing* 1)
    (gx-render-picture p)
    (setq *gx-card-drawing* 0)
    (let ((check (if (and (/= *gx-card-check* 0) (= (mod *gx-card-frames* *gx-card-check*) 0)) 1 0)))
      (declare (type u8 check))
      (when (or (= *gx-card-missed* 1)
                (= (gx-card-fetch 0 *gx-card-col*) 0)
                (and (= check 1) (or (= (gx-card-fetch 64 *gx-card-dep*) 0) (= (gx-card-fetch 128 *gx-card-att*) 0))))
        (setf (gx-draws p) draws-before)
        (when (= *gx-card-said* 0)
          (setq *gx-card-said* 1)
          (host-write-string "nds: the card does not draw a picture of the 3D engine; the processor draws it") (host-newline))
        (return-from gx-card-render 0))
      (if (= check 1)
          (progn
            (setf (gx-draws p) draws-before)
            (gx-render-picture p)
            (gx-card-compare p))
          (dotimes (i 49152) (setf (aref (gx-col p) i) (aref *gx-card-col* i))))))
  1)
