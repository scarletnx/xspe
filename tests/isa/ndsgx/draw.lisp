;;;; draw.lisp - the DS's polygons drawn by their rules (src/isa/ndsgx/draw.lisp, line.lisp) against the same drawn by hand (before.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Two engines have the same random rendering registers, texture and palette memory, and the same random polygons in polygon
;;;; RAM: 3 to 10 corners as the viewport gives them (X 0 to 511, Y 0 to 255), small ones, ones larger than the screen, flat ones
;;;; and ones of equal corners; every attribute, texture format and flag; W 0, equal and any. After each polygon the box about it
;;;; has to be the same in colour, depth and attributes, and the pixels and polygons counted; after each picture, whose rear plane,
;;;; edges and fog are drawn too, all of it.

(in-package :isa.ndsgx)

(declaim (type prim *hand* *rules*))
(defvar *hand* (make-prim))
(defvar *rules* (make-prim))

(defun box-differs (x0 y0 x1 y1)
  "how many pixels differ between the two pictures from X0, Y0 to X1, Y1"
  (declare (type s32 x0 y0 x1 y1))
  (let ((n 0))
    (declare (type u32 n))
    (loop for y from (max y0 0) to (min y1 191) do
      (loop for x from (max x0 0) to (min x1 255) do
        (let ((i (+ x (* 256 y))))
          (declare (type u32 i))
          (unless (and (= (aref (gx-col *hand*) i) (aref (gx-col *rules*) i)) (= (aref (gx-dep *hand*) i) (aref (gx-dep *rules*) i))
                       (= (aref (gx-att *hand*) i) (aref (gx-att *rules*) i)))
            (setq n (+ n 1))))))
    n))

(defun same-again ()
  "what the rules drew made as the hand's, so that a fault is counted once"
  (dotimes (i 65536)
    (setf (aref (gx-col *rules*) i) (aref (gx-col *hand*) i)
          (aref (gx-dep *rules*) i) (aref (gx-dep *hand*) i)
          (aref (gx-att *rules*) i) (aref (gx-att *hand*) i)))
  (setf (gx-pixels *rules*) (gx-pixels *hand*) (gx-draws *rules*) (gx-draws *hand*))
  nil)

(defun both-ways (pictures polygons)
  "PICTURES of POLYGONS each, by hand and by the rules -> how many polygons and pictures differ"
  (declare (type u32 pictures polygons))
  (let ((wrong 0) (empty 0) (pictures-wrong 0))
    (declare (type u32 wrong empty pictures-wrong))
    (dotimes (i pictures)
      (let ((seed *any-seed*))
        (declare (type u64 seed))
        (any-registers *hand*) (setq *any-seed* seed) (any-registers *rules*))
      (setq *by-hand* 1) (gx-pass *hand* 0)
      (setq *by-hand* 0) (gx-pass *rules* 0)
      (dotimes (k polygons)
        (let ((seed *any-seed*) (before (gx-pixels *hand*)))
          (declare (type u64 seed before))
          (setq *by-hand* 1) (any-polygon *hand*) (polygon-gfx *hand* 0)
          (setq *any-seed* seed *by-hand* 0) (any-polygon *rules*) (polygon-gfx *rules* 0)
          (when (= (gx-pixels *hand*) before) (setq empty (+ empty 1)))
          (unless (and (= (box-differs (- *x0* 2) (- *y0* 2) (+ *x1* 2) (+ *y1* 2)) 0) (= (gx-pixels *hand*) (gx-pixels *rules*))
                       (= (gx-draws *hand*) (gx-draws *rules*)))
            (setq wrong (+ wrong 1))
            (when (< wrong 6)
              (host-write-string "differs: polygon ") (host-write-udec k) (host-write-string " of picture ") (host-write-udec i)
              (host-write-string ", POLYGON_ATTR ") (host-write-hex (aref (gx-p-attr *rules*) 0) 8)
              (host-write-string ", TEXIMAGE_PARAM ") (host-write-hex (aref (gx-p-texp *rules*) 0) 8)
              (host-write-string ", pixels ") (host-write-udec (box-differs 0 0 255 191)) (host-newline))
            (same-again))))
      (setq *by-hand* 1) (gx-pass *hand* 1)
      (setq *by-hand* 0) (gx-pass *rules* 1)
      (unless (= (box-differs 0 0 255 191) 0) (setq pictures-wrong (+ pictures-wrong 1)) (same-again)))
    (host-write-udec (* pictures polygons)) (host-write-string " polygons, ") (host-write-udec empty)
    (host-write-string " of them with no pixel drawn: ") (host-write-udec wrong) (host-write-string " differ; pixels ")
    (host-write-udec (gx-pixels *rules*)) (host-write-string ", drawn ") (host-write-udec (gx-draws *rules*)) (host-newline)
    (host-write-udec pictures) (host-write-string " pictures: ") (host-write-udec pictures-wrong) (host-write-string " differ") (host-newline)
    (+ wrong pictures-wrong)))

(define-entry main "main" ()
  (gx-reset *hand*) (gx-init-gfx *hand*) (gx-reset *rules*) (gx-init-gfx *rules*)
  (dotimes (i 262144) (setf (aref *tex-mem* i) (any-below 65536)))
  (dotimes (i 49152) (setf (aref *pal-mem* i) (any-below 65536)))
  (if (= (both-ways 6 90) 0) 0 1))
#-ctil (main)
