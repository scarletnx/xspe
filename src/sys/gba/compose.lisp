;;;; compose.lisp - the GBA's E2D-COMPOSE and E2D-DRAW-OBJECTS: a line and its objects by the rules of a pixel
;;;; (src/isa/nds2d/lines.lisp, objlines.lisp) over copies of the VRAM and palettes, taken for each line: no writer of this
;;;; machine marks what it wrote.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.gba)

(defvar *compose* (isa.nds2d:make-p2))
(defvar *objects* (isa.nds2d:make-p2o))
(define-run-variables *compose* *objects*)  ; filled again for each line

(defun isa.nds2d:e2d-compose (e line)
  "line LINE composed into E2D-SHOWN"
  (declare (type isa.nds2d:e2d e) (type u32 line))
  (let ((vram (isa.nds2d:p2-vram *compose*)) (palette (isa.nds2d:p2-palette *compose*)))
    ;; 96 KiB, and above them the last 32 KiB again, as E2D-VRAM reads them
    (dotimes (i 49152) (setf (aref vram i) (mem-rd 16 (+ +vram-base+ (* 2 i)))))
    (dotimes (i 16384) (setf (aref vram (+ 49152 i)) (aref vram (+ 32768 i))))
    (dotimes (i 256) (setf (aref palette i) (mem-rd 16 (+ +pal-base+ (* 2 i)))))
    (isa.nds2d:p2-compose *compose* e line))
  nil)

(defun isa.nds2d:e2d-draw-objects (e line)
  "the objects' line LINE"
  (declare (type isa.nds2d:e2d e) (type u32 line))
  (let ((vram (isa.nds2d:p2o-ovram *objects*)) (palette (isa.nds2d:p2o-opal *objects*)))
    ;; the objects' 32 KiB at 06010000h, and again above, as E2D-VRAM reads them
    (dotimes (i 16384) (setf (aref vram i) (mem-rd 16 (+ +vram-base+ #x10000 (* 2 i)))))
    (dotimes (i 16384) (setf (aref vram (+ 16384 i)) (aref vram i)))
    (dotimes (i 256) (setf (aref palette i) (mem-rd 16 (+ +pal-base+ #x200 (* 2 i)))))
    (isa.nds2d:p2o-line *objects* e line))
  nil)
