;;;; compose.lisp - the GBA's E2D-COMPOSE: a line by the rules of a pixel (src/isa/nds2d/lines.lisp) over a copy of
;;;; the backgrounds' VRAM and palette, taken for each line: no writer of this machine marks what it wrote.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.gba)

(defvar *compose* (isa.nds2d:make-p2))
(define-run-variables *compose*)        ; filled again for each line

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
