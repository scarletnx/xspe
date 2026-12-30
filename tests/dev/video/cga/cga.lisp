;;;; cga.lisp - tests of the CGA and MDA: ports, memory, status, text cells.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :dev.video.cga)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(let ((c (make-cga)))
  (cga-reset c)
  (check "the CGA's window" (list (cga-window-p c #xB8000) (cga-window-p c #xB0000)) '(t nil))
  (cga-port-write c #x3D8 #x29)
  (check "80 columns of text" (list (cga-cols c) (cga-text-p c)) '(80 t))
  (cga-port-write c #x3D4 13) (cga-port-write c #x3D5 80)            ; the 6845 starts at the second line
  (cga-mem-write c #xB80A2 65) (cga-mem-write c #xB80A3 #x1E)
  (check "a cell after the start address" (cga-cell c 1 0) #x1E41)
  (check "the memory repeats after 16 KiB" (cga-mem-read c #xBC0A2) 65)
  (cga-port-write c #x3D4 14) (cga-port-write c #x3D5 7)
  (check "the cursor's register reads back" (cga-port-read c #x3D5) 7)
  (setf (cga-now c) 0)
  (check "in the picture" (logand (cga-port-read c #x3DA) 9) 0)
  (setf (cga-now c) (* 1019 230))
  (check "in the vertical sync" (logand (cga-port-read c #x3DA) 9) 9)
  (cga-port-write c #x3D8 #x1A)
  (check "640 x 200 dots" (cga-text-p c) nil))

(let ((c (make-cga :mono 1)))
  (cga-reset c)
  (check "the MDA's window and ports" (list (cga-window-p c #xB0000) (cga-port-p c #x3BA) (cga-port-p c #x3DA)) '(t t nil))
  (check "80 columns" (cga-cols c) 80))
