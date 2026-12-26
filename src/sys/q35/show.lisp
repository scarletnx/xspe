;;;; show.lisp - the Q35 machine's picture through the presenter: the std VGA's pixels (stdvga.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.q35)

;; src/lib/picture.lisp: the presenter's picture from the VGA's pixels (#xRRGGBBAA), a graphics chip's where it can
(define-picture-show q35-picture (dev.video.vga:vga-shown-size *vga*) (x y) (dev.video.vga:vga-pixel *vga* x y)
  :nodes core::vga-screen-nodes :rows dev.video.vga::vga-rows)
(defun q35-show ()
  (dev.video.vga:vga-picture *vga*)
  (q35-picture))
