;;;; show.lisp - the Q35 machine's picture through the presenter: the std VGA's pixels (stdvga.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.q35)

;; src/lib/picture.lisp: the presenter's picture from the VGA's rules (src/isa/vgavid/pixel.lisp)
(define-picture-show q35-show-rows (dev.video.vga:vga-size *vga*) (x y) (dev.video.vga:vga-pixel *vga* x y)
  :nodes core::vgavid-screen-nodes :rows dev.video.vga:vga-rows)

(defun q35-show ()
  (dev.video.vga:vga-latch-picture *vga*)
  (q35-show-rows))
