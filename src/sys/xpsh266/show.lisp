;;;; show.lisp - the XPS H266's picture through the presenter: the VGA card's pixels (vgacard.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.xpsh266)

;; src/lib/picture.lisp: the presenter's picture from the VGA's rules (src/isa/vgavid/pixel.lisp)
(define-picture-show xpsh-show-rows (dev.video.vga:vga-size *vga*) (x y) (dev.video.vga:vga-pixel *vga* x y)
  :nodes core::vgavid-screen-nodes :rows dev.video.vga:vga-rows)

(defun xpsh-show ()
  (dev.video.vga:vga-latch-picture *vga*)
  (xpsh-show-rows))
