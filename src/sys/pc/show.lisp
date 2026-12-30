;;;; show.lisp - PC VGA display presentation through the shared presenter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.pc)

(define-picture-show pc-show (dev.video.vga:vga-size *vga*) (x y) (dev.video.vga:vga-pixel *vga* x y))
