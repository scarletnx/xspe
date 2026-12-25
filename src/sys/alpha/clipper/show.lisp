;;;; show.lisp - Alpha Clipper VGA display presentation.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.clipper)

(define-picture-show clipper-show (dev.video.vga:vga-size *vga*) (x y) (dev.video.vga:vga-pixel *vga* x y))
