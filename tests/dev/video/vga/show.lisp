;;;; show.lisp - the std VGA of picture.lisp's states shown as a machine with one does (src/sys/q35/show.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :dev.video.vga)

(define-picture-show vga-shown (vga-shown-size *v*) (x y) (vga-pixel *v* x y) :nodes core::vga-screen-nodes :rows vga-rows)
