;;;; loops.lisp - the Voodoo pixel's rules (pixel.lisp) as loops over a line of pixels (src/core/pixelloops.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A kit that draws with the reference card names this file in XSPE_MACHINE_LOOPS, and line.lisp after it.

(in-package :isa.voodoo)

(defmacro define-vdpx-loops ()
  (if (> +vd-tmus+ 1)
      '(define-pixel-loops vdpx-loops vdpx :pixel (x sy ir ig ib ia zi depth wf taddr0 taddr1) :words ((unsigned-byte 64) 32))
      '(define-pixel-loops vdpx-loops vdpx :pixel (x sy ir ig ib ia zi depth wf taddr0) :words ((unsigned-byte 64) 32))))
(define-vdpx-loops)
