;;;; loops.lisp - the VDP1's rules of a pixel (vdp1.lisp) as loops over a line of pixels (src/core/pixelloops.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The kit's build writes out what this defines (src/sys/saturn/machine.cmake, XSPE_MACHINE_LOOPS). A line goes over more than
;;;; one row, so what VDP1-ROW gives a row differs from pixel to pixel in it.

(in-package :isa.satvdp)

(define-pixel-loops vdp1-loops vdp1-pixel :pixel (x y before) :words ((unsigned-byte 64) 8))
