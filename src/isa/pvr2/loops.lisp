;;;; loops.lisp - the PowerVR2's rules of a pixel (pixel.lisp) as loops over a line of pixels (src/core/pixelloops.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The kit's build writes out what this defines (src/sys/dreamcast/machine.cmake, XSPE_MACHINE_LOOPS). A line goes over more
;;;; than one row, so what PV-ROW gives a row differs from pixel to pixel in it. TARGET and VRAM are one memory under two names,
;;;; taken for memories apart: PV-PIXELS (line.lisp) looks at that before a triangle is drawn so.

(in-package :isa.pvr2)

(define-pixel-loops pv-loops pv-pixel :pixel (x y ry) :words ((unsigned-byte 64) 24) :apart (vram target))
