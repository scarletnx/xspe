;;;; loops.lisp - the VB pixel's rules (pixel.lisp) as loops over a line of pixels (src/core/pixelloops.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The kit's build writes out what this defines (src/sys/vb/machine.cmake, XSPE_MACHINE_LOOPS). A dot's 2 bits lie in a
;;;; byte with those of its column, so the pixels of a line store into bytes of their own.

(in-package :isa.vbvip)

(define-pixel-loops vbpx-loops vbpx :pixel (px sy) :words ((unsigned-byte 64) 5))
