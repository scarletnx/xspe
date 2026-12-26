;;;; loops.lisp - the transfer's places and colour (xfer.lisp) as loops over a line of pixels (src/core/pixelloops.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The kit's build writes out what this defines (src/sys/ctr/machine.cmake, XSPE_MACHINE_LOOPS).  A line's places come
;;;; first, the machine reads the source pixels there, then the colours.

(in-package :isa.ctrxfer)

(define-pixel-loops xfer-at-loops xfer-at :pixel (x y) :words ((unsigned-byte 32) 8))
(define-pixel-loops xfer-loops xfer :pixel (raw0 raw1 raw2 raw3) :words ((unsigned-byte 32) 8))
