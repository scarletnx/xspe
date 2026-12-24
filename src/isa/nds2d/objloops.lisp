;;;; objloops.lisp - the rules of an object's pixel (objpixel.lisp) as loops over a line of pixels
;;;; (src/core/pixelloops.lisp). No machine draws by them yet, so the tests alone load them.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.nds2d)

(define-pixel-loops p2o-loops p2o :pixel (px k dx tx ty colour cur-col cur-prio cur-kind cur-alpha cur-win)
  :words ((unsigned-byte 64) 8))
