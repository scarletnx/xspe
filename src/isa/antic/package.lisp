;;;; package.lisp - the ISA.ANTIC package: a line of the picture of ANTIC and GTIA, as instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.antic
  (:use :cl :core)
  (:export #:screen #:make-screen #:screen-memory #:screen-hues #:screen-colours #:screen-x #:screen-y #:screen-kind #:screen-scan
           #:screen-row #:screen-glyphs #:screen-rgb #:screen-insn #:screen-step #:+screen-steps+
           #:+blank+ #:+text+ #:+four+ #:+two+ #:*hue-weights*))
