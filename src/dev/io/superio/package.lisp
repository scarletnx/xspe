;;;; package.lisp - the DEV.IO.SUPERIO package: super I/Os, described with DEFCHIP (src/dev/bus/chipset/chip.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :dev.io.superio
  (:use :cl :core :lib)
  (:import-from :dev.bus.chipset #:defchip))
