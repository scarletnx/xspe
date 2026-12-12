;;;; tilepro.lisp - Tilera TILEPro 32-bit VLIW model (all 208 canonical instructions).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.tile)

(defmodel tilepro :family tile :isa (tile-x0 tile-x1 tile-y0 tile-y1 tile-y2)
  :doc "Tilera TILEPro 32-bit 3-issue VLIW architecture (X0/X1 and Y0/Y1/Y2 bundles, SIMD, TNS atomic)"
  :features (:tilepro))
