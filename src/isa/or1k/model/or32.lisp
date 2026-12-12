;;;; or32.lisp - OpenRISC 1000 32-bit model with branch delay slot (ORBIS32 + ORFPX32 + ORFPX64A32).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.or1k)

(defmodel or32 :family or1k :isa or1k
  :doc "OpenRISC 1000 OR32: 32-bit big-endian with 1 branch delay slot, ORBIS32, ORFPX32 and ORFPX64A32"
  :features (:orbis32 :orfpx32 :orfpx64a32 :delay-slot))
