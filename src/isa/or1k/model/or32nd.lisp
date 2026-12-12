;;;; or32nd.lisp - OpenRISC 1000 32-bit no-delay-slot model (ORBIS32 + ORFPX32 + ORFPX64A32).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.or1k)

(defmodel or32nd :family or1k :isa or1k
  :doc "OpenRISC 1000 OR32ND: 32-bit big-endian without branch delay slots, ORBIS32, ORFPX32 and ORFPX64A32"
  :features (:orbis32 :orfpx32 :orfpx64a32))
