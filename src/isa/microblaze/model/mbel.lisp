;;;; mbel.lisp - Little-endian MicroBlaze model (full ISA: barrel, mul, div, pcmp, rev, fpu).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.microblaze)

(defmodel mbel :family microblaze :isa microblaze :endian :little
  :doc "MicroBlaze little-endian (all 146 instructions: base, barrel, mul, div, pcmp, rev, FPU)"
  :features (:base :barrel :mul :div :pcmp :rev :fpu :little-endian))
