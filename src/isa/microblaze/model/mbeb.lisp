;;;; mbeb.lisp - Big-endian MicroBlaze model (full ISA: barrel, mul, div, pcmp, rev, fpu).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.microblaze)

(defmodel mbeb :family microblaze :isa microblaze :endian :big
  :doc "MicroBlaze big-endian (all 146 instructions: base, barrel, mul, div, pcmp, rev, FPU)"
  :features (:base :barrel :mul :div :pcmp :rev :fpu :big-endian))
