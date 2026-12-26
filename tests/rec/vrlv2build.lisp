;;;; vrlv2build.lisp - build model for standalone PS3 LV2 VR4300 -> PPC64 micro-benchmark.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

(defmodel build :family build :role :build :machine :n64 :cpu :vr4300 :mode :hle
  :features (:hle :mips-bus :ppc-elfv2 :rec-small)
  :code-size 4194304)
