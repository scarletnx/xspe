;;;; r3klv2build.lisp - build model for standalone PS3 LV2 R3000A -> PPC64 micro-benchmark.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

(defmodel build :family build :role :build :machine :ps1 :cpu :r3000a :mode :hle
  :features (:hle :services :mips-bus :ppc-elfv2 :rec-small)
  :abi :mips-o32
  :stack-ram ((#x00000000 . #x200000) (#x80000000 . #x200000) (#xA0000000 . #x200000))
  :code-size 4194304)
