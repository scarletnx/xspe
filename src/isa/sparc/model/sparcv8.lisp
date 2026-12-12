;;;; sparcv8.lisp - 32-bit SPARC v8 model (v7 + v8 integer, multiply/divide, PSR/WIM/TBR, FPU).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.sparc)

(defmodel sparcv8 :family sparc :isa sparc
  :doc "SPARC v8: 32-bit big-endian with 1 branch delay slot, register windows (WIM/PSR/TBR), and IEEE 754 FPU"
  :features (:v7 :v8 :v8-only))
