;;;; sparcv9.lisp - 64-bit SPARC v9 model (v7 + v8 + v9 64-bit, XCC, BPcc/BPr, MOVcc/MOVr, POPC, CASA/CASXA, 32-double FPU).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.sparc)

(defmodel sparcv9 :family sparc :isa sparc
  :doc "SPARC v9: 64-bit big-endian with 1 branch delay slot, register windows (CANSAVE/CANRESTORE), XCC, and 32-double IEEE 754 FPU"
  :features (:v7 :v8 :v9))
