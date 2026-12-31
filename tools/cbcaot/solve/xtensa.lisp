;;;; xtensa.lisp - how MOP-SOLVE (src/rec/mopsolv.lisp) runs the ISA of the table mops/xtensa.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; isa: xtensa lx106

(in-package :isa.xtensa)
(core::mop-solve "xtensa" :stop (xtensa-stop cpu) :isas (xtensa) :make make-xtensa :step xtensa-step
  :word 32 :order :le :file (xtensa-ar cpu) :data (10 11 12) :addr (13 14) :more (2 6 3 4 5 8 9 1))
