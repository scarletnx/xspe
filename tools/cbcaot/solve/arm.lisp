;;;; arm.lisp - how MOP-SOLVE (src/rec/mopsolv.lisp) runs the ISA of the table mops/arm.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; isa: arm/a32 

(in-package :isa.a32)
(core::mop-solve "arm" :isas (a32)
  :make make-arm :step arm-step :word 32 :order :le :file (arm-r cpu) :data (8 9 10) :addr (11 12)
  :more (7 0 1 2 3 4 5 13) :fix ((cond . 14) (u . 1)))
