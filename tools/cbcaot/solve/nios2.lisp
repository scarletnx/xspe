;;;; nios2.lisp - how MOP-SOLVE (src/rec/mopsolv.lisp) runs the ISA of the table mops/nios2.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; isa: nios2 r1

(in-package :isa.nios2)
(core::mop-solve "nios2" :stop (nios2-stop cpu) :isas (r1-i32) :make make-nios2 :step r1-step :word 32 :order :le
  :file (nios2-r cpu) :data (10 11 12) :addr (13 14) :more (2 4 5 6 7 8 9 27))
