;;;; or1k.lisp - how MOP-SOLVE (src/rec/mopsolv.lisp) runs the ISA of the table mops/or1k.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; isa: or1k or32

(in-package :isa.or1k)
(core::mop-solve "or1k" :isas (or1k)
  :make make-or1k :step or1k-step :word 32 :order :be :file (or1k-r cpu) :data (13 15 17) :addr (19 21)
  :more (11 3 4 5 6 7 8 1) :settle 1 :nop (#x15 0 0 0))
