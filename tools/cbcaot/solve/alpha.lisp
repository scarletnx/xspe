;;;; alpha.lisp - how MOP-SOLVE (src/rec/mopsolv.lisp) runs the ISA of the table mops/alpha.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; isa: alpha ev6

(in-package :isa.alpha)
(core::mop-solve "alpha" :isas (ev6)
  :make make-alpha :step ev6-step :word 64 :order :le
  :file (alpha-r cpu)
  :data (1 2 3) :addr (4 5) :more (0 16 17 18 19 20 21 30))
