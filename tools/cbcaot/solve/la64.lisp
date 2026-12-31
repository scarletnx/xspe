;;;; la64.lisp - how MOP-SOLVE (src/rec/mopsolv.lisp) runs the ISA of the table mops/la64.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; isa: loongarch la464

(in-package :isa.loongarch)
(core::mop-solve "la64"
  :stop (loongarch-halted cpu) :isas (loongarch) :make make-loongarch :step la-step :word 64 :order :le
  :file (loongarch-r cpu) :data (12 13 14) :addr (15 16) :more (11 4 5 6 7 8 9 3))
