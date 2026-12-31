;;;; lm32.lisp - how MOP-SOLVE (src/rec/mopsolv.lisp) runs the ISA of the table mops/lm32.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; isa: lm32 lm32

(in-package :isa.lm32)
(core::mop-solve "lm32" :isas (lm32) :make make-lm32 :step lm32-step :word 32 :order :be :file (lm32-r cpu)
  :data (9 10 11) :addr (12 13) :more (8 1 2 3 4 5 6 28))
