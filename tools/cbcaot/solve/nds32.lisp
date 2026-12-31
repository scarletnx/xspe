;;;; nds32.lisp - how MOP-SOLVE (src/rec/mopsolv.lisp) runs the ISA of the table mops/nds32.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; isa: nds32 v3a

(in-package :isa.nds32)
(core::mop-solve "nds32" :isas (nds32) :make make-nds32 :step nds-step :word 32 :order :le :file (nds32-r cpu)
  :data (16 17 18) :addr (19 20) :more (0 1 2 3 4 5 31 15))
