;;;; ppc32.lisp - how MOP-SOLVE (src/rec/mopsolv.lisp) runs the ISA of the table mops/ppc32.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; isa: ppc gekko

(in-package :isa.ppc)
(core::mop-solve "ppc32" :isas (ppu)
  :make make-ppu :step ppu-step :word 32 :order :be :file (ppu-gpr cpu) :data (9 10 11) :addr (12 13)
  :via (((ppu-ctr cpu) 9)) :fix ((bo . 20) (spr 288 9)) :more (0 3 4 5 6 7 8 1))
