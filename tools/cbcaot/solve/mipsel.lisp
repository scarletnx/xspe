;;;; mipsel.lisp - how MOP-SOLVE (src/rec/mopsolv.lisp) runs the ISA of the table mops/mipsel.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; isa: mips r3000a

(in-package :isa.mips)
(core::mop-solve "mipsel" :isas (r3000a)
  :make make-mips :step r3000a-step :word 32 :order :le :file (mips-gpr cpu) :data (12 13 14) :addr (15 24)
  :more (2 4 5 6 7 8 9 29) :settle 1 :nop (0 0 0 0))
