;;;; mips64.lisp - how MOP-SOLVE (src/rec/mopsolv.lisp) runs the ISA of the table mops/mips64.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; isa: mips octeon

(in-package :isa.mips)
(core::mop-solve "mips64" :isas (octeon) :make make-mips :step octeon-step :word 64 :order :be :file (mips-gpr cpu)
  :data (12 13 14) :addr (15 24)
  :only ("daddu" "dsubu" "and" "or" "xor" "daddiu" "ori" "xori" "lui" "dsll" "dsrl" "dsll32" "dsrl32" "ld" "sd" "lbu" "sb" "jr")
  :more (2 4 5 6 7 8 9 29) :settle 1 :nop (0 0 0 0))
