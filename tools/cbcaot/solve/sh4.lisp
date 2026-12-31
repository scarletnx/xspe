;;;; sh4.lisp - how MOP-SOLVE (src/rec/mopsolv.lisp) runs the ISA of the table mops/sh4.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; isa: sh sh4

(in-package :isa.sh)
(core::mop-solve "sh4"
  :stop (sh-stop cpu) :isas (sh4) :make make-sh :step sh4-step :word 32 :order :le :file (sh-r cpu) :data (0 1 2)
  :addr (8 9) :more (3 4 5 6 7 15) :settle 1 :nop (9 0))
