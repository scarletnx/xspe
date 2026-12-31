;;;; iq2000.lisp - how MOP-SOLVE (src/rec/mopsolv.lisp) runs the ISA of the table mops/iq2000.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; isa: iq2000 iq2000

(in-package :isa.iq2000)
(core::mop-solve "iq2000" :stop (iq2000-stop cpu) :isas (iq2000) :make make-iq2000 :step iq2000-step
  :word 32 :order :be :file (iq2000-gr cpu) :data (2 3 4) :addr (5 6) :settle 1 :nop (0 0 0 0))
