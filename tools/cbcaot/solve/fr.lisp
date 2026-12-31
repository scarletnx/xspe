;;;; fr.lisp - how MOP-SOLVE (src/rec/mopsolv.lisp) runs the ISA of the table mops/fr.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; isa: fr fr60

(in-package :isa.fr)
(core::mop-solve "fr" :stop (fr-stop cpu) :isas (fr) :make make-fr :step fr-step :word 32 :order :be :file (fr-r cpu)
  :data (0 1 2) :addr (3 4) :pad 4)
