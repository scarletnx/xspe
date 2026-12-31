;;;; frv.lisp - how MOP-SOLVE (src/rec/mopsolv.lisp) runs the ISA of the table mops/frv.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; isa: frv fr400

(in-package :isa.frv)
(core::mop-solve "frv"
  ;; the accumulators are not the program's
  :without ("smu" "smass" "smsss") :isas (frv) :make make-frv :step frv-step :word 32 :order :be :file (frv-gr cpu)
  :data (4 5 6) :addr (14 15) :more (7 8 9 10 11 12 13 1))
