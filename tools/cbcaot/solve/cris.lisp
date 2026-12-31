;;;; cris.lisp - how MOP-SOLVE (src/rec/mopsolv.lisp) runs the ISA of the table mops/cris.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; isa: cris crisv10

(in-package :isa.cris)
(core::mop-solve "cris" :stop (cris-halted cpu)
  ;; their constants are 0 to 63: the additions of a long one take the negative ones too
  :without ("addq" "subq") :isas (cris) :make make-cris :step cris-step :word 32 :order :le :file (cris-r cpu)
  :data (1 2 3) :addr (4 5) :more (9 10 11 12 13 14)
  ;; the constant after the instruction: 1 is tried too, for adding 0 shows nothing
  :tail ((0 1)) :pad 3
  ;; the sizes there are
  :fix ((m 0 1 2)))
