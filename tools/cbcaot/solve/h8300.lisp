;;;; h8300.lisp - how MOP-SOLVE (src/rec/mopsolv.lisp) runs the ISA of the table mops/h8300.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; isa: h8300 h8300h

(in-package :isa.h8300)
(core::mop-solve "h8300" :stop (h8-stop cpu) :isas (h8300h) :make make-h8-cpu :step h8300h-step :word 32 :order :be
  :file (h8-er cpu) :data (0 1 2) :addr (3 4) :more (5 6 7) :pad 6
  ;; a byte register of 4 bits: 8 and up are the low bytes of ER0 and up
  :fix ((rd 0 1 2 3 4 5 6 7 8 9 10) (rs 0 1 2 3 4 5 6 7 8 9 10)))
