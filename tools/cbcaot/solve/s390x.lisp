;;;; s390x.lisp - how MOP-SOLVE (src/rec/mopsolv.lisp) runs the ISA of the table mops/s390x.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; isa: s390 zarch

(in-package :isa.s390)
(core::mop-solve "s390x" :stop (s390-stop cpu) :isas (zarch-16 zarch-32 zarch-48) :make make-s390 :step zarch-step
  :word 64 :order :be :file (s390-g cpu) :data (8 9 10) :addr (11 12) :more (1 2 3 4 5 6 7 15)
  :init ((zarch-start cpu 0)))
