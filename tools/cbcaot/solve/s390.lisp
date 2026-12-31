;;;; s390.lisp - how MOP-SOLVE (src/rec/mopsolv.lisp) runs the ISA of the table mops/s390.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; isa: s390 esa390

(in-package :isa.s390)
(core::mop-solve "s390" :stop (s390-stop cpu) :isas (esa390-16 esa390-32 esa390-48) :make make-s390 :step esa390-step
  :only ("srl" "sll" "lr" "ar" "sr" "or" "xr" "nr" "st" "l" "stc" "ic" "ahi" "lhi" "bcr" "la") :word 32 :order :be
  :file (s390-g cpu) :data (8 9 10) :addr (11 12) :abits 31 :more (1 2 3 4 5 6 7 15) :init ((esa390-start cpu 0)))
