;;;; rx.lisp - how MOP-SOLVE (src/rec/mopsolv.lisp) runs the ISA of the table mops/rx.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; isa: rx rxv1

(in-package :isa.rx)
(core::mop-solve "rx" :stop (rx-stop cpu)
  :only ("add_irr.0" "add_irr.1" "add_mr.0" "add_rrr" "sub_ir" "sub_mr.0" "sub_rrr" "and_ir.0"
         "and_ir.1" "and_mr.0" "and_rrr" "or_ir.0" "or_ir.1" "or_mr.0" "or_rrr" "xor_ir"
         "xor_mr.0" "not_rr.0" "neg_rr.0" "shll_irr.0" "shll_irr.1" "shlr_irr.0" "shlr_irr.1" "mov_rm.0"
         "mov_rm.1" "mov_rm.2" "mov_mr.0" "mov_mr.1" "mov_mr.2" "mov_ir.0" "mov_ir.1" "mov_ir.2" "mov_mm.0" "movu_mr.0"
         "movu_mr.1" "movu_rr" "jmp") :isas (rxv1) :make make-rx :step rxv1-step :word 32 :order :le :file (rx-r cpu)
  :data (1 2 3) :addr (4 5) :pad 4)
