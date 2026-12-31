;;;; epiphany.lisp - how MOP-SOLVE (src/rec/mopsolv.lisp) runs the ISA of the table mops/epiphany.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; isa: epiphany epiphany32

(in-package :isa.epiphany)
(core::mop-solve "epiphany" :stop (ep-stop cpu) :isas (epiphany32) :make make-epiphany :step epiphany32-step
  :word 32 :order :le :file (ep-r cpu) :data (0 1 2) :addr (3 4)
  ;; an instruction's operands are in its encoding's :FIELDS, the low 3 bits of a register at one place in all; the
  ;; high 3 bits stay 0
  :fields (lambda (i)
            (let ((e (ep-find-enc (insn-name i))))
              (loop for f in (and e (epe-fields e))
                    for x = (case f
                              ((:f-rd :f-rd6) '(rd 13 3)) ((:f-rn :f-rn6 :f-sn :f-sn6) '(rn 10 3)) ((:f-rm :f-rm6) '(rm 7 3))
                              ((:f-imm8 :f-imm16) '(imm 5 8)) (:f-shift '(shift 5 5))
                              ((:f-disp3 :f-disp11 :f-sdisp3 :f-sdisp11) '(disp 7 3)))
                    when x collect x))) :fix ((disp 0 1)))
