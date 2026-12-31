;;;; ia64.lisp - how MOP-SOLVE (src/rec/mopsolv.lisp) runs the ISA of the table mops/ia64.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; isa: ia64 itanium2

(in-package :isa.ia64)
(core::mop-solve "ia64" :stop (ia64-stop cpu) :isas (ia64) :make make-ia64 :init ((ia64-start cpu 0)) :step ia64-step
  :word 64 :order :le :file (ia64-gr cpu) :data (14 15 16) :addr (17 18) :via (((aref (ia64-br cpu) 6) 6)) :more (12)
  :fix ((qp . 0) (imm6d 0) (imm7b 0 1))
 :only ("add/r1.r2.r3" "sub/r1.r2.r3" "and/r1.r2.r3" "andcm/r1.r2.r3" "or/r1.r2.r3" "xor/r1.r2.r3" "adds" "addl" "or/r1.imm8.r3" "xor/r1.imm8.r3"
        "mov.sptk" "dep.z/r1.r2.cpos6a.len6" "extr.u" "shl" "shr.u" "ld1/r1.mr3" "ld8.mov" "ld8/r1.mr3" "st1/mr3.r2" "st8/mr3.r2" "st1" "st8"
        "br.cond.sptk.many/b2" "br.cond.sptk.few/b2")
 ;; an instruction in a bundle of its own, a stop after it: MII; for the M and I slots, MIB; for a branch
  :units (lambda (isa w)
   (let* ((u (ash w -41)) (x (logand w (1- (ash 1 41)))) (nop #x8000000) (z (case u (1 (list 1 x nop nop)) (0 (list 1 nop x nop)) (3 (list #x11 nop nop x)) (t (list 0 0 0 0))))
          (b (logior (first z) (ash (second z) 5) (ash (third z) 46) (ash (fourth z) 87))))
     (loop for i below 16 collect (ldb (byte 8 (* 8 i)) b)))))
