;;;; arc.lisp - how MOP-SOLVE (src/rec/mopsolv.lisp) runs the ISA of the table mops/arc.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; isa: arc arc700

(in-package :isa.arc)
(core::mop-solve "arc" :only ("add-rrr" "sub-rrr" "and-rrr" "or-rrr" "xor-rrr" "add-rrl" "or-rrl" "xor-rrl"
         "and-rrl" "mov-rl" "mov-rr" "asl-rri" "lsr-rri" "asl-rrr" "lsr-rrr" "ld-rr"
         "ld-rri" "st-rr" "st-rri" "j-r" "mov-rr-2" "mov-rl-2" "mov-ri" "add-rri"
         "sub-rri") :pad 4 :isas (arc32) :make make-arc :step arc-step :word 32 :order :le :file (arc-gpr cpu)
  :data (12 13 14) :addr (15 16)
  ;; no flags set, no write back, no condition: a register's number is in two fields, and all its settings are tried
  :fix ((ff . 0) (aa . 0) (di . 0) (cc . 0))
  :units (lambda (isa w) (if (= 16 (core::isa-word-bits (core::find-isa isa))) (list (ldb (byte 8 0) w) (ldb (byte 8 8) w)) (list (ldb (byte 8 16) w) (ldb (byte 8 24) w) (ldb (byte 8 0) w) (ldb (byte 8 8) w)))))
