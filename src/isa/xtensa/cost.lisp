;;;; cost.lisp - Tensilica Xtensa GCC-derived CPU cost models and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; GCC Xtensa core/ABI models (lx6, lx7, call0, windowed) derived from GCC
;;;; gcc/config/xtensa/xtensa.cc and xtensa.md [GCC16] *(unverified)*.

(in-package :isa.xtensa)

(defmacro define-xtensa-gcc-models (&body specs)
  `(progn
     ,@(loop for (name cpu arch doc . kw) in specs
             collect
             (destructuring-bind (&key (stages 5) (regs 32) (ld 2) (mp 2) (mul 2) (mulh 3)
                                       div32 fpu (fd64 32) soft-div soft-float feat default)
                 kw
               `(defarchcost ,name :isa :xtensa :default ,default :src :gcc-md
                  :doc ,(format nil "~A derived from GCC gcc/config/xtensa/xtensa.cc [GCC16] *(unverified)*" doc)
                  :props (:source :gcc :priority :gcc :gcc-backend "xtensa"
                          :gcc-cpu ,cpu :gcc-tune ,cpu :arch ,arch
                          :issue-width 1 :in-order t :pipeline-stages ,stages
                          :load-use-latency ,ld :mispredict ,mp :gpr-regs ,regs
                          :ports ("ALU" "MUL" "DIV" "LSU" "BR" "FPU")
                          :cpu-features ,feat :features ,feat)
                  ,@(when soft-div `(:soft-div ,soft-div))
                  ,@(when soft-float `(:soft-float ,soft-float))
                  :rows
                  (((:alu :shift :select :setcc :bitcnt :bitmanip) 1 1 "ALU")
                   (:carry 2 1 "ALU" :gcc-est) (:bitdeposit 2 2 2 "ALU" :gcc-est)
                   (:pause 1 1 "ALU" :gcc-est) (:timestamp 2 1 "ALU")
                   (:crc 8 6 4 "ALU" :gcc-est)
                   (:mul ,mul 1 "MUL") (:mulh ,mulh 1 "MUL")
                   ,@(when div32
                       `((:div32 ,div32 ,div32 "DIV")
                         (:div64 ,(+ (* div32 2) 4) ,(* div32 2) 48 "DIV" :gcc-rtx)))
                   (:branch 2 1 "BR") (:load ,ld 1 "LSU") (:store 1 1 "LSU")
                   (:atomic 6 4 "LSU" :gcc-est) (:fence 5 5 "LSU")
                   ,@(when fpu
                       `((:libm 38 30 24 :gcc-est)
                         ((:fadd :fmul :fma) 4 1 "FPU")
                         ((:fround :fcvt :cvt-i2f :cvt-f2i) 3 1 "FPU")
                         (:fminmax 3 1 "FPU" :gcc-est)
                         ((:frcp :fcmp :mov-f2i :mov-i2f) 2 1 "FPU")
                         (:fdiv32 16 12 8 "FPU" :gcc-rtx)
                         (:fdiv64 ,fd64 ,(max 1 (- fd64 8)) 14 "FPU" :gcc-rtx)
                         (:fsqrt32 18 14 9 "FPU" :gcc-rtx)
                         (:fsqrt64 ,(+ fd64 4) ,(max 1 (- fd64 4)) 16 "FPU" :gcc-rtx)))))))))

(define-xtensa-gcc-models
  (xtensa-lx6-gcc "lx6" "lx6" "Tensilica Xtensa LX6 (5-stage windowed + single FPU)"
   :stages 5 :regs 64 :ld 2 :mp 2 :mul 2 :mulh 3 :div32 32 :fpu t :fd64 32 :default t
   :feat ("xtensa" "lx6" "windowed" "density" "loop" "mul32" "div32" "fp"))
  (xtensa-lx7-gcc "lx7" "lx7" "Tensilica Xtensa LX7 (7-stage windowed + single/double FPU)"
   :stages 7 :regs 64 :ld 2 :mp 3 :mul 2 :mulh 3 :div32 32 :fpu t :fd64 28
   :feat ("xtensa" "lx7" "windowed" "density" "loop" "mul32" "div32" "fp" "dfp"))
  (xtensa-call0-gcc "call0" "call0" "Tensilica Xtensa CALL0 ABI (5-stage flat 16-reg, soft-float)"
   :stages 5 :regs 16 :ld 2 :mp 2 :mul 4 :mulh 8 :soft-div (36 76)
   :soft-float (30 36 64 118 72 130 22 12)
   :feat ("xtensa" "call0" "density"))
  (xtensa-windowed-gcc "windowed" "windowed" "Tensilica Xtensa windowed ABI (5-stage, 32-reg + single FPU)"
   :stages 5 :regs 32 :ld 2 :mp 2 :mul 2 :mulh 3 :soft-div (36 76) :fpu t :fd64 36
   :feat ("xtensa" "windowed" "density" "loop" "mul32" "fp")))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (def-isa-cost-accessors xtensa :isas xtensa :default-model xtensa-lx6-gcc))
