;;;; cost.lisp - Synopsys ARC GCC-derived CPU cost models and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; GCC -mcpu models for Synopsys ARC (arc600, arc601, arc700, arcem, archs,
;;;; hs34, hs38, hs4x) derived from GCC gcc/config/arc/arc.cc, arc-cpus.def,
;;;; arc600.md, arc700.md, arcem.md and archs.md [GCC16] *(unverified)*.

(in-package :isa.arc)

(defmacro define-arc-gcc-models (&body specs)
  `(progn
     ,@(loop for (name cpu arch doc . kw) in specs
             collect
             (destructuring-bind (&key (w 1) (ld 3) (mp 5) (sh 1) (mul 3) (mul-r 1)
                                       div32 fpu soft-div soft-float feat default)
                 kw
               (let ((alu-r (if (>= w 2) 0.5 1.0))
                     (alu-p (if (>= w 2) "ALU0 ALU1" "ALU0")))
                 `(defarchcost ,name :isa :arc :default ,default
                    :doc ,(format nil "~A derived from GCC gcc/config/arc/arc.cc [GCC16] *(unverified)*" doc)
                    :props (:source :gcc :priority :gcc :gcc-backend "arc"
                            :gcc-cpu ,cpu :gcc-tune ,cpu :arch ,arch
                            :issue-width ,w :dispatch ,w :in-order t :gpr-regs 32
                            :load-use-latency ,ld :mispredict ,mp :taken-branch-penalty 1
                            :ports ("ALU0" "ALU1" "MEM" "MUL" "DIV" "BR")
                            :cpu-features ,feat :features ,feat)
                    ,@(when soft-div `(:soft-div ,soft-div))
                    ,@(when soft-float `(:soft-float ,soft-float))
                    :rows
                    (((:alu :select) 1 ,alu-r ,alu-p)
                     (:shift ,sh ,sh "ALU0")
                     ((:setcc :carry :bitcnt :bitmanip) 1 1 "ALU0")
                     ((:mul :mulh) ,mul ,mul-r "MUL")
                     ,@(when div32
                         `((:div32 ,div32 ,div32 "DIV")
                           (:div64 ,(* div32 3) ,(* div32 3) 16 :gcc-soft)))
                     (:bitdeposit 3 2 3 ,alu-p) (:branch 1 1 "BR")
                     (:load ,ld 1 "MEM") (:store 1 1 "MEM")
                     (:atomic 6 4 2 "MEM") (:fence 4 4 "MEM")
                     (:timestamp 4 2 "MEM") (:pause 4 4)
                     (:crc 8 6 6 ,alu-p :gcc-soft)
                     ,@(when fpu
                         `((:libm 40 32 20 :gcc-soft)
                           ((:fadd :fround :fcvt :cvt-i2f :cvt-f2i) 4 1 "ALU0")
                           (:fmul 4 1 "MUL") (:fma 5 1 "MUL")
                           ((:fdiv32 :fsqrt32) 15 15 "DIV")
                           ((:fdiv64 :fsqrt64) 28 28 "DIV")
                           (:frcp 8 8 4 "DIV")
                           ((:fminmax :fcmp :mov-f2i :mov-i2f) 2 1 "ALU0"))))))))))

(define-arc-gcc-models
  (arc600-gcc "arc600" "arc600" "Synopsys ARC 600 (5-stage ARCompact + barrel shifter)"
   :w 1 :ld 3 :mp 3 :sh 1 :mul 4 :mul-r 2 :soft-div (36 78)
   :soft-float (32 38 68 124 76 138 24 14) :feat ("arcompact" "arc600" "bshift"))
  (arc601-gcc "arc601" "arc601" "Synopsys ARC 601 (5-stage ARCompact, no barrel shifter)"
   :w 1 :ld 3 :mp 3 :sh 4 :mul 4 :mul-r 2 :soft-div (38 82)
   :soft-float (36 42 74 134 82 148 26 15) :feat ("arcompact" "arc601"))
  (arc700-gcc "arc700" "arc700" "Synopsys ARC 700 (7-stage ARCompact + 32x32 mpy)"
   :w 1 :ld 3 :mp 6 :sh 1 :mul 5 :mul-r 1 :soft-div (34 72)
   :soft-float (30 34 62 114 68 126 22 12) :feat ("arcompact" "arc700" "bshift" "mpy"))
  (arcem-gcc "arcem" "arcem" "Synopsys ARC EM (3-stage ARCv2 embedded)"
   :w 1 :ld 2 :mp 2 :sh 1 :mul 2 :mul-r 1 :div32 16
   :soft-float (28 32 58 106 64 118 20 12) :feat ("arcv2" "arcem" "bshift" "mpy" "divrem"))
  (archs-gcc "archs" "archs" "Synopsys ARC HS (10-stage 2-wide ARCv2 + FPU)"
   :w 2 :ld 3 :mp 5 :sh 1 :mul 3 :mul-r 1 :div32 12 :fpu t
   :feat ("arcv2" "archs" "bshift" "mpy" "divrem" "ll64" "fpu"))
  (archs34-gcc "hs34" "archs" "Synopsys ARC HS34 (10-stage 1-wide ARCv2)"
   :w 1 :ld 3 :mp 5 :sh 1 :mul 3 :mul-r 1 :div32 12
   :soft-float (26 30 56 102 62 114 20 12) :feat ("arcv2" "archs" "hs34" "bshift" "mpy" "divrem"))
  (archs38-gcc "hs38" "archs" "Synopsys ARC HS38 (10-stage 2-wide ARCv2 Linux/MMU + FPU)"
   :w 2 :ld 3 :mp 5 :sh 1 :mul 3 :mul-r 1 :div32 12 :fpu t
   :feat ("arcv2" "archs" "hs38" "bshift" "mpy" "divrem" "ll64" "fpu" "mmu"))
  (archs4x-gcc "hs4x" "archs" "Synopsys ARC HS4x (12-stage dual-issue ARCv2 + FPU)"
   :w 2 :ld 3 :mp 6 :sh 1 :mul 3 :mul-r 1 :div32 10 :fpu t
   :feat ("arcv2" "archs" "hs4x" "bshift" "mpy" "divrem" "ll64" "fpu" "mmu"))
  (arc-gcc "archs" "archs" "Synopsys ARC HS/700 default 32-bit RISC core"
   :w 2 :ld 3 :mp 5 :sh 1 :mul 3 :mul-r 1 :div32 12 :fpu t :default t
   :feat ("arcv2" "archs" "bshift" "mpy" "divrem" "ll64" "fpu")))

(def-isa-cost-accessors arc :isas (arc32 arc16) :default-model arc-gcc)
