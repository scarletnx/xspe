;;;; cost.lisp - Motorola 680x0 and ColdFire GCC-derived CPU cost models and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; GCC -mcpu/-march/-mtune models for 68000..68060, CPU32 and ColdFire v1..v4e
;;;; derived from GCC gcc/config/m68k/m68k.cc, m68k-devices.def, m68k.md and
;;;; cf.md [GCC16] *(unverified)*. M68040-GCC is the default for :m68k.
;;;; M68K-INSN-COST / M68K-INSN-COST-UNITS keep their (m insn &optional model) signature.

(in-package :isa.m68k)

(defmacro define-m68k-gcc-models (&body specs)
  `(progn
     ,@(loop for (name cpu arch doc . kw) in specs
             collect
             (destructuring-bind (&key (w 1) (stages 4) (alu 2) (alu-r 2) (sh 4) (br 4)
                                       (ld 4) (ld-r 4) (st 4) (mul 28) (mulh 44) (d32 78) (d64 90)
                                       (bit 8) (bcnt 12) (atom 14) fp soft-div soft-float
                                       (ports '("ALU" "EA")) feat default)
                 kw
               (let ((alu-p (if (> w 1)
                                (format nil "~A ~A" (first ports) (second ports))
                                (first ports)))
                     (ea-p (second ports))
                     (fpu-p (or (third ports) "FPU")))
                 `(defarchcost ,name :isa :m68k :default ,default :src :gcc-rtx
                    :doc ,(format nil "~A derived from GCC gcc/config/m68k/m68k.cc [GCC16] *(unverified)*" doc)
                    :props (:source :gcc :priority :gcc :gcc-backend "m68k"
                            :gcc-cpu ,cpu :gcc-tune ,cpu :arch ,arch
                            :issue-width ,w :in-order t :pipeline-stages ,stages
                            :load-use-latency ,ld :mispredict ,(max 2 stages)
                            :gpr-regs 16 :ports ,ports
                            :cpu-features ,feat :features ,feat)
                    ,@(when soft-div `(:soft-div ,soft-div))
                    ,@(when soft-float `(:soft-float ,soft-float))
                    :rows
                    ((:alu ,alu ,alu-r ,alu-p)
                     (:carry ,alu ,(max 1 alu) ,(first ports))
                     (:shift ,sh ,(if (> w 1) alu-r sh) ,alu-p)
                     ((:setcc :branch) ,br ,(max 1 br) ,(first ports))
                     (:select ,(max 2 (+ alu 1)) ,(max 1 alu) 2 ,alu-p :gcc-est)
                     (:mul ,mul ,mul ,(first ports))
                     (:mulh ,mulh ,mulh ,(if (> mulh 30) 20 1) ,(first ports))
                     ,@(unless soft-div
                         `((:div32 ,d32 ,d32 ,(first ports))
                           (:div64 ,d64 ,d64 ,(if (> d64 46) 24 1) ,(first ports))))
                     ((:bitcnt :bitdeposit) ,bcnt ,bcnt ,(first ports))
                     (:bitmanip ,bit ,bit ,(first ports))
                     (:load ,ld ,ld-r ,ea-p) (:store ,st ,(max 1 st) ,ea-p)
                     (:atomic ,atom ,atom ,ea-p) (:fence ,(max 6 (- atom 2)) ,(max 6 (- atom 2)) ,ea-p :gcc-est)
                     (:pause ,(max 2 (+ alu 1)) ,(max 2 (+ alu 1)) ,(first ports) :gcc-est)
                     (:timestamp ,(max 6 (* alu 3)) ,(max 6 (* alu 3)) ,(first ports) :gcc-est)
                     (:crc ,(* bit 2) ,(* bit 2) 6 ,(first ports) :gcc-est)
                     ,@(when fp
                         (destructuring-bind (fa fa-r fm fm-r fd32 fd64 fsq fcmp mov) fp
                           `((:libm ,(+ fa fd32) ,(+ fa-r fd32) 24 :gcc-est)
                             (:fadd ,fa ,fa-r ,fpu-p) (:fmul ,fm ,fm-r ,fpu-p)
                             (:fma ,(+ fa fm) ,(+ fa-r fm-r) 2 ,fpu-p :gcc-est)
                             (:fdiv32 ,fd32 ,fd32 ,fpu-p) (:fdiv64 ,fd64 ,fd64 ,fpu-p)
                             (:frcp ,fd32 ,fd32 ,fpu-p :gcc-est)
                             ((:fsqrt32 :fsqrt64) ,fsq ,fsq ,fpu-p)
                             ((:fround :fcvt :cvt-i2f :cvt-f2i) ,(+ fa 1) ,fa-r ,fpu-p)
                             (:fminmax ,(+ fa 2) ,(+ fa-r 1) 2 ,fpu-p :gcc-est)
                             (:fcmp ,fcmp ,fcmp ,fpu-p)
                             ((:mov-f2i :mov-i2f) ,mov ,mov ,fpu-p)))))))))))

(define-m68k-gcc-models
  (m68000-gcc "68000" "68000" "Motorola 68000 microcoded 16/32-bit CISC"
   :w 1 :stages 2 :alu 4 :alu-r 4 :sh 8 :br 10 :ld 8 :ld-r 8 :st 8
   :mul 70 :mulh 120 :d32 140 :d64 200 :bit 12 :bcnt 24 :atom 18
   :soft-float (80 110 180 320 200 360 60 36) :feat ("68000"))
  (m68010-gcc "68010" "68010" "Motorola 68010 microcoded CISC (loop mode, VBR)"
   :w 1 :stages 2 :alu 4 :alu-r 4 :sh 6 :br 10 :ld 8 :ld-r 8 :st 8
   :mul 44 :mulh 88 :d32 108 :d64 180 :bit 10 :bcnt 22 :atom 16
   :soft-float (76 100 170 300 190 340 56 34) :feat ("68010" "vbr"))
  (m68020-gcc "68020" "68020" "Motorola 68020 + 68881 FPU 3-stage CISC"
   :w 1 :stages 3 :alu 2 :alu-r 2 :sh 4 :br 6 :ld 4 :ld-r 4 :st 4
   :mul 28 :mulh 44 :d32 78 :d64 90 :bit 8 :bcnt 12 :atom 14
   :ports ("ALU" "EA" "FPU") :fp (51 48 71 68 103 103 107 33 24)
   :feat ("68020" "bitfield" "68881"))
  (m68030-gcc "68030" "68030" "Motorola 68030 + 68882 FPU 3-stage CISC (MMU/cache)"
   :w 1 :stages 3 :alu 2 :alu-r 2 :sh 4 :br 6 :ld 3 :ld-r 3 :st 3
   :mul 28 :mulh 44 :d32 76 :d64 88 :bit 8 :bcnt 12 :atom 14
   :ports ("ALU" "EA" "FPU") :fp (51 48 71 68 103 103 107 33 22)
   :feat ("68030" "bitfield" "68882" "mmu"))
  (m68040-gcc "68040" "68040" "Motorola 68040 6-stage pipelined CISC + on-chip FPU"
   :w 1 :stages 6 :alu 1 :alu-r 1 :sh 2 :br 2 :ld 2 :ld-r 1 :st 1
   :mul 16 :mulh 20 :d32 44 :d64 46 :bit 5 :bcnt 7 :atom 10
   :ports ("IU" "EA" "FPU") :fp (3 3 5 5 38 38 103 3 3) :default t
   :feat ("68040" "bitfield" "fpu" "mmu"))
  (m68060-gcc "68060" "68060" "Motorola 68060 dual-issue superscalar (pOEP/sOEP) + pipelined FPU"
   :w 2 :stages 10 :alu 1 :alu-r 0.5 :sh 1 :br 1 :ld 1 :ld-r 0.5 :st 1
   :mul 2 :mulh 36 :d32 22 :d64 48 :bit 4 :bcnt 6 :atom 10
   :ports ("pOEP" "sOEP" "FPU") :fp (3 1 3 1 37 37 68 1 2)
   :feat ("68060" "bitfield" "fpu" "mmu"))
  (m68k-cpu32-gcc "cpu32" "cpu32" "Motorola CPU32 (68332-class embedded 68020 subset)"
   :w 1 :stages 3 :alu 2 :alu-r 2 :sh 4 :br 6 :ld 4 :ld-r 4 :st 4
   :mul 28 :mulh 44 :d32 76 :d64 88 :bit 8 :bcnt 16 :atom 14
   :soft-float (60 80 140 240 160 280 44 26) :feat ("cpu32" "vbr"))
  (m68k-cfv1-gcc "51qe" "cfv1" "Freescale ColdFire V1 (ISA_A+) 4-stage core"
   :w 1 :stages 4 :alu 1 :alu-r 1 :sh 1 :br 2 :ld 2 :ld-r 1 :st 1
   :mul 3 :mulh 6 :bit 2 :bcnt 4 :atom 8 :soft-div (36 78)
   :soft-float (36 44 82 148 92 164 28 16) :feat ("cf" "cfv1" "isa-aplus"))
  (m68k-cfv2-gcc "5206" "cfv2" "Freescale ColdFire V2 (ISA_A/A+) 4-stage core"
   :w 1 :stages 4 :alu 1 :alu-r 1 :sh 1 :br 2 :ld 2 :ld-r 1 :st 1
   :mul 3 :mulh 6 :d32 35 :d64 72 :bit 2 :bcnt 4 :atom 8
   :soft-float (34 42 78 140 88 156 26 15) :feat ("cf" "cfv2" "isa-a" "hwdiv"))
  (m68k-cfv3-gcc "5307" "cfv3" "Freescale ColdFire V3 (ISA_A/B, EMAC) 6-stage core"
   :w 1 :stages 6 :alu 1 :alu-r 1 :sh 1 :br 2 :ld 2 :ld-r 1 :st 1
   :mul 3 :mulh 6 :d32 35 :d64 72 :bit 2 :bcnt 3 :atom 8
   :soft-float (32 40 74 132 84 148 24 14) :feat ("cf" "cfv3" "isa-a" "emac" "hwdiv"))
  (m68k-cfv4-gcc "5407" "cfv4" "Freescale ColdFire V4 (ISA_B, EMAC) dual-issue core"
   :w 2 :stages 9 :alu 1 :alu-r 0.75 :sh 1 :br 2 :ld 2 :ld-r 1 :st 1
   :mul 3 :mulh 5 :d32 35 :d64 70 :bit 2 :bcnt 3 :atom 8
   :ports ("OEP0" "OEP1") :soft-float (30 38 70 124 80 140 22 14) :feat ("cf" "cfv4" "isa-b" "emac" "hwdiv"))
  (m68k-cfv4e-gcc "5475" "cfv4e" "Freescale ColdFire V4e (ISA_B + FPU + EMAC + MMU) dual-issue core"
   :w 2 :stages 9 :alu 1 :alu-r 0.75 :sh 1 :br 2 :ld 2 :ld-r 1 :st 1
   :mul 3 :mulh 5 :d32 35 :d64 70 :bit 2 :bcnt 3 :atom 8
   :ports ("OEP0" "OEP1" "FPU") :fp (4 2 4 2 23 37 56 2 3)
   :feat ("cf" "cfv4e" "isa-b" "emac" "hwdiv" "cf-fpu" "mmu")))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun m68k-cost-model-for (m)
    "Select the registered GCC-derived 680x0 cost model matching CPU model M."
    (let ((k (if (symbolp m) (intern (symbol-name m) :keyword) m)))
      (case k
        ((:m68000 :m68008 :scc68070) 'm68000-gcc)
        (:m68010 'm68010-gcc)
        (:cpu32 'm68k-cpu32-gcc)
        (:cfv2 'm68k-cfv2-gcc)
        (:cfv3 'm68k-cfv3-gcc)
        (:cfv4 'm68k-cfv4-gcc)
        (:cfv4e 'm68k-cfv4e-gcc)
        ((:m68030 :m68ec030) 'm68030-gcc)
        ((:m68060 :m68ec060 :m68lc060) 'm68060-gcc)
        ((:m68040 :m68ec040 :m68lc040) 'm68040-gcc)
        (otherwise 'm68020-gcc))))

  (defun m68k-insn-cost (m insn &optional model)
    "-> the cost entry of instruction INSN of model M under MODEL (default matches M)."
    (let ((i (if (symbolp insn)
                 (find insn (isa-insn-list (m68k-model-isa m)) :key #'insn-name)
                 insn))
          (cm (or model (m68k-cost-model-for m))))
      (when (and i (insn-body i))
        (let ((core::*isa-context* (insn-isa i)))
          (cost-sem-entry (insn-body i) cm (insn-isa i) i)))))

  (defun m68k-insn-cost-units (m insn &optional model)
    "INSN's price in model M as the matcher sums it (COST-UNITS); nil without semantics."
    (let ((e (m68k-insn-cost m insn model)))
      (and e (cost-units e)))))
