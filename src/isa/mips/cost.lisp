;;;; cost.lisp - MIPS instruction cost pricing and GCC-derived MIPS CPU cost models.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; GCC gcc/config/mips/mips.cc, generic.md, 74k.md, r4000.md and 5900.md
;;;; [GCC16] *(unverified)*: MIPS-R4000, MIPS-R5900 (+MMI), MIPS-GCC (default).

(in-package :isa.mips)

(defarchcost mips-r4000 :isa :mips :default nil
  :doc "MIPS R4000 / VR4300 superpipelined in-order MIPS III core derived from GCC gcc/config/mips/mips.cc and r4000.md [GCC16] *(unverified)*"
  :props (:source :gcc :gcc-backend "mips" :gcc-tune "r4000"
          :issue-width 1 :in-order t :load-use-latency 3 :mispredict 3
          :l1i-line 32 :l1d-line 16 :gpr-regs 32 :vector-regs 0
          :features ("mips3" "fpu64"))
  :rows
  (((:alu :shift :setcc) 1 1.0 "ALU") ((:select :carry :bitmanip) 2 2.0 2 "ALU")
   (:bitdeposit 3 3.0 3 "ALU") (:bitcnt 4 4.0 4 "ALU") (:crc 8 8.0 4 "ALU")
   (:mul 10 10.0 "IMUL") (:mulh 20 20.0 "IMUL") (:div32 69 69.0 "IDIV") (:div64 133 133.0 "IDIV")
   (:branch 1 1.0 "BR") (:load 3 1.0 "LSU") (:store 1 1.0 "LSU")
   (:atomic 16 16.0 2 "LSU") (:fence 8 8.0 "LSU")
   (:pause 4 4.0 "SYS") (:timestamp 4 4.0 "COP0") (:libm 30 24.0 16 "FPU")
   ((:fadd :fround :fminmax) 4 3.0 "FPU") (:fmul 8 4.0 "FPU") (:fma 12 7.0 2 "FPU")
   ((:fdiv32 :frcp) 23 23.0 "FPDIV") (:fdiv64 36 36.0 "FPDIV")
   (:fsqrt32 54 54.0 "FPDIV") (:fsqrt64 112 112.0 "FPDIV")
   ((:fcmp :mov-f2i :mov-i2f) 3 1.0 "FPU") ((:fcvt :cvt-i2f) 4 2.0 "FPU") (:cvt-f2i 5 2.0 "FPU")))

(defarchcost mips-r5900 :isa :mips :default nil
  :doc "Sony/Toshiba R5900 Emotion Engine dual-issue MIPS III + 128-bit MMI core derived from GCC gcc/config/mips/mips.cc and 5900.md [GCC16] *(unverified)*"
  :props (:source :gcc :gcc-backend "mips" :gcc-tune "r5900"
          :issue-width 2 :in-order t :load-use-latency 2 :mispredict 5
          :l1i-line 64 :l1d-line 64 :gpr-regs 32 :vector-regs 32
          :features ("mips3" "r5900" "mmi" "fpu-single"))
  :rows
  (((:alu :shift :select :setcc) 1 0.5 "ALU0 ALU1") ((:carry :bitdeposit) 2 1.0 2 "ALU0 ALU1")
   ((:bitcnt :bitmanip) 1 1.0 "ALU0") ((:mul :mulh) 4 1.0 "MAC0 MAC1")
   (:div32 37 37.0 "DIV") (:div64 72 72.0 2 "DIV") (:branch 1 1.0 "BR")
   (:load 2 1.0 "LSU") (:store 1 1.0 "LSU") (:atomic 14 12.0 2 "LSU") (:fence 6 6.0 "LSU")
   (:pause 4 4.0 "SYS") (:timestamp 4 2.0 "COP0") (:crc 6 4.0 4 "ALU0 ALU1") (:libm 22 16.0 16 "FPU")
   ((:fadd :fmul :fma :fround :fminmax :fcvt :cvt-i2f :cvt-f2i) 4 1.0 "FPU")
   ((:fcmp :mov-f2i :mov-i2f) 3 1.0 "FPU")
   ((:fdiv32 :fsqrt32 :frcp) 7 6.0 "FPDIV") (:fdiv64 36 36.0 4 "FPDIV") (:fsqrt64 48 48.0 4 "FPDIV")
   ;; 128-bit MMI multimedia unit on ALU0/ALU1/MAC
   ((:valu :vcmp :vshift) 1 1.0 "MMI") ((:vshuf :vperm) 2 1.0 "MMI")
   ((:vmul :vmul32) 4 2.0 "MAC0 MAC1") (:vload 2 1.0 "LSU") (:vstore 1 1.0 "LSU")))

(defarchcost mips-gcc :isa :mips :default t
  :doc "Generic superscalar MIPS32/MIPS64 (74K-class OoO) core derived from GCC gcc/config/mips/mips.cc, generic.md and 74k.md [GCC16] *(unverified)*"
  :props (:source :gcc :gcc-backend "mips" :gcc-tune "generic/74kc"
          :issue-width 2 :in-order nil :load-use-latency 3 :mispredict 12
          :l1i-line 32 :l1d-line 32 :gpr-regs 32 :vector-regs 0
          :features ("mips32r2" "mips64r2" "fpu64"))
  :rows
  (((:alu :shift :select :setcc :carry :bitcnt :bitmanip :bitdeposit) 1 0.5 "ALU0 ALU1")
   ((:mul :mulh) 5 1.0 "MDU") (:div32 34 32.0 "MDU") (:div64 66 64.0 "MDU")
   (:branch 1 1.0 "BR") (:load 3 1.0 "LSU") (:store 1 1.0 "LSU")
   (:atomic 16 12.0 2 "LSU") (:fence 10 10.0 "LSU")
   (:pause 8 8.0 "SYS") (:timestamp 4 2.0 "COP0") (:crc 3 1.0 "ALU0") (:libm 20 14.0 16 "FPU")
   ((:fadd :fmul :frcp :fround :fminmax :fcmp :fcvt) 4 1.0 "FPU") (:fma 7 1.0 "FPU")
   ((:cvt-i2f :cvt-f2i) 5 1.0 "FPU") ((:mov-f2i :mov-i2f) 3 1.0 "FPU")
   ((:fdiv32 :fsqrt32) 17 14.0 "FPDIV") ((:fdiv64 :fsqrt64) 32 29.0 "FPDIV")))

(def-isa-cost-accessors mips :models-fn mips-models :model-isa-fn mips-model-isa
  :default-model mips-gcc)
