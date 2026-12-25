;;;; cost.lisp - MIPS instruction cost pricing and GCC-derived MIPS CPU cost models.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Registers declarative GCC-derived MIPS cost models via DEFARCHCOST
;;;; (without clobbering *COST-CPU*), derived from GCC's
;;;; gcc/config/mips/mips.cc, generic.md, 74k.md, r4000.md and 5900.md
;;;; [GCC16] *(unverified)*:
;;;;   - MIPS-R4000 : MIPS III R4000/VR4300 superpipelined in-order scalar core
;;;;   - MIPS-R5900 : Sony/Toshiba R5900 Emotion Engine dual-issue core + MMI
;;;;   - MIPS-GCC   : generic superscalar MIPS32/MIPS64 (74K-class) core (default)

(in-package :isa.mips)

(defarchcost mips-r4000 :isa :mips :unit :cycle :default nil
  :doc "MIPS R4000 / VR4300 superpipelined in-order MIPS III core derived from GCC gcc/config/mips/mips.cc and r4000.md [GCC16] *(unverified)*"
  :props (:source :gcc :gcc-backend "mips" :gcc-tune "r4000"
          :issue-width 1 :in-order t :load-use-latency 3 :mispredict 3
          :l1i-line 32 :l1d-line 16 :gpr-regs 32 :vector-regs 0
          :features ("mips3" "fpu64"))
  :rows
  ((:alu        (:x 1   1.0   1 "ALU"   :gcc))
   (:shift      (:x 1   1.0   1 "ALU"   :gcc))
   (:mul        (:x 10  10.0  1 "IMUL"  :gcc))
   (:mulh       (:x 20  20.0  1 "IMUL"  :gcc))
   (:div32      (:x 69  69.0  1 "IDIV"  :gcc))
   (:div64      (:x 133 133.0 1 "IDIV"  :gcc))
   (:select     (:x 2   2.0   2 "ALU"   :gcc))
   (:setcc      (:x 1   1.0   1 "ALU"   :gcc))
   (:carry      (:x 2   2.0   2 "ALU"   :gcc))
   (:bitcnt     (:x 4   4.0   4 "ALU"   :gcc))
   (:bitmanip   (:x 2   2.0   2 "ALU"   :gcc))
   (:bitdeposit (:x 3   3.0   3 "ALU"   :gcc))
   (:branch     (:x 1   1.0   1 "BR"    :gcc))
   (:load       (:x 3   1.0   1 "LSU"   :gcc))
   (:store      (:x 1   1.0   1 "LSU"   :gcc))
   (:atomic     (:x 16  16.0  2 "LSU"   :gcc))
   (:fence      (:x 8   8.0   1 "LSU"   :gcc))
   (:pause      (:x 4   4.0   1 "SYS"   :gcc))
   (:timestamp  (:x 4   4.0   1 "COP0"  :gcc))
   (:crc        (:x 8   8.0   4 "ALU"   :gcc))
   (:libm       (:x 30  24.0  16 "FPU"  :gcc))
   (:fadd       (:x 4   3.0   1 "FPU"   :gcc))
   (:fmul       (:x 8   4.0   1 "FPU"   :gcc))
   (:fma        (:x 12  7.0   2 "FPU"   :gcc))
   (:fdiv32     (:x 23  23.0  1 "FPDIV" :gcc))
   (:fdiv64     (:x 36  36.0  1 "FPDIV" :gcc))
   (:fsqrt32    (:x 54  54.0  1 "FPDIV" :gcc))
   (:fsqrt64    (:x 112 112.0 1 "FPDIV" :gcc))
   (:frcp       (:x 23  23.0  1 "FPDIV" :gcc))
   (:fround     (:x 4   3.0   1 "FPU"   :gcc))
   (:fminmax    (:x 4   3.0   1 "FPU"   :gcc))
   (:fcmp       (:x 3   1.0   1 "FPU"   :gcc))
   (:fcvt       (:x 4   2.0   1 "FPU"   :gcc))
   (:cvt-i2f    (:x 4   2.0   1 "FPU"   :gcc))
   (:cvt-f2i    (:x 5   2.0   1 "FPU"   :gcc))
   (:mov-f2i    (:x 3   1.0   1 "FPU"   :gcc))
   (:mov-i2f    (:x 3   1.0   1 "FPU"   :gcc))))

(defarchcost mips-r5900 :isa :mips :unit :cycle :default nil
  :doc "Sony/Toshiba R5900 Emotion Engine dual-issue MIPS III + 128-bit MMI core derived from GCC gcc/config/mips/mips.cc and 5900.md [GCC16] *(unverified)*"
  :props (:source :gcc :gcc-backend "mips" :gcc-tune "r5900"
          :issue-width 2 :in-order t :load-use-latency 2 :mispredict 5
          :l1i-line 64 :l1d-line 64 :gpr-regs 32 :vector-regs 32
          :features ("mips3" "r5900" "mmi" "fpu-single"))
  :rows
  ((:alu        (:x 1   0.5  1 "ALU0 ALU1" :gcc))
   (:shift      (:x 1   0.5  1 "ALU0 ALU1" :gcc))
   (:mul        (:x 4   1.0  1 "MAC0 MAC1" :gcc))
   (:mulh       (:x 4   1.0  1 "MAC0 MAC1" :gcc))
   (:div32      (:x 37  37.0 1 "DIV"       :gcc))
   (:div64      (:x 72  72.0 2 "DIV"       :gcc))
   (:select     (:x 1   0.5  1 "ALU0 ALU1" :gcc))
   (:setcc      (:x 1   0.5  1 "ALU0 ALU1" :gcc))
   (:carry      (:x 2   1.0  2 "ALU0 ALU1" :gcc))
   (:bitcnt     (:x 1   1.0  1 "ALU0"      :gcc))
   (:bitmanip   (:x 1   1.0  1 "ALU0"      :gcc))
   (:bitdeposit (:x 2   1.0  2 "ALU0 ALU1" :gcc))
   (:branch     (:x 1   1.0  1 "BR"        :gcc))
   (:load       (:x 2   1.0  1 "LSU"       :gcc))
   (:store      (:x 1   1.0  1 "LSU"       :gcc))
   (:atomic     (:x 14  12.0 2 "LSU"       :gcc))
   (:fence      (:x 6   6.0  1 "LSU"       :gcc))
   (:pause      (:x 4   4.0  1 "SYS"       :gcc))
   (:timestamp  (:x 4   2.0  1 "COP0"      :gcc))
   (:crc        (:x 6   4.0  4 "ALU0 ALU1" :gcc))
   (:libm       (:x 22  16.0 16 "FPU"      :gcc))
   (:fadd       (:x 4   1.0  1 "FPU"       :gcc))
   (:fmul       (:x 4   1.0  1 "FPU"       :gcc))
   (:fma        (:x 4   1.0  1 "FPU"       :gcc))
   (:fdiv32     (:x 7   6.0  1 "FPDIV"     :gcc))
   (:fdiv64     (:x 36  36.0 4 "FPDIV"     :gcc))
   (:fsqrt32    (:x 7   6.0  1 "FPDIV"     :gcc))
   (:fsqrt64    (:x 48  48.0 4 "FPDIV"     :gcc))
   (:frcp       (:x 7   6.0  1 "FPDIV"     :gcc))
   (:fround     (:x 4   1.0  1 "FPU"       :gcc))
   (:fminmax    (:x 4   1.0  1 "FPU"       :gcc))
   (:fcmp       (:x 3   1.0  1 "FPU"       :gcc))
   (:fcvt       (:x 4   1.0  1 "FPU"       :gcc))
   (:cvt-i2f    (:x 4   1.0  1 "FPU"       :gcc))
   (:cvt-f2i    (:x 4   1.0  1 "FPU"       :gcc))
   (:mov-f2i    (:x 3   1.0  1 "FPU"       :gcc))
   (:mov-i2f    (:x 3   1.0  1 "FPU"       :gcc))
   ;; 128-bit MMI multimedia unit on ALU0/ALU1/MAC
   (:valu       (:x 1   1.0  1 "MMI"       :gcc))
   (:vcmp       (:x 1   1.0  1 "MMI"       :gcc))
   (:vshift     (:x 1   1.0  1 "MMI"       :gcc))
   (:vmul       (:x 4   2.0  1 "MAC0 MAC1" :gcc))
   (:vmul32     (:x 4   2.0  1 "MAC0 MAC1" :gcc))
   (:vshuf      (:x 2   1.0  1 "MMI"       :gcc))
   (:vperm      (:x 2   1.0  1 "MMI"       :gcc))
   (:vload      (:x 2   1.0  1 "LSU"       :gcc))
   (:vstore     (:x 1   1.0  1 "LSU"       :gcc))))

(defarchcost mips-gcc :isa :mips :unit :cycle :default t
  :doc "Generic superscalar MIPS32/MIPS64 (74K-class OoO) core derived from GCC gcc/config/mips/mips.cc, generic.md and 74k.md [GCC16] *(unverified)*"
  :props (:source :gcc :gcc-backend "mips" :gcc-tune "generic/74kc"
          :issue-width 2 :in-order nil :load-use-latency 3 :mispredict 12
          :l1i-line 32 :l1d-line 32 :gpr-regs 32 :vector-regs 0
          :features ("mips32r2" "mips64r2" "fpu64"))
  :rows
  ((:alu        (:x 1   0.5  1 "ALU0 ALU1" :gcc))
   (:shift      (:x 1   0.5  1 "ALU0 ALU1" :gcc))
   (:mul        (:x 5   1.0  1 "MDU"       :gcc))
   (:mulh       (:x 5   1.0  1 "MDU"       :gcc))
   (:div32      (:x 34  32.0 1 "MDU"       :gcc))
   (:div64      (:x 66  64.0 1 "MDU"       :gcc))
   (:select     (:x 1   0.5  1 "ALU0 ALU1" :gcc))
   (:setcc      (:x 1   0.5  1 "ALU0 ALU1" :gcc))
   (:carry      (:x 1   0.5  1 "ALU0 ALU1" :gcc))
   (:bitcnt     (:x 1   0.5  1 "ALU0 ALU1" :gcc))
   (:bitmanip   (:x 1   0.5  1 "ALU0 ALU1" :gcc))
   (:bitdeposit (:x 1   0.5  1 "ALU0 ALU1" :gcc))
   (:branch     (:x 1   1.0  1 "BR"        :gcc))
   (:load       (:x 3   1.0  1 "LSU"       :gcc))
   (:store      (:x 1   1.0  1 "LSU"       :gcc))
   (:atomic     (:x 16  12.0 2 "LSU"       :gcc))
   (:fence      (:x 10  10.0 1 "LSU"       :gcc))
   (:pause      (:x 8   8.0  1 "SYS"       :gcc))
   (:timestamp  (:x 4   2.0  1 "COP0"      :gcc))
   (:crc        (:x 3   1.0  1 "ALU0"      :gcc))
   (:libm       (:x 20  14.0 16 "FPU"      :gcc))
   (:fadd       (:x 4   1.0  1 "FPU"       :gcc))
   (:fmul       (:x 4   1.0  1 "FPU"       :gcc))
   (:fma        (:x 7   1.0  1 "FPU"       :gcc))
   (:fdiv32     (:x 17  14.0 1 "FPDIV"     :gcc))
   (:fdiv64     (:x 32  29.0 1 "FPDIV"     :gcc))
   (:fsqrt32    (:x 17  14.0 1 "FPDIV"     :gcc))
   (:fsqrt64    (:x 32  29.0 1 "FPDIV"     :gcc))
   (:frcp       (:x 4   1.0  1 "FPU"       :gcc))
   (:fround     (:x 4   1.0  1 "FPU"       :gcc))
   (:fminmax    (:x 4   1.0  1 "FPU"       :gcc))
   (:fcmp       (:x 4   1.0  1 "FPU"       :gcc))
   (:fcvt       (:x 4   1.0  1 "FPU"       :gcc))
   (:cvt-i2f    (:x 5   1.0  1 "FPU"       :gcc))
   (:cvt-f2i    (:x 5   1.0  1 "FPU"       :gcc))
   (:mov-f2i    (:x 3   1.0  1 "FPU"       :gcc))
   (:mov-i2f    (:x 3   1.0  1 "FPU"       :gcc))))

(defun mips-find-insn (name &optional isa)
  "Find MIPS instruction NAME in explicit ISA or across loaded MIPS model ISAs."
  (if isa
      (find-insn isa name)
      (loop for m in (mips-models)
            for hit = (find name (isa-insn-list (mips-model-isa m)) :key #'insn-name)
            when hit return hit)))

(defun mips-insn-cost (insn &optional (model 'mips-gcc) isa)
  "-> the cost-entry of MIPS instruction INSN (an insn-info or its name) under
   MODEL (default MIPS-GCC), and the kind it is priced as; nil without semantics"
  (let ((i (if (symbolp insn) (mips-find-insn insn isa) insn)))
    (when (and i (insn-body i))
      (cost-sem-entry i model))))

(defun mips-insn-cost-units (insn &optional (model 'mips-gcc) isa)
  "INSN's price as the matcher sums it (COST-UNITS); nil without semantics"
  (cost-units (mips-insn-cost insn model isa)))
