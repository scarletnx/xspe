;;;; cost.lisp - AArch32 instruction cost pricing and GCC-derived ARMv7/Cortex-A CPU cost model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Registers the declarative GCC-derived AArch32 cost model A32-GCC via
;;;; DEFARCHCOST (without clobbering *COST-CPU*), modelling a generic
;;;; ARMv7-A / Cortex-A superscalar core with VFPv4 and NEON from GCC's
;;;; gcc/config/arm/arm.cc, arm-tables.opt, cortex-a7.md and cortex-a15.md
;;;; [GCC16] *(unverified)*.
;;;;
;;;; A32-FORM-UNITS, A32-CONST-UNITS and A32-INSN-COST keep GENERIC-CPU as
;;;; their optional default model (derived via DERIVE-INSN-COST /
;;;; DERIVE-BODY-COST in src/core/cost/derive.lisp) so existing A32 instruction
;;;; selection and fetch-width golden outputs remain stable while
;;;; (ARCH-COST-MODEL :a32) resolves to A32-GCC and callers may pass 'A32-GCC
;;;; explicitly.
;;;;
;;;; The fetch widths are facts of the cores *(unverified)*: the Cortex-A8
;;;; and A9 fetch 64 bits a cycle [ARMARM7 is silent; the cores' TRMs], the
;;;; ARM9E family 32 bits.

(in-package :isa.a32)

(defarchcost a32-gcc :isa :a32 :unit :cycle
  :doc "Generic ARMv7-A / Cortex-A superscalar AArch32 core derived from GCC gcc/config/arm/arm.cc, cortex-a7.md and cortex-a15.md [GCC16] *(unverified)*"
  :props (:source :gcc :gcc-backend "arm" :gcc-tune "generic-armv7-a/cortex-a15"
          :issue-width 3 :in-order nil :load-use-latency 4 :mispredict 15
          :l1i-line 64 :l1d-line 64 :gpr-regs 16 :vector-regs 16
          :features ("a32" "thumb2" "idiv" "vfpv4" "neon"))
  :rows
  ((:alu        (:x 1   0.5  1 "ALU0 ALU1" :gcc))
   (:shift      (:x 1   0.5  1 "ALU0 ALU1" :gcc))
   (:mul        (:x 3   1.0  1 "MUL"       :gcc))
   (:mulh       (:x 4   1.0  1 "MUL"       :gcc))
   (:div32      (:x 12  10.0 1 "DIV"       :gcc))
   (:div64      (:x 24  20.0 2 "DIV"       :gcc))
   (:select     (:x 1   0.5  1 "ALU0 ALU1" :gcc))
   (:setcc      (:x 1   0.5  1 "ALU0 ALU1" :gcc))
   (:carry      (:x 1   0.5  1 "ALU0 ALU1" :gcc))
   (:bitcnt     (:x 1   0.5  1 "ALU0 ALU1" :gcc))
   (:bitmanip   (:x 1   0.5  1 "ALU0 ALU1" :gcc))
   (:bitdeposit (:x 2   1.0  1 "ALU0 ALU1" :gcc))
   (:branch     (:x 1   1.0  1 "BR"        :gcc))
   (:load       (:x 4   1.0  1 "LS"        :gcc))
   (:store      (:x 1   1.0  1 "LS"        :gcc))
   (:atomic     (:x 16  12.0 3 "LS"        :gcc))
   (:fence      (:x 12  12.0 1 "SYS"       :gcc))
   (:pause      (:x 8   8.0  1 "SYS"       :gcc))
   (:timestamp  (:x 20  20.0 1 "SYS"       :gcc))
   (:crc        (:x 2   1.0  1 "CRC"       :gcc))
   (:libm       (:x 20  14.0 16 "VFP0"     :gcc))
   (:fadd       (:x 4   0.5  1 "VFP0 VFP1" :gcc))
   (:fmul       (:x 5   0.5  1 "VFP0 VFP1" :gcc))
   (:fma        (:x 8   1.0  1 "VFP0 VFP1" :gcc))
   (:fdiv32     (:x 14  8.0  1 "FPDIV"     :gcc))
   (:fdiv64     (:x 23  15.0 1 "FPDIV"     :gcc))
   (:fsqrt32    (:x 14  8.0  1 "FPDIV"     :gcc))
   (:fsqrt64    (:x 23  15.0 1 "FPDIV"     :gcc))
   (:frcp       (:x 4   1.0  1 "VFP0"      :gcc))
   (:fround     (:x 4   1.0  1 "VFP0"      :gcc))
   (:fminmax    (:x 4   0.5  1 "VFP0 VFP1" :gcc))
   (:fcmp       (:x 4   1.0  1 "VFP0"      :gcc))
   (:fcvt       (:x 4   1.0  1 "VFP0"      :gcc))
   (:cvt-i2f    (:x 5   1.0  1 "VFP0"      :gcc))
   (:cvt-f2i    (:x 5   1.0  1 "VFP0"      :gcc))
   (:mov-f2i    (:x 4   1.0  1 "VFP0"      :gcc))
   (:mov-i2f    (:x 4   1.0  1 "VFP0"      :gcc))
   ;; Advanced SIMD (NEON, 128-bit Q / 64-bit D registers)
   (:valu       (:x 3   0.5  1 "NEON0 NEON1" :gcc))
   (:vcmp       (:x 3   0.5  1 "NEON0 NEON1" :gcc))
   (:vshift     (:x 3   1.0  1 "NEON0"       :gcc))
   (:vmul       (:x 5   1.0  1 "NEON0"       :gcc))
   (:vmul32     (:x 5   1.0  1 "NEON0"       :gcc))
   (:vmul64     (:x 6   2.0  1 "NEON0"       :gcc))
   (:vshuf      (:x 3   1.0  1 "NEON1"       :gcc))
   (:vperm      (:x 4   1.0  1 "NEON1"       :gcc))
   (:vblend     (:x 3   0.5  1 "NEON0 NEON1" :gcc))
   (:vselect    (:x 3   0.5  1 "NEON0 NEON1" :gcc))
   (:vextract   (:x 4   1.0  1 "NEON1"       :gcc))
   (:vinsert    (:x 4   1.0  1 "NEON1"       :gcc))
   (:vwiden     (:x 3   1.0  1 "NEON0"       :gcc))
   (:vhadd      (:x 4   1.0  1 "NEON0"       :gcc))
   (:vcvt       (:x 5   1.0  1 "NEON0"       :gcc))
   (:vbitcnt    (:x 3   1.0  1 "NEON0"       :gcc))
   (:vload      (:x 4   1.0  1 "LS"          :gcc))
   (:vstore     (:x 1   1.0  1 "LS"          :gcc))
   (:clmul      (:x 4   1.0  1 "NEON0"       :gcc))
   (:crypto     (:x 4   1.0  1 "NEON0"       :gcc))))

(defun a32-insn-cost (insn &optional (model 'generic-cpu))
  "-> the cost-entry of AArch32 instruction INSN (an insn-info or its name) under MODEL, a model of kinds,
   and the kind it is priced as; nil when INSN has no semantics"
  (derive-insn-cost insn model :isa 'a32))

(defun a32-insn-cost-units (insn &optional (model 'generic-cpu))
  "INSN's price as the matcher sums it (COST-UNITS); nil without semantics"
  (derive-insn-cost-units insn model :isa 'a32))

(defun a32-fetch-units (bytes host-model)
  "the price of fetching BYTES of code on HOST-MODEL (a model name): BYTES / its :fetch-bytes a cycle"
  (let ((fb (or (getf (find-model host-model) :fetch-bytes) 8)))
    (round (* 1000 bytes) fb)))

(defun a32-form-units (body bytes host-model &optional (model 'generic-cpu))
  "the price of a host form of BYTES whose value is BODY (a tile's) on HOST-MODEL: its operations' under
   MODEL, or its fetch when that is dearer"
  (max (cost-units (derive-body-cost body model :isa 'a32)) (a32-fetch-units bytes host-model)))

(defun a32-const-units (host-model set)
  "the price of a 32-bit value loaded into a register on HOST-MODEL in SET (:arm or :thumb): MOVW and MOVT
   (two forms of 4 bytes) on a model with :thumb2, else a literal's LDR (a load and its 4 bytes of pool)
   *(WIP: not yet checked against a plan)*"
  (declare (ignore set))
  (if (member :thumb2 (model-features host-model))
      (* 2 (a32-fetch-units 4 host-model))
      (+ (cost-units (cost-class-entry 'generic-cpu :load)) (a32-fetch-units 8 host-model))))
