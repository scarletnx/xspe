;;;; cost.lisp - AArch32 instruction cost pricing and GCC-derived ARMv7/Cortex-A CPU cost model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Generic ARMv7-A / Cortex-A superscalar core with VFPv4 and NEON from GCC's
;;;; gcc/config/arm/arm.cc, arm-tables.opt, cortex-a7.md and cortex-a15.md
;;;; [GCC16] *(unverified)*. A32-INSN-COST keeps GENERIC-CPU as default
;;;; (derived via DERIVE-INSN-COST / DERIVE-BODY-COST) so existing A32 golden
;;;; outputs stay stable; (ARCH-COST-MODEL :a32) -> A32-GCC.
;;;; Fetch widths *(unverified)*: Cortex-A8/A9 64 bits/cycle, ARM9E 32 bits.

(in-package :isa.a32)

(defarchcost a32-gcc :isa :a32
  :doc "Generic ARMv7-A / Cortex-A superscalar AArch32 core derived from GCC gcc/config/arm/arm.cc, cortex-a7.md and cortex-a15.md [GCC16] *(unverified)*"
  :props (:source :gcc :gcc-backend "arm" :gcc-tune "generic-armv7-a/cortex-a15"
          :issue-width 3 :in-order nil :load-use-latency 4 :mispredict 15
          :l1i-line 64 :l1d-line 64 :gpr-regs 16 :vector-regs 16
          :features ("a32" "thumb2" "idiv" "vfpv4" "neon"))
  :rows
  (((:alu :shift :select :setcc :carry :bitcnt :bitmanip) 1 0.5 "ALU0 ALU1")
   (:bitdeposit 2 1.0 "ALU0 ALU1") (:mul 3 1.0 "MUL") (:mulh 4 1.0 "MUL")
   (:div32 12 10.0 "DIV") (:div64 24 20.0 2 "DIV")
   (:branch 1 1.0 "BR") (:load 4 1.0 "LS") (:store 1 1.0 "LS") (:atomic 16 12.0 3 "LS")
   (:fence 12 12.0 "SYS") (:pause 8 8.0 "SYS") (:timestamp 20 20.0 "SYS")
   (:crc 2 1.0 "CRC") (:libm 20 14.0 16 "VFP0")
   ((:fadd :fminmax) 4 0.5 "VFP0 VFP1") (:fmul 5 0.5 "VFP0 VFP1") (:fma 8 1.0 "VFP0 VFP1")
   ((:fdiv32 :fsqrt32) 14 8.0 "FPDIV") ((:fdiv64 :fsqrt64) 23 15.0 "FPDIV")
   ((:frcp :fround :fcmp :fcvt :mov-f2i :mov-i2f) 4 1.0 "VFP0")
   ((:cvt-i2f :cvt-f2i) 5 1.0 "VFP0")
   ;; Advanced SIMD (NEON, 128-bit Q / 64-bit D registers)
   ((:valu :vcmp :vblend :vselect) 3 0.5 "NEON0 NEON1")
   ((:vshift :vwiden :vbitcnt) 3 1.0 "NEON0") ((:vmul :vmul32 :vcvt) 5 1.0 "NEON0")
   (:vmul64 6 2.0 "NEON0") ((:vhadd :clmul :crypto) 4 1.0 "NEON0")
   (:vshuf 3 1.0 "NEON1") ((:vperm :vextract :vinsert) 4 1.0 "NEON1")
   (:vload 4 1.0 "LS") (:vstore 1 1.0 "LS")))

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
