;;;; a57plans.lisp - rec_a57_x86's plans under the a57 model (ALU, branches, SIMD and scalar FP).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loaded before src/rec/a64.lisp in tests/rec/tests.cmake (rec_a57_x86): searches,
;;;; samples and proves the plans of the scalar, branch, SIMD and FP instructions
;;;; exercised by a57diff.lisp under the a57 model, and its loads and stores through the
;;;; pages that the MMU keeps (src/isa/arm/a64/mmu.lisp).

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *a57diff-names*
    '("ADD-ADDSUB-IMM-32" "ADD-ADDSUB-IMM-64" "ADDS-ADDSUB-IMM-32" "ADDS-ADDSUB-IMM-64"
      "SUB-ADDSUB-IMM-32" "SUB-ADDSUB-IMM-64" "SUBS-ADDSUB-IMM-32" "SUBS-ADDSUB-IMM-64"
      "ADD-ADDSUB-SHIFT-32" "ADD-ADDSUB-SHIFT-64" "SUB-ADDSUB-SHIFT-32" "SUB-ADDSUB-SHIFT-64"
      "AND-LOG-SHIFT-32" "AND-LOG-SHIFT-64" "ANDS-LOG-SHIFT-64"
      "ORR-LOG-SHIFT-32" "ORR-LOG-SHIFT-64" "EOR-LOG-SHIFT-32" "EOR-LOG-SHIFT-64"
      "MOVZ-32" "MOVZ-64" "MOVN-64" "MOVK-64"
      "CSEL-64" "CSINC-64" "LSLV-64" "LSRV-64" "ASRV-64" "SDIV-64" "UDIV-64"
      "ADR" "ADRP"
      "B-UNCOND" "BL" "BR" "BLR" "RET" "B-COND" "CBZ-32" "CBZ-64" "CBNZ-32" "CBNZ-64" "TBZ" "TBNZ"
      "ADD-ADVSIMD-SINGLE-SIMD" "SUB-ADVSIMD-SINGLE-SIMD"
      "AND-ADVSIMD" "ORR-ADVSIMD-REG" "EOR-ADVSIMD" "BIC-ADVSIMD-REG" "BSL-ADVSIMD" "NOT-ADVSIMD"
      "NEG-ADVSIMD-INT-SIMD" "ABS-ADVSIMD-INT-SIMD"
      "CMEQ-ADVSIMD-REG-BITWISE-SIMD" "CMGT-ADVSIMD-REG-INT-SIMD"
      "SMAX-ADVSIMD" "SMIN-ADVSIMD" "UMAX-ADVSIMD" "UMIN-ADVSIMD"
      "MUL-ADVSIMD-VEC" "MLA-ADVSIMD-VEC" "DUP-ADVSIMD-GEN"
      "SHL-ADVSIMD-LEFT-SIMD" "USHR-ADVSIMD-RIGHT-SIMD" "SSHR-ADVSIMD-RIGHT-SIMD"
      "FABS-ADVSIMD" "FNEG-ADVSIMD"
      "FADD-FLOAT" "FSUB-FLOAT" "FMUL-FLOAT"))

  (defparameter *a57diff-accesses*
    (loop for i in (isa-insn-list 'isa.a64::a64)
          for n = (symbol-name (insn-name i))
          when (and (some (lambda (p) (eql 0 (search p n)))
                          '("LDR" "STR" "LDP" "STP" "LDUR" "STUR" "LDNP" "STNP" "LD1" "ST1" "LD2" "ST2"
                            "LDAR" "STLR" "LDX" "LDAX" "STX" "STLX"))
                    (not (search "UNPRIV" n)))
            collect (insn-name i))
    "the loads and stores with an immediate or a register offset, a literal's too, the pairs, general, SIMD and FP, the
     acquires, the releases and the exclusives")

  (defparameter *a57diff-sysregs*
    (loop for i in (isa-insn-list 'isa.a64::a64) for n = (symbol-name (insn-name i))
          when (and (or (eql 0 (search "MRS-" n)) (eql 0 (search "MSR-" n)))
                    (not (member n '("MSR-REG" "MSR-IMM" "MRS-FPCR" "MRS-FPSR") :test #'string=)))
            collect (insn-name i))
    "MRS and MSR of the registers that have forms of their own (sreg.lisp)")

  (let ((names (append *a57diff-accesses* *a57diff-sysregs* (mapcar (lambda (n) (intern n :isa.a64)) *a57diff-names*)))
        (what "a64 (a57) -> x86-64, rec_a57_x86's instructions"))
    (run-sharded-plans
     (list (list :key "a57x86" :what what :isa 'isa.a64::a64 :parts 4 :auto t
                 :var '*a64x86-auto*
                 :search (lambda (part parts cache-file)
                           (auto-pair-plans what 'isa.a64::a64 (isel-host :x86)
                                            :part part :parts parts :names names
                                            :cache-file cache-file)))))))
