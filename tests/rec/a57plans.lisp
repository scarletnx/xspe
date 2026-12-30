;;;; a57plans.lisp - rec_a57_x86's plans under the a57 model (ALU, branches, SIMD and scalar FP).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loaded before src/rec/a64.lisp in tests/rec/tests.cmake (rec_a57_x86): searches,
;;;; samples and proves the plans of the scalar, branch, SIMD and FP instructions
;;;; exercised by a57diff.lisp under the a57 model, and its loads and stores through the
;;;; pages that the MMU keeps (src/isel/guest-a64.lisp).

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
      "FADD-FLOAT" "FSUB-FLOAT" "FMUL-FLOAT"
      "LDR-32-UIMM" "LDR-64-UIMM" "LDR-64-POST" "LDR-64-PRE" "LDR-64-REG" "LDRB-UIMM" "LDRH-UIMM" "LDRSW-UIMM"
      "STR-32-UIMM" "STR-64-UIMM" "STR-64-POST" "STR-64-PRE" "STR-64-REG" "STRB-UIMM" "STRH-UIMM"
      "LDP-64-OFF" "LDP-64-POST" "STP-64-OFF" "STP-64-PRE"))

  (let ((names (mapcar (lambda (n) (intern n :isa.a64)) *a57diff-names*))
        (what "a64 (a57) -> x86-64, rec_a57_x86's instructions"))
    (run-sharded-plans
     (list (list :key "a57x86" :what what :isa 'isa.a64::a64 :parts 4 :auto t
                 :var '*a64x86-auto*
                 :search (lambda (part parts cache-file)
                           (auto-pair-plans what 'isa.a64::a64 (isel-host :x86)
                                            :part part :parts parts :names names
                                            :cache-file cache-file)))))))
