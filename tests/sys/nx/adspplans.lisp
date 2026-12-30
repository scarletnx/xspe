;;;; adspplans.lisp - nx_adsp_rec's plans: its programs' integer instructions, branches, loads and stores.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loaded before the recompilers' glue (src/rec/a32.lisp, a64.lisp), which asks a pair for every plan it has not been
;;;; given.

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *adsp-heads*
    '("ADC" "ADD" "ADR" "AND" "ASR" "B" "BFC" "BFI" "BIC" "BL" "BLX" "BX" "CBNZ" "CBZ" "CLZ" "CMN" "CMP" "EOR" "IT" "LDR"
      "LDRB" "LDRD" "LDRH" "LDRSB" "LDRSH" "LSL" "LSR" "MLA" "MLS" "MOV" "MOVT" "MUL" "MVN" "ORN" "ORR" "REV" "REV16"
      "ROR" "RSB" "RSC" "SBC" "SBFX" "SMULL" "STR" "STRB" "STRD" "STRH" "SUB" "SXTB" "SXTH" "TEQ" "TST" "UBFX" "UMULL"
      "UXTB" "UXTH")
    "the mnemonics, what an instruction's name has before its first hyphen")
  (defun adsp-insns (isa)
    "the instructions of ISA with those mnemonics, by name"
    (loop for i in (isa-insn-list isa)
          for n = (symbol-name (insn-name i))
          when (member (subseq n 0 (position #\- n)) *adsp-heads* :test #'string=) collect (insn-name i)))
  (let ((plans nil))
    (dolist (isa '(isa.a32::a32 isa.a32::t32 isa.a32::t16))
      (dolist (p (car (auto-pair-plans (format nil "~(~A~) (a9sys) -> x86-64, nx_adsp_rec's instructions" isa)
                                       isa (isel-host :x86) :names (adsp-insns isa) :strategy :best)))
        (push (list* (first p) isa (cdr p)) plans)))
    (setq *a32x86-auto* (cons (reverse plans) nil)))
  ;; and the three of the A57's loop beside them (adsp_rec_main.lisp)
  (setq *a64x86-auto*
        (auto-pair-plans "a64 (a57) -> x86-64, nx_adsp_rec's instructions" 'isa.a64::a64 (isel-host :x86)
                         :names '(isa.a64::add-addsub-shift-64 isa.a64::subs-addsub-imm-64 isa.a64::b-cond))))
