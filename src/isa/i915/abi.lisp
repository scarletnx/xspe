;;;; abi.lisp - Intel Gen/Xe GPU Execution Unit (i915) ABI (calling convention and C data model).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; 128 General Register File (GRF) registers R0..R127 per hardware thread ([KBLPRM7], euexec.lisp).
(defabi-isa-numbered i915 "R" 128)

;; Intel EU has no published external C psABI ([KBLPRM7], [MESAINTEL]): automatic register
;; assignment for 64-bit stateless A64 pointers (LP64) and 32-bit stateful A32 offsets (ILP32).
(defabi-auto i915-eu :isa i915
  :ref "[KBLPRM7] / [MESAINTEL] (no published C ABI, automatic assignment)"
  :unwind :flag
  :word-bits 64
  :align 8
  :c-model (:char-signed t :ldouble 8 :max-align 8))

(defabi-auto i915-eu32 :isa i915
  :ref "[KBLPRM7] / [MESAINTEL] (32-bit A32 stateful, automatic assignment)"
  :unwind :flag
  :word-bits 32
  :align 4
  :c-model (:char-signed t :ldouble 8 :max-align 4))
