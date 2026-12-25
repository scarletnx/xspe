;;;; abi.lisp - Apple AGX GPU shader ISA ABI (calling convention and C data model).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; 128 per-thread 32-bit GPRs R0..R127 (each formed from two 16-bit halves rNl/rNh in exec.lisp;
;; r0l holds the hardware control-flow nesting counter).
(defabi-isa-numbered agx "R" 128)

;; Apple AGX has no published hardware C calling convention ([MESAAGX], [APPLEGPU]): automatic
;; assignment with 64-bit Apple Silicon device pointers (LP64) and 8-byte double long double.
(defabi-auto agx-gpu :isa agx
  :ref "[MESAAGX] / [APPLEGPU] (no published C ABI, automatic assignment)"
  :unwind :flag
  :word-bits 64
  :align 8
  :c-model (:char-signed t :ldouble 8 :max-align 8))
