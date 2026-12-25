;;;; abi.lisp - Arm Mali (Valhall and Bifrost) GPU shader ISA ABI (calling convention and C data model).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; 64 per-invocation 32-bit GPRs R0..R63 (shader.lisp, [MESAPAN], [BIFNOTES]).
(defabi-isa-numbered mali "R" 64)

;; Arm Mali Valhall and Bifrost have no published C calling conventions ([MESAPAN], [BIFNOTES],
;; [MESABI]): automatic register assignment with 64-bit GPU virtual addresses (LP64) and 8-byte
;; IEEE double long double.
(defabi-auto mali-valhall :isa mali
  :ref "[MESAPAN] (no published C ABI, automatic assignment)"
  :unwind :flag
  :word-bits 64
  :align 8
  :c-model (:char-signed t :ldouble 8 :max-align 8))

(defabi-auto mali-bifrost :isa mali
  :ref "[BIFNOTES] / [MESABI] (no published C ABI, automatic assignment)"
  :unwind :flag
  :word-bits 64
  :align 8
  :c-model (:char-signed t :ldouble 8 :max-align 8))
