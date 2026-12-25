;;;; abi.lisp - Qualcomm Adreno (ir3) shader ISA ABI (calling convention and C data model).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; 192 per-fiber general-purpose 32-bit scalar registers r0.x..r47.w (ir3.lisp: 192..223 are shared,
;; 244..245 address a0.x/a1.x, 248..251 predicates p0.x..p0.w).
(defabi-isa-numbered adreno "R" 192)

;; Adreno ir3 has no published C calling convention ([MESAFD]): automatic register assignment on
;; 32-bit scalar GPRs, ILP32 data model, 8-byte IEEE double long double.
(defabi-auto adreno-ir3 :isa adreno
  :ref "[MESAFD] (no published C ABI, automatic assignment)"
  :unwind :flag
  :word-bits 32
  :align 4
  :c-model (:char-signed t :ldouble 8 :max-align 4))
