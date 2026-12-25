;;;; abi.lisp - Vivante GCxxx unified shader ISA ABI (calling convention and C data model).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; 256 scalar 32-bit temporary registers T0..T255 (64 vec4 temporaries flattened; state.lisp, [ETNAVIV]).
(defabi-isa-numbered vivante "T" 256)

;; Vivante GCxxx has no published C calling convention ([ETNAVIV]): automatic register assignment,
;; ILP32 data model, 8-byte IEEE double long double, 16-byte vec4 alignment.
(defabi-auto vivante-gc :isa vivante
  :ref "[ETNAVIV] (no published C ABI, automatic assignment)"
  :unwind :flag
  :word-bits 32
  :align 16
  :c-model (:char-signed t :ldouble 8 :max-align 16))
