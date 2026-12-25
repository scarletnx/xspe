;;;; abi.lisp - DirectX Bytecode (DXBC SM 5.0/5.1) ABI (calling convention and C data model).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; 64 scalar 32-bit temporary registers R0..R63 (matching defregs dxbc in definsn.lisp).
(defabi-isa-numbered dxbc "R" 64)

;; DXBC SM 5.0/5.1 has no published C calling convention ([DXBCSPEC]): automatic register
;; assignment, ILP32 data model, 8-byte IEEE double long double, 16-byte cbuffer/vec4 alignment.
(defabi-auto dxbc-sm5 :isa dxbc
  :ref "[DXBCSPEC] (no published C ABI, automatic assignment)"
  :unwind :flag
  :word-bits 32
  :align 16
  :c-model (:char-signed t :ldouble 8 :max-align 16))
