;;;; abi.lisp - DirectX Intermediate Language (DXIL SM 6.x) calling convention and C data model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; DXIL is an SSA LLVM 3.7 bitcode virtual ISA (dxil-ms-dx) with no fixed architectural GPR file.
(defabi-isa dxil :gprs ())

;; DirectX Intermediate Language (DXIL, [DXILSPEC] / [LLVM37BC]): 32-bit little-endian target data
;; layout (p:32:32, i32:32, i64:64, f64:64), ILP32, signed char, 8-byte double long double, 8-byte
;; max alignment; parameters and results pass in SSA function signatures.
(defabi dxil-sm6 :isa dxil :ref "[DXILSPEC] / [LLVM37BC] (DXIL target data layout)"
  :unwind :flag
  :word-bits 32
  :sp nil :grows :down :align 8 :red-zone 0
  :fp nil :link :stack
  :args (:int ())
  :results (:int ())
  :callee-saved ()
  :reserved ()
  :c-model (:char-signed t :ldouble 8 :max-align 8)
  :object-model nil)
