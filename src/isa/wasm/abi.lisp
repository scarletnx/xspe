;;;; abi.lisp - WebAssembly Basic C ABI (wasm32 and wasm64) calling conventions and C data models.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; WebAssembly is a stack-based virtual ISA with typed locals and globals, and no fixed
;; architectural GPR file ([WASM3]).
(defabi-isa wasm :gprs ())

;; WebAssembly Basic C ABI, 32-bit linear memory (wasm32, [WASM3] / [WASMCABI]): ILP32 data model,
;; signed char, 16-byte IEEE binary128 long double, 16-byte stack and max alignment, mutable i32
;; __stack_pointer global growing down, arguments and single results passed via Wasm value stack.
(defabi wasm32-cabi :isa wasm :ref "[WASM3] / [WASMCABI] \"Basic C ABI (wasm32)\""
  :unwind :flag
  :word-bits 32
  :sp nil :grows :down :align 16 :red-zone 0
  :fp nil :link :stack
  :args (:int ())
  :results (:int ())
  :callee-saved ()
  :reserved ()
  :c-model (:char-signed t :ldouble 16 :max-align 16)
  :object-model nil)

;; WebAssembly Basic C ABI, 64-bit linear memory (wasm64 / memory64, [WASM3] / [WASMMEM64] /
;; [WASMCABI]): LP64 data model, signed char, 16-byte IEEE binary128 long double, 16-byte stack and
;; max alignment, mutable i64 __stack_pointer global growing down.
(defabi wasm64-cabi :isa wasm :ref "[WASM3] / [WASMMEM64] / [WASMCABI] \"Basic C ABI (wasm64)\""
  :unwind :flag
  :word-bits 64
  :sp nil :grows :down :align 16 :red-zone 0
  :fp nil :link :stack
  :args (:int ())
  :results (:int ())
  :callee-saved ()
  :reserved ()
  :c-model (:char-signed t :ldouble 16 :max-align 16)
  :object-model nil)
