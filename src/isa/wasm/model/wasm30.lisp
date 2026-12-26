;;;; wasm30.lisp - WebAssembly 3.0 with the threads proposal [WASM3] [WASMTH].
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.wasm)

(defmodel wasm30 :family wasm :isa wasm
  :doc "WebAssembly 3.0: 2.0 and several memories, 64-bit addresses, tail calls, relaxed SIMD; and threads"
  :edition :wasm30 :features (:wasm10 :wasm20 :wasm30 :threads))
