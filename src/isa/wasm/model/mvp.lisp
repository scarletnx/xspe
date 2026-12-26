;;;; mvp.lisp - WebAssembly 1.0, the minimum viable product: numbers, one memory, one table [WASM3].
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.wasm)

(defmodel mvp :family wasm :isa wasm
  :doc "WebAssembly 1.0: i32, i64, f32 and f64, one memory and one table"
  :edition :wasm10 :features (:wasm10))
