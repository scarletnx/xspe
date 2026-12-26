;;;; wasm20.lisp - WebAssembly 2.0: 1.0 with vectors, references, bulk memory and several results [WASM3].
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.wasm)

(defmodel wasm20 :family wasm :isa wasm
  :doc "WebAssembly 2.0: 1.0 and v128, references, bulk memory, sign extension, saturating truncation"
  :edition :wasm20 :features (:wasm10 :wasm20))
