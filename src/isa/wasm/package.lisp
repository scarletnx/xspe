;;;; package.lisp - WebAssembly instruction set.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.wasm
  (:use :cl :core)
  (:export #:wasm #:make-wasm #:wasm-assemble #:wasm-read #:wasm-decode #:wasm-execute
           #:wasm-run #:wasm-sp #:wasm-stack #:wasm-exc #:wasm-pc #:wasm-locals #:wasm-globals))
