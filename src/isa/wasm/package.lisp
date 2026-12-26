;;;; package.lisp - WebAssembly instruction set.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.wasm
  (:use :cl :core)
  (:export #:wasm #:make-wasm #:wasm-assemble #:wasm-read #:wasm-decode #:wasm-execute #:wasm-step
           #:wasm-run #:wasm-sp #:wasm-stack #:wasm-exc #:wasm-pc #:wasm-locals #:wasm-globals
           ;; a runner's (src/sys/wasm/run.lisp): the fetch and the state it sets up
           #:wasm-fetch #:*wasm-at* #:*wasm-bad* #:wasm-fetch-leb #:wasm-npc #:wasm-imm #:wasm-index #:wasm-target
           #:wasm-taken #:wasm-mem-base #:wasm-bytes #:wasm-limit #:wasm-mem-type #:wasm-set-memory
           #:+wasm-memories+ #:+wasm-tables+ #:+wasm-table-room+ #:wasm-table #:wasm-table64 #:wasm-size #:wasm-elem-size
           #:wasm-data-size
           ;; the validator (valid.lisp)
           #:wasm-validate #:*wv-place* #:+wv-valid+ #:+wv-malformed+ #:+wv-invalid+ #:+wv-unsupported+ #:+wv-space+
           ;; the emitter (emit.lisp)
           #:wasm-emit #:with-section #:with-size #:wasm-module-begin #:wasm-module-end #:*we-why* #:wasm-emit-count
           #:wasm-emit-u8 #:wasm-emit-name #:wasm-emit-functype #:wasm-emit-limits #:wasm-emit-valtype
           #:wasm-emit-extern
           ;; the prices (cost.lisp)
           #:wasm-insn-cost #:wasm-insn-cost-units))
