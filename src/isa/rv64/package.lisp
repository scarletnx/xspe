;;;; package.lisp - the ISA.RV64 package: RISC-V RV32/RV64/RV128; exports its state contract.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.rv64
  (:use :cl :core)
  (:export
    ;; the state (state.lisp)
    #:*rv-xlen*
    #:rv64 #:make-rv64 #:rv64-p #:copy-rv64 #:rv64-x #:rv64-f #:rv64-fcsr
    #:rv64-lr-valid #:rv64-lr-addr #:rv64-csr #:rv64-pc #:rv64-npc #:rv64-exc
    #:+exc-none+ #:+exc-illegal+ #:+exc-ecall+ #:+exc-ebreak+
    ;; the encodings (defrv.lisp, gen/opcodes.lisp, gen/rv32.lisp, gen/rv128.lisp)
    #:defrvenc #:defrv #:rv64-encoding #:rv64-encodings
    ;; the guest role (exec.lisp, asm.lisp)
    #:rv64-execute #:rv64-decode #:rv64-step #:rv64-run #:rv64-fetch
    #:rv64-assemble #:rv64-load-program
    ;; the host role (enc.lisp, cost.lisp)
    #:rv64-emit32 #:rv64-encoder-name #:rv64-gcc #:rv64-insn-cost #:rv64-insn-cost-units
    ;; GCC RISC-V -mtune/-mcpu fallback cost models (cost.lisp)
    #:rv64-rocket-gcc #:rv64-sifive-3-series-gcc #:rv64-sifive-5-series-gcc
    #:rv64-sifive-7-series-gcc #:rv64-sifive-p400-series-gcc #:rv64-sifive-p600-series-gcc
    #:rv64-sifive-x280-gcc #:rv64-sifive-x390-gcc
    #:rv64-thead-c906-gcc #:rv64-thead-c908-gcc #:rv64-thead-c910-gcc #:rv64-thead-c920-gcc
    #:rv64-xiangshan-nanhu-gcc #:rv64-xiangshan-kunminghu-gcc
    #:rv64-veyron-v1-gcc #:rv64-mips-p8700-gcc #:rv64-tt-ascalon-d8-gcc
    #:rv64-spacemit-x60-gcc #:rv64-andes-25-series-gcc #:rv64-andes-45-series-gcc
    #:rv64-syntacore-scr7-gcc #:rv64-generic-ooo-gcc #:rv64-size-gcc))

(in-package :isa.rv64)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *rv-xlen* 64
    "Active RISC-V integer register width (32, 64 or 128), set by model/<name>.lisp."))
