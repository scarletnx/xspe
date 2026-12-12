;;;; rv32i.lisp - RISC-V RV32I base 32-bit integer model (XLEN = 32).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.rv64)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (setq *rv-xlen* 32))

(defmodel rv32i :family rv64 :isa rv64
  :doc "RV32I: the 32-bit base integer instruction set (40 encodings)"
  :features (:i :xlen32))
