;;;; rv32g.lisp - RISC-V RV32G model (RV32IMAFD + Zicsr + Zifencei, XLEN = 32).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.rv64)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (setq *rv-xlen* 32))

(defmodel rv32g :family rv64 :isa rv64
  :doc "RV32G: RV32IMAFD plus Zicsr and Zifencei (118 generated encodings)"
  :features (:i :m :a :f :d :zicsr :zifencei :xlen32))
