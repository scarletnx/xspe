;;;; rv128i.lisp - RISC-V RV128I base 128-bit integer model (XLEN = 128).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.rv64)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (setq *rv-xlen* 128))

(defmodel rv128i :family rv64 :isa rv64
  :doc "RV128I: the 128-bit base integer instruction set (64 encodings)"
  :features (:i :xlen128))
