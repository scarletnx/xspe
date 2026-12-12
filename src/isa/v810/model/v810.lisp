;;;; v810.lisp - Standard NEC V810 (uPD70732) 32-bit little-endian RISC model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.v810)

(defmodel v810 :family v810 :isa v810
  :doc "NEC V810 (uPD70732): 16/32-bit little-endian RISC with bit-string ops, CAXI and IEEE 754 single FPU"
  :features (:v810))
