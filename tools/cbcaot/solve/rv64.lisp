;;;; rv64.lisp - how MOP-SOLVE (src/rec/mopsolv.lisp) runs the ISA of the table mops/rv64.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; isa: rv64 rv64g

(in-package :isa.rv64)
(core::mop-solve "rv64" :isas (rv64)
  :make make-rv64 :step rv64-step :word 64 :order :le :wide nil :file (rv64-x cpu) :data (5 6 7) :addr (28 29)
  :more (17 10 11 12 13 14 15 2) :nop (#x13 0 0 0))
