;;;; r1.lisp - Nios II Revision 1 (classic 32-bit fixed-width RISC) CPU model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.nios2)

(define-nios2-model r1
  :rev :r1 :cpuid #x00000001 :cdx nil
  :features (:r1 :mul :mulx :div)
  :doc "Altera/Intel Nios II Revision 1 (32-bit fixed-width RISC)")
