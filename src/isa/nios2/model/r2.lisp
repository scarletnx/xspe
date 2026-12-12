;;;; r2.lisp - Nios II Revision 2 (32-bit + 16-bit CDX, BMU, LL/SC) CPU model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.nios2)

(define-nios2-model r2
  :rev :r2 :cpuid #x00000002 :cdx t
  :features (:r2 :cdx :bmu :mpx :mul :mulx :div)
  :doc "Altera/Intel Nios II Revision 2 (32-bit + 16-bit CDX, bit manipulation and LL/SC)")
