;;;; cost.lisp - Adapteva Epiphany cost model sanity test.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.epiphany)

(let ((c-add (epiphany-insn-cost-units 'add))
      (c-ldr (epiphany-insn-cost-units 'ldrd.l))
      (c-fadd (epiphany-insn-cost-units 'f_addf32))
      (c-fsqrt (epiphany-insn-cost-units 'f_sqrtf32)))
  (assert (and (integerp c-add) (> c-add 0)))
  (assert (and (integerp c-ldr) (> c-ldr 0)))
  (assert (and (integerp c-fadd) (> c-fadd 0)))
  (assert (and (integerp c-fsqrt) (>= c-fsqrt c-fadd)))
  (format t "epiphany_cost: ok (add=~D ldr=~D fadd=~D fsqrt=~D)~%"
          c-add c-ldr c-fadd c-fsqrt))
