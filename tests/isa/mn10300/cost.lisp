;;;; cost.lisp - MN10300 / AM33-2 cost model sanity test.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.mn10300)

(let ((c-add (mn10300-insn-cost-units 'add.1))
      (c-mul (mn10300-insn-cost-units 'mul.1))
      (c-div (mn10300-insn-cost-units 'div.0))
      (c-fadd (mn10300-insn-cost-units 'fadd.0))
      (c-fdiv (mn10300-insn-cost-units 'fdiv.0)))
  (assert (and (integerp c-add) (> c-add 0)))
  (assert (and (integerp c-mul) (> c-mul 0)))
  (assert (and (integerp c-div) (>= c-div c-add)))
  (assert (and (integerp c-fadd) (> c-fadd 0)))
  (assert (and (integerp c-fdiv) (>= c-fdiv c-fadd)))
  (format t "mn10300_cost: ok (add=~D mul=~D div=~D fadd=~D fdiv=~D)~%"
          c-add c-mul c-div c-fadd c-fdiv))
