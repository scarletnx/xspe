;;;; package.lisp - Sunplus S+core (Score7 / Score3) ISA package.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.score
  (:use :cl :core)
  (:export #:score7-gcc #:score3-gcc #:score5-gcc #:score5u-gcc #:score7d-gcc
           #:score-insn-cost #:score-insn-cost-units))
