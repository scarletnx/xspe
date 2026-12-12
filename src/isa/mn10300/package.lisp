;;;; package.lisp - the ISA.MN10300 package.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.mn10300
  (:use :cl :core)
  (:shadow #:fadd #:fsub #:fmul #:fdiv #:fsqrt #:fabs #:fneg))

(in-package :isa.mn10300)
