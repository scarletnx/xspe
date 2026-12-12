;;;; s360.lisp - System/360 CPU model (24-bit addressing, 32-bit GPRs, 4 HFP FPRs).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.s390)

(define-s390-model s360
  :arch :s360 :addr-bits 24 :gpr-bits 32 :mode :esa :max-cpu :g5
  :features (:s360 :hfp)
  :doc "System/360 (24-bit addressing, 32-bit GPRs)")
