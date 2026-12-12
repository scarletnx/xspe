;;;; s370.lisp - System/370 CPU model (24-bit addressing, 32-bit GPRs, 16 CRs, S/370 extensions).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.s390)

(define-s390-model s370
  :arch :s370 :addr-bits 24 :gpr-bits 32 :mode :esa :max-cpu :g5
  :features (:s360 :s370 :hfp :cr)
  :doc "System/370 (24-bit addressing, 32-bit GPRs, control registers)")
