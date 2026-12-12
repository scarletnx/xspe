;;;; s370xa.lisp - System/370-XA CPU model (31-bit bimodal addressing, BAS/BASR/BSM/BASSM).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.s390)

(define-s390-model s370xa
  :arch :s370xa :addr-bits 31 :gpr-bits 32 :mode :esa :max-cpu :g5
  :features (:s360 :s370 :s370xa :hfp :cr :bimodal)
  :doc "System/370-XA (31-bit bimodal addressing)")
