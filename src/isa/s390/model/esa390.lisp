;;;; esa390.lisp - ESA/390 CPU model (31-bit addressing, 16 ARs, 16 FPRs, IEEE BFP, RI facility).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.s390)

(define-s390-model esa390
  :arch :esa390 :addr-bits 31 :gpr-bits 32 :mode :esa :max-cpu :g5
  :features (:s360 :s370 :s370xa :esa390 :hfp :bfp :cr :ar :ri :bimodal)
  :doc "ESA/390 (31-bit addressing, access registers, IEEE BFP, relative/immediate)")
