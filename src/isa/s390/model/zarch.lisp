;;;; zarch.lisp - z/Architecture CPU model (64-bit addressing, 64-bit GPRs, z900..arch15).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.s390)

(define-s390-model zarch
  :arch :zarch :addr-bits 64 :gpr-bits 64 :mode :zarch :max-cpu :arch15
  :features (:s360 :s370 :s370xa :esa390 :zarch :hfp :bfp :cr :ar :ri :bimodal :g64 :ldisp :eimm :distinct :vx)
  :doc "z/Architecture (64-bit addressing and GPRs, z900 through arch15)")
