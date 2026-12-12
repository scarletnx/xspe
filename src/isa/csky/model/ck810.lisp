;;;; ck810.lisp - C-SKY ABIv2 model CK810 (CK807 + 7E10 + FPUv2).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.csky)

(defmodel ck810 :family csky
  :doc "C-SKY ABIv2 CK810: CK807 + 7E10 + FPUv2 (16 FP registers)"
  :abi 2
  :ngpr 32
  :sp-reg 14
  :fpu :v2
  :features (:abiv2 :e1 :e2 :e3 :e7 :e10 :fpuv2))
(defisa ck810 :width 32 :endian :little :state csky-cpu :doc "C-SKY ABIv2, model ck810")
