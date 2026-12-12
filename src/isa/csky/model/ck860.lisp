;;;; ck860.lisp - C-SKY ABIv2 model CK860 (CK810 + 10E60 + 803R3 + FPUv3).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.csky)

(defmodel ck860 :family csky
  :doc "C-SKY ABIv2 CK860: CK810 + 10E60 + 803R3 + FPUv3 (32 FP registers)"
  :abi 2
  :ngpr 32
  :sp-reg 14
  :fpu :v3
  :features (:abiv2 :e1 :e2 :e3 :e7 :e10 :e60 :fpuv3))
(defisa ck860 :width 32 :endian :little :state csky-cpu :doc "C-SKY ABIv2, model ck860")
