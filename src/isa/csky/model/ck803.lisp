;;;; ck803.lisp - C-SKY ABIv2 model CK803 (E1 + 1E2 + 2E3 + MP).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.csky)

(defmodel ck803 :family csky
  :doc "C-SKY ABIv2 CK803: E1 + 1E2 + 2E3 + MP"
  :abi 2
  :ngpr 32
  :sp-reg 14
  :fpu nil
  :features (:abiv2 :e1 :e2 :e3))
(defisa ck803 :width 32 :endian :little :state csky-cpu :doc "C-SKY ABIv2, model ck803")
