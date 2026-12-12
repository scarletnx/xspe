;;;; ck807.lisp - C-SKY ABIv2 model CK807 (CK803 + 3E7 + MP_1E2 + CACHE).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.csky)

(defmodel ck807 :family csky
  :doc "C-SKY ABIv2 CK807: CK803 + 3E7 + MP_1E2 + CACHE"
  :abi 2
  :ngpr 32
  :sp-reg 14
  :fpu nil
  :features (:abiv2 :e1 :e2 :e3 :e7))
(defisa ck807 :width 32 :endian :little :state csky-cpu :doc "C-SKY ABIv2, model ck807")
