;;;; ck802.lisp - C-SKY ABIv2 model CK802 (E1 + 1E2 + NVIC).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.csky)

(defmodel ck802 :family csky
  :doc "C-SKY ABIv2 CK802: E1 + 1E2 + NVIC"
  :abi 2
  :ngpr 32
  :sp-reg 14
  :fpu nil
  :features (:abiv2 :e1 :e2))
(defisa ck802 :width 32 :endian :little :state csky-cpu :doc "C-SKY ABIv2, model ck802")
