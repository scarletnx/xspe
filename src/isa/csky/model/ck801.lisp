;;;; ck801.lisp - C-SKY ABIv2 model CK801 (base 16/32-bit embedded core).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.csky)

(defmodel ck801 :family csky
  :doc "C-SKY ABIv2 CK801: base 16/32-bit core (CSKYV2_ISA_E1 | TRUST)"
  :abi 2
  :ngpr 16
  :sp-reg 14
  :fpu nil
  :features (:abiv2 :e1))
(defisa ck801 :width 32 :endian :little :state csky-cpu :doc "C-SKY ABIv2, model ck801")
