;;;; ck610.lisp - C-SKY ABIv1 model CK610 (fixed 16-bit instructions, 16 GPRs).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.csky)

(defmodel ck610 :family csky
  :doc "C-SKY ABIv1 CK610: fixed 16-bit instructions, 16 GPRs (r0=SP, r15=LR)"
  :abi 1
  :ngpr 16
  :sp-reg 0
  :fpu nil
  :features (:abiv1))
(defisa ck610 :width 16 :endian :little :state csky-cpu :doc "C-SKY ABIv1, model ck610")
