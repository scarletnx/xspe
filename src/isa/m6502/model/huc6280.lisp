;;;; huc6280.lisp - Hudson HuC6280 (PC Engine / TurboGrafx-16): 65C02 derivative with 21-bit MPR MMU.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.m6502)

(defm6502 huc6280
  :doc "Hudson HuC6280: CMOS 65C02 with 21-bit MPR MMU, ST0-ST2, TAM/TMA, block transfers, BSR, TST, SET and CSL/CSH"
  :features (:cmos :decimal :bitops :huc6280)
  :insn-bits 24 :rwidth 8 :dec-imm-adc #x59 :dec-imm-sbc #x00)
