;;;; avr5.lisp - AVR5 enhanced core model (e.g. ATmega328P: 16-bit PC, MUL, MOVW, LPMX, SPM, BREAK).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.avr)

(defmodel avr5 :family avr :isa avr
  :doc "AVR5: enhanced 16-bit PC core with MUL, MOVW, JMP/CALL, LPMX, SPM and BREAK (e.g. ATmega328P)"
  :features (:avr1200 :lpm :lpmx :sram :avr2 :mega :mul :movw :spm :brk))
