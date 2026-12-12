;;;; avrxmegau.lisp - AVR XMEGAU model (full standard + XMEGA + DES + RMW + 22-bit PC).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.avr)

(defmodel avrxmegau :family avr :isa avr
  :doc "AVR XMEGAU: complete AVR instruction set with 22-bit PC, EIND, ELPM, SPM Z+, DES and atomic RMW"
  :features (:avr1200 :lpm :lpmx :sram :avr2 :mega :mul :elpm :elpmx :spm :brk :eind :movw :spmx :des :rmw))
