;;;; abi.lisp - Toshiba MeP (Media embedded Processor) calling convention.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; 16 32-bit GPRs R0..R15 (R8=FP, R13=TP, R14=GP, R15=SP); dedicated LP control register.
(defabi-isa mep
  :gprs ("R0" "R1" "R2" "R3" "R4" "R5" "R6" "R7" "R8" "R9" "R10" "R11" "R12" "R13" "R14" "R15")
  :dwarf ("R0" "R1" "R2" "R3" "R4" "R5" "R6" "R7" "R8" "R9" "R10" "R11" "R12" "R13" "R14" "R15"))

;; Toshiba MeP ELF ABI (GCC mep-elf): R1-R4 arguments, R0-R1 return value, R5-R8 callee-saved,
;; R8 optional FP, R13 TP, R14 GP, R15 SP (4-byte aligned), LP dedicated link register
;; *(unverified: from memory)*.
(defabi mep-elf :isa mep :ref "[BINUTILS-MEP] *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 0 :param-save 0)
  :word-bits 32
  :sp "R15" :grows :down :align 4 :red-zone 0
  :fp "R8" :fp-optional t :link :lp
  :args (:int ("R1" "R2" "R3" "R4"))
  :results (:int ("R0" "R1"))
  :callee-saved ("R5" "R6" "R7" "R8")
  :reserved ((:tls "R13") (:gp "R14"))
  :c-model (:char-signed t :ldouble 8 :max-align 4)
  :object-model nil)
