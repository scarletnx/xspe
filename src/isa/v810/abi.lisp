;;;; abi.lisp - NEC V810 and V850 EABI / ELF calling conventions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

(defabi-isa v810
  :gprs ("R0" "R1" "R2" "R3" "R4" "R5" "R6" "R7" "R8" "R9" "R10" "R11" "R12" "R13" "R14" "R15"
         "R16" "R17" "R18" "R19" "R20" "R21" "R22" "R23" "R24" "R25" "R26" "R27" "R28" "R29" "R30" "R31")
  :dwarf ("R0" "R1" "R2" "R3" "R4" "R5" "R6" "R7" "R8" "R9" "R10" "R11" "R12" "R13" "R14" "R15"
          "R16" "R17" "R18" "R19" "R20" "R21" "R22" "R23" "R24" "R25" "R26" "R27" "R28" "R29" "R30" "R31"))

;; NEC V810 ELF / GCC ABI: R3 SP (4-byte aligned), R31 LP (link), R29 optional FP, R6-R9 integer
;; arguments, R10/R10:R11 return value, R20-R29 callee-saved, R0 zero, R1 assembler temp, R2 handler
;; SP, R4 GP, R5 TP, R30 hardware mul/div hi/rem (caller-saved), signed char.
(defabi v810-elf :isa v810 :ref "[V810ABI] *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 0 :param-save 0)
  :word-bits 32
  :sp "R3" :grows :down :align 4 :red-zone 0
  :fp "R29" :fp-optional t :link "R31"
  :args (:int ("R6" "R7" "R8" "R9"))
  :results (:int ("R10" "R11"))
  :callee-saved ("R20" "R21" "R22" "R23" "R24" "R25" "R26" "R27" "R28" "R29")
  :reserved ((:zero "R0") (:assembler "R1") (:platform "R2") (:gp "R4") (:tls "R5"))
  :c-model (:char-signed t :ldouble 8 :max-align 4)
  :object-model nil)

;; NEC / Renesas V850 EABI / GCC v850-elf: R3 SP (4-byte aligned), R31 LP (link), R29 optional FP,
;; R6-R9 integer arguments, R10/R10:R11 return value, R20-R29 callee-saved, R0 zero, R1 assembler
;; temp, R4 GP, R5 TP, R30 element pointer (EP), signed char.
(defabi v850-elf :isa v810 :ref "[V850ABI] *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 0 :param-save 0)
  :word-bits 32
  :sp "R3" :grows :down :align 4 :red-zone 0
  :fp "R29" :fp-optional t :link "R31"
  :args (:int ("R6" "R7" "R8" "R9"))
  :results (:int ("R10" "R11"))
  :callee-saved ("R20" "R21" "R22" "R23" "R24" "R25" "R26" "R27" "R28" "R29")
  :reserved ((:zero "R0") (:assembler "R1") (:gp "R4") (:tls "R5") (:platform "R30"))
  :c-model (:char-signed t :ldouble 8 :max-align 4)
  :object-model nil)
