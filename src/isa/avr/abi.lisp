;;;; abi.lisp - Atmel/Microchip AVR calling conventions (AVR-GCC and AVRrc / AVRTINY) and C data model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; 32 x 8-bit GPRs R0-R31 plus 16-bit SP ([AVRISAM] ch. 2; DWARF 0-31 = R0-R31, 32 = SP).
(defabi-isa avr
  :gprs ("R0" "R1" "R2" "R3" "R4" "R5" "R6" "R7" "R8" "R9" "R10" "R11" "R12" "R13" "R14" "R15"
         "R16" "R17" "R18" "R19" "R20" "R21" "R22" "R23" "R24" "R25" "R26" "R27" "R28" "R29" "R30" "R31" "SP")
  :dwarf ("R0" "R1" "R2" "R3" "R4" "R5" "R6" "R7" "R8" "R9" "R10" "R11" "R12" "R13" "R14" "R15"
          "R16" "R17" "R18" "R19" "R20" "R21" "R22" "R23" "R24" "R25" "R26" "R27" "R28" "R29" "R30" "R31" "SP"))

;; AVR-GCC standard ABI ([AVR-GCC-ABI] *(unverified: from memory)*): arguments allocated left-to-right
;; in even-aligned pairs from R25:R24 down to R9:R8; return in R24 (8b), R25:R24 (16b), R25:R22 (32b),
;; R25:R18 (64b); R0 tmp_reg, R1 zero_reg; Y (R29:R28) optional frame pointer; R2-R17, R28-R29 callee-saved;
;; 16-bit int/ptr, 32-bit float/double/long double, signed char, 1-byte alignment.
(defabi avr-gcc :isa avr :ref "[AVR-GCC-ABI] *(unverified: from memory)*"
  :unwind :flag
  :word-bits 16
  :sp "SP" :grows :down :align 1 :red-zone 0
  :fp "R28" :fp-optional t :link :stack
  :args (:int ("R24" "R25" "R22" "R23" "R20" "R21" "R18" "R19" "R16" "R17" "R14" "R15" "R12" "R13" "R10" "R11" "R8" "R9"))
  :results (:int ("R24" "R25" "R22" "R23" "R20" "R21" "R18" "R19"))
  :callee-saved ("R2" "R3" "R4" "R5" "R6" "R7" "R8" "R9" "R10" "R11" "R12" "R13" "R14" "R15" "R16" "R17" "R28" "R29")
  :reserved ((:zero "R1") (:assembler "R0"))
  :c-model (:short 2 :int 2 :long 4 :llong 8 :ptr 2 :ldouble 4 :max-align 1 :char-signed t)
  :object-model nil)

;; AVR-GCC reduced core (AVRrc / AVRTINY: R16-R31 only) ([AVR-GCC-ABI] *(unverified: from memory)*):
;; R16 tmp_reg, R17 zero_reg, arguments in R25:R24 down to R21:R20, R18-R19 and R28-R29 callee-saved.
(defabi avr-tiny :isa avr :ref "[AVR-GCC-ABI] *(unverified: from memory)*"
  :unwind :flag
  :word-bits 16
  :sp "SP" :grows :down :align 1 :red-zone 0
  :fp "R28" :fp-optional t :link :stack
  :args (:int ("R24" "R25" "R22" "R23" "R20" "R21"))
  :results (:int ("R24" "R25" "R22" "R23"))
  :callee-saved ("R18" "R19" "R28" "R29")
  :reserved ((:zero "R17") (:assembler "R16"))
  :c-model (:short 2 :int 2 :long 4 :llong 8 :ptr 2 :ldouble 4 :max-align 1 :char-signed t)
  :object-model nil)
