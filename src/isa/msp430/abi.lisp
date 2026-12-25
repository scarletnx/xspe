;;;; abi.lisp - TI MSP430 / MSP430X EABI calling conventions (16-bit small and 20-bit large) and C data models.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; 16 registers R0-R15: R0=PC, R1=SP, R2=SR/CG1, R3=CG2, R4-R15 general purpose; DWARF 0-15 = R0-R15.
(defabi-isa msp430
  :gprs ("R0" "R1" "R2" "R3" "R4" "R5" "R6" "R7" "R8" "R9" "R10" "R11" "R12" "R13" "R14" "R15")
  :dwarf ("R0" "R1" "R2" "R3" "R4" "R5" "R6" "R7" "R8" "R9" "R10" "R11" "R12" "R13" "R14" "R15"))

;; TI MSP430 EABI (16-bit small model) ([MSP430-EABI] SLAA534 *(unverified: from memory)*):
;; little-endian, 16-bit int/short/ptr, 32-bit long, 64-bit long long, 64-bit double/long double,
;; unsigned char, 2-byte stack alignment; R1 SP, R4 optional FP, R12-R15 arguments and return values,
;; R4-R10 callee-saved (R11 caller-saved scratch), R0 PC / R2 SR / R3 CG2 reserved.
(defabi msp430-eabi :isa msp430 :ref "[MSP430-EABI] SLAA534 *(unverified: from memory)*"
  :unwind :flag
  :word-bits 16
  :sp "R1" :grows :down :align 2 :red-zone 0
  :fp "R4" :fp-optional t :link :stack
  :args (:int ("R12" "R13" "R14" "R15"))
  :results (:int ("R12" "R13" "R14" "R15"))
  :callee-saved ("R4" "R5" "R6" "R7" "R8" "R9" "R10")
  :reserved ((:pc "R0") (:flags "R2") (:zero "R3"))
  :c-model (:short 2 :int 2 :long 4 :llong 8 :ptr 2 :ldouble 8 :max-align 2 :char-signed nil)
  :object-model nil)

;; TI MSP430X EABI (20-bit large data/code model) ([MSP430-EABI] SLAA534 *(unverified: from memory)*):
;; same register roles as msp430-eabi, with 20-bit registers and 4-byte (32-bit slot) pointers (:ptr 4).
(defabi msp430x-eabi :isa msp430 :ref "[MSP430-EABI] SLAA534 *(unverified: from memory)*"
  :unwind :flag
  :word-bits 20
  :sp "R1" :grows :down :align 2 :red-zone 0
  :fp "R4" :fp-optional t :link :stack
  :args (:int ("R12" "R13" "R14" "R15"))
  :results (:int ("R12" "R13" "R14" "R15"))
  :callee-saved ("R4" "R5" "R6" "R7" "R8" "R9" "R10")
  :reserved ((:pc "R0") (:flags "R2") (:zero "R3"))
  :c-model (:short 2 :int 2 :long 4 :llong 8 :ptr 4 :ldouble 8 :max-align 2 :char-signed nil)
  :object-model nil)
