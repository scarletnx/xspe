;;;; abi.lisp - additional MIPS calling conventions (N32, N64, O64) beyond core's O32/EABI32/EABI64.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; DEFABI-ISA mips and DEFABI mips-o32, mips-eabi32, mips-eabi64 live in src/core/abi.lisp.

(in-package :core)

;; MIPS N32 ABI (SGI / Linux MIPS64 ILP32): 64-bit GPRs and FPRs with 32-bit pointers and long,
;; 8 integer argument registers R4-R11 (a0-a7), 8 float argument registers F12-F19, R2-R3 and
;; F0/F2 results, R16-R23, R28 (gp) and R30 callee-saved, R29 SP (16-byte aligned), R31 RA,
;; 16-byte IEEE quad long double *(unverified: from memory)*.
(defabi mips-n32 :isa mips :ref "[MIPSN32] *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 0 :param-save 0)
  :word-bits 64
  :sp "R29" :grows :down :align 16 :red-zone 0
  :fp "R30" :fp-optional t :link "R31"
  :args (:int ("R4" "R5" "R6" "R7" "R8" "R9" "R10" "R11")
         :float ("F12" "F13" "F14" "F15" "F16" "F17" "F18" "F19"))
  :results (:int ("R2" "R3") :float ("F0" "F2"))
  :callee-saved ("R16" "R17" "R18" "R19" "R20" "R21" "R22" "R23" "R28" "R30")
  :reserved ((:zero "R0") (:assembler "R1") (:kernel "R26") (:kernel "R27"))
  :c-model (:char-signed t :long 4 :ptr 4 :ldouble 16 :max-align 16)
  :object-model nil)

;; MIPS N64 ABI (SGI / Linux MIPS64 LP64): 64-bit pointers, long, GPRs, and FPRs, same register
;; assignment as N32, 16-byte stack alignment, 16-byte IEEE quad long double *(unverified: from memory)*.
(defabi mips-n64 :isa mips :ref "[MIPSN32] *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 0 :param-save 0)
  :word-bits 64
  :sp "R29" :grows :down :align 16 :red-zone 0
  :fp "R30" :fp-optional t :link "R31"
  :args (:int ("R4" "R5" "R6" "R7" "R8" "R9" "R10" "R11")
         :float ("F12" "F13" "F14" "F15" "F16" "F17" "F18" "F19"))
  :results (:int ("R2" "R3") :float ("F0" "F2"))
  :callee-saved ("R16" "R17" "R18" "R19" "R20" "R21" "R22" "R23" "R28" "R30")
  :reserved ((:zero "R0") (:assembler "R1") (:kernel "R26") (:kernel "R27"))
  :c-model (:char-signed t :ldouble 16 :max-align 16)
  :object-model nil)

;; MIPS O64 ABI (GCC 64-bit extension of O32): 64-bit GPRs/FPRs/pointers, 4 argument registers
;; R4-R7 and F12-F15, 8-byte stack alignment, 8-byte long double *(unverified: from memory)*.
(defabi mips-o64 :isa mips :ref "[SYSVMIPS] *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 0 :param-save 32)
  :word-bits 64
  :sp "R29" :grows :down :align 8 :red-zone 0
  :fp "R30" :fp-optional t :link "R31"
  :args (:int ("R4" "R5" "R6" "R7")
         :float ("F12" "F13" "F14" "F15"))
  :results (:int ("R2" "R3") :float ("F0" "F2"))
  :callee-saved ("R16" "R17" "R18" "R19" "R20" "R21" "R22" "R23" "R30")
  :reserved ((:zero "R0") (:assembler "R1") (:kernel "R26") (:kernel "R27") (:gp "R28"))
  :c-model (:char-signed t :ldouble 8 :max-align 8)
  :object-model nil)
