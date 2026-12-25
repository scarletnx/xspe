;;;; abi.lisp - Broadcom VideoCore IV (VPU scalar core) ELF calling convention and C data model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; 32 scalar 32-bit registers R0..R31 (R24=GP, R25=SP, R26=LR, R29=TP, R30=SR, R31=PC; [VC4MAN]).
(defabi-isa videocore
  :gprs ("R0" "R1" "R2" "R3" "R4" "R5" "R6" "R7" "R8" "R9" "R10" "R11" "R12" "R13" "R14" "R15"
         "R16" "R17" "R18" "R19" "R20" "R21" "R22" "R23" "R24" "R25" "R26" "R27" "R28" "R29" "R30" "R31")
  :dwarf ("R0" "R1" "R2" "R3" "R4" "R5" "R6" "R7" "R8" "R9" "R10" "R11" "R12" "R13" "R14" "R15"
          "R16" "R17" "R18" "R19" "R20" "R21" "R22" "R23" "R24" "R25" "R26" "R27" "R28" "R29" "R30" "R31"))

;; VideoCore IV ELF ABI ([VC4MAN] / GCC vc4-elf): R0..R5 arguments, R0..R1 return values, R6..R23
;; callee-saved (R6 optional FP), R24 GP, R25 SP (4-byte aligned, grows down), R26 LR, R29 TP,
;; R30 SR, R31 PC; ILP32, signed char, 8-byte IEEE double long double.
(defabi vc4-elf :isa videocore :ref "[VC4MAN] / GCC vc4-elf ABI *(unverified: from memory)*"
  :unwind :flag
  :word-bits 32
  :sp "R25" :grows :down :align 4 :red-zone 0
  :fp "R6" :fp-optional t :link "R26"
  :args (:int ("R0" "R1" "R2" "R3" "R4" "R5"))
  :results (:int ("R0" "R1"))
  :callee-saved ("R6" "R7" "R8" "R9" "R10" "R11" "R12" "R13" "R14" "R15"
                 "R16" "R17" "R18" "R19" "R20" "R21" "R22" "R23")
  :reserved ((:gp "R24") (:tls "R29") (:platform "R30") (:pc "R31"))
  :c-model (:char-signed t :ldouble 8 :max-align 4)
  :object-model nil)
