;;;; abi.lisp - TI PRU EABI / GCC calling convention.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

(defabi-isa pru
  :gprs ("R0" "R1" "R2" "R3" "R4" "R5" "R6" "R7" "R8" "R9" "R10" "R11" "R12" "R13" "R14" "R15"
         "R16" "R17" "R18" "R19" "R20" "R21" "R22" "R23" "R24" "R25" "R26" "R27" "R28" "R29" "R30" "R31")
  :dwarf ("R0" "R1" "R2" "R3" "R4" "R5" "R6" "R7" "R8" "R9" "R10" "R11" "R12" "R13" "R14" "R15"
          "R16" "R17" "R18" "R19" "R20" "R21" "R22" "R23" "R24" "R25" "R26" "R27" "R28" "R29" "R30" "R31"))

;; TI PRU EABI / GCC pru-elf calling convention: R2 SP (4-byte aligned, grows down), R3 return
;; address (R3.w2), R4 optional FP, R14-R29 integer arguments, R14/R14:R15 return value,
;; R4-R13 callee-saved, R30/R31 hardware I/O status registers (reserved), unsigned char.
(defabi pru-elf :isa pru :ref "[PRUABI] *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 0 :param-save 0)
  :word-bits 32
  :sp "R2" :grows :down :align 4 :red-zone 0
  :fp "R4" :fp-optional t :link "R3"
  :args (:int ("R14" "R15" "R16" "R17" "R18" "R19" "R20" "R21" "R22" "R23" "R24" "R25" "R26" "R27" "R28" "R29"))
  :results (:int ("R14" "R15"))
  :callee-saved ("R4" "R5" "R6" "R7" "R8" "R9" "R10" "R11" "R12" "R13")
  :reserved ((:platform "R30") (:platform "R31"))
  :c-model (:char-signed nil :ldouble 8 :max-align 4)
  :object-model nil)
