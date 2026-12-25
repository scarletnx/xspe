;;;; abi.lisp - Renesas RX ELF / GCC calling convention.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

(defabi-isa rx
  :gprs ("R0" "R1" "R2" "R3" "R4" "R5" "R6" "R7" "R8" "R9" "R10" "R11" "R12" "R13" "R14" "R15")
  :dwarf ("R0" "R1" "R2" "R3" "R4" "R5" "R6" "R7" "R8" "R9" "R10" "R11" "R12" "R13" "R14" "R15"))

;; Renesas RX GCC / ABI: R0 is SP (4-byte aligned, grows down), BSR/JSR pushes return PC on
;; stack, R1-R4 pass integer/float arguments, R1/R1:R2 return value, R6-R13 callee-saved (R6
;; optional FP), R5/R14-R15 caller-saved scratch, unsigned char.
(defabi rx-elf :isa rx :ref "[RXABI] *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 0 :param-save 0)
  :word-bits 32
  :sp "R0" :grows :down :align 4 :red-zone 0
  :fp "R6" :fp-optional t :link :stack
  :args (:int ("R1" "R2" "R3" "R4"))
  :results (:int ("R1" "R2"))
  :callee-saved ("R6" "R7" "R8" "R9" "R10" "R11" "R12" "R13")
  :reserved ()
  :c-model (:char-signed nil :ldouble 8 :max-align 4)
  :object-model nil)
