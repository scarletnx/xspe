;;;; abi.lisp - National Semiconductor CompactRISC CRX calling convention.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; 16 32-bit general registers R0..R15 (R13=FP, R14=RA, R15=SP).
(defabi-isa crx
  :gprs ("R0" "R1" "R2" "R3" "R4" "R5" "R6" "R7" "R8" "R9" "R10" "R11" "R12" "R13" "R14" "R15")
  :dwarf ("R0" "R1" "R2" "R3" "R4" "R5" "R6" "R7" "R8" "R9" "R10" "R11" "R12" "R13" "R14" "R15"))

;; National Semiconductor CompactRISC CRX ELF ABI (GCC crx-elf): R2-R5 arguments, R0-R1 return
;; value, R7-R13 callee-saved, R13 optional FP, R14 RA link register, R15 SP (4-byte aligned)
;; *(unverified: from memory)*.
(defabi crx-elf :isa crx :ref "[CRXABI] *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 0 :param-save 0)
  :word-bits 32
  :sp "R15" :grows :down :align 4 :red-zone 0
  :fp "R13" :fp-optional t :link "R14"
  :args (:int ("R2" "R3" "R4" "R5"))
  :results (:int ("R0" "R1"))
  :callee-saved ("R7" "R8" "R9" "R10" "R11" "R12" "R13")
  :reserved ()
  :c-model (:char-signed t :ldouble 8 :max-align 4)
  :object-model nil)
