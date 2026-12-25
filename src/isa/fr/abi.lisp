;;;; abi.lisp - Fujitsu FR / FR30 / FR60 calling convention.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; 16 32-bit general registers R0..R15 (R14=FP, R15=SP); dedicated RP return pointer.
(defabi-isa fr
  :gprs ("R0" "R1" "R2" "R3" "R4" "R5" "R6" "R7" "R8" "R9" "R10" "R11" "R12" "R13" "R14" "R15")
  :dwarf ("R0" "R1" "R2" "R3" "R4" "R5" "R6" "R7" "R8" "R9" "R10" "R11" "R12" "R13" "R14" "R15"))

;; Fujitsu FR30 / FR60 ELF ABI (GCC fr30-elf): R4-R7 arguments, R4-R5 return value, R8-R14
;; callee-saved, R14 optional FP, R15 SP (4-byte aligned), RP dedicated link register;
;; big-endian ILP32 *(unverified: from memory)*.
(defabi fr-elf :isa fr :ref "[FR30ABI] *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 0 :param-save 0)
  :word-bits 32
  :sp "R15" :grows :down :align 4 :red-zone 0
  :fp "R14" :fp-optional t :link :rp
  :args (:int ("R4" "R5" "R6" "R7"))
  :results (:int ("R4" "R5"))
  :callee-saved ("R8" "R9" "R10" "R11" "R12" "R13" "R14")
  :reserved ()
  :c-model (:char-signed t :ldouble 8 :max-align 4)
  :object-model nil)
