;;;; abi.lisp - Axis CRIS v32 and v10 calling conventions (ELF / Linux).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; [CRISV32PRM]: 16 32-bit general registers R0..R15 (R8=FP, R14=SP, R15=ACR on v32 / PC on v10).
(defabi-isa cris
  :gprs ("R0" "R1" "R2" "R3" "R4" "R5" "R6" "R7" "R8" "R9" "R10" "R11" "R12" "R13" "R14" "R15")
  :dwarf ("R0" "R1" "R2" "R3" "R4" "R5" "R6" "R7" "R8" "R9" "R10" "R11" "R12" "R13" "R14" "R15"))

;; Axis CRISv32 ELF / Linux ABI: R10-R13 arguments, R10-R11 return value, R9 struct-return
;; pointer, R0-R8 callee-saved, R8 optional FP, R14 SP (4-byte aligned), SRP special link
;; register *(unverified: from memory)*.
(defabi cris-elf :isa cris :ref "[CRISV32PRM] *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 0 :param-save 0)
  :word-bits 32
  :sp "R14" :grows :down :align 4 :red-zone 0
  :fp "R8" :fp-optional t :link :srp
  :args (:int ("R10" "R11" "R12" "R13"))
  :results (:int ("R10" "R11"))
  :struct-result "R9"
  :callee-saved ("R0" "R1" "R2" "R3" "R4" "R5" "R6" "R7" "R8")
  :reserved ()
  :c-model (:char-signed t :ldouble 8 :max-align 4)
  :object-model nil)

;; Axis CRISv10 ELF / Linux ABI: same calling convention as CRISv32, with R15 reserved as PC
;; *(unverified: from memory)*.
(defabi crisv10-elf :isa cris :ref "[CRISV32PRM] *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 0 :param-save 0)
  :word-bits 32
  :sp "R14" :grows :down :align 4 :red-zone 0
  :fp "R8" :fp-optional t :link :srp
  :args (:int ("R10" "R11" "R12" "R13"))
  :results (:int ("R10" "R11"))
  :struct-result "R9"
  :callee-saved ("R0" "R1" "R2" "R3" "R4" "R5" "R6" "R7" "R8")
  :reserved ((:pc "R15"))
  :c-model (:char-signed t :ldouble 8 :max-align 4)
  :object-model nil)
