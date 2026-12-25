;;;; abi.lisp - Texas Instruments TMS9900 GCC workspace calling convention.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; Workspace registers R0-R15 in RAM at WP + 2*n
(defabi-isa tms9900
  :gprs ("R0" "R1" "R2" "R3" "R4" "R5" "R6" "R7" "R8" "R9" "R10" "R11" "R12" "R13" "R14" "R15")
  :dwarf ("R0" "R1" "R2" "R3" "R4" "R5" "R6" "R7" "R8" "R9" "R10" "R11" "R12" "R13" "R14" "R15"))

;; GCC TMS9900 workspace ABI: R10 SP (word-aligned, grows down), R9 optional FP, R11 link
;; register (BL return address), R1-R4 integer args, R1/R1:R2 return value, R9 and R13-R15
;; (BLWP context links) callee-saved, R12 CRU base. 16-bit int/ptr, 32-bit long.
(defabi tms9900-elf :isa tms9900 :ref "[TMS9900GCC] *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 0 :param-save 0)
  :word-bits 16
  :sp "R10" :grows :down :align 2 :red-zone 0
  :fp "R9" :fp-optional t :link "R11"
  :args (:int ("R1" "R2" "R3" "R4"))
  :results (:int ("R1" "R2"))
  :callee-saved ("R9" "R13" "R14" "R15")
  :reserved ()
  :c-model (:char-signed t :short 2 :int 2 :long 4 :llong 8 :ptr 2 :ldouble 8 :max-align 2)
  :object-model nil)
