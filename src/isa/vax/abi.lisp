;;;; abi.lisp - DEC VAX 4BSD / NetBSD / ELF calling standard (CALLS/CALLG).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

(defabi-isa vax
  :gprs ("R0" "R1" "R2" "R3" "R4" "R5" "R6" "R7" "R8" "R9" "R10" "R11" "R12" "R13" "R14" "R15")
  :dwarf ("R0" "R1" "R2" "R3" "R4" "R5" "R6" "R7" "R8" "R9" "R10" "R11" "R12" "R13" "R14" "R15"))

;; VAX 4BSD / NetBSD / ELF C ABI (VAX Procedure Calling Standard): CALLS/CALLG creates a hardware
;; stack frame maintaining R14 SP (4-byte aligned), R13 FP (mandatory), and R12 AP (argument list
;; pointer). All arguments passed via argument list on stack, R0/R0:R1 return value (32/64-bit int
;; or F/D/G-float), R6-R11 callee-saved via entry mask, R15 PC.
(defabi vax-bsd :isa vax :ref "[VAXABI] *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 20 :param-save 0)
  :word-bits 32
  :sp "R14" :grows :down :align 4 :red-zone 0
  :fp "R13" :fp-optional nil :link :stack
  :stack-args "R12"
  :args (:int ())
  :results (:int ("R0" "R1"))
  :callee-saved ("R6" "R7" "R8" "R9" "R10" "R11")
  :reserved ((:pc "R15"))
  :c-model (:char-signed t :ldouble 8 :max-align 4)
  :object-model nil)
