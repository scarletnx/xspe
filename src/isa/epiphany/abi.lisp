;;;; abi.lisp - Adapteva Epiphany calling convention.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; [EPIPHANYARCH]: 64 unified 32-bit GPR / FP registers R0..R63 (R11=FP, R13=SP, R14=LR).
(defabi-isa-numbered epiphany "R" 64)

;; Adapteva Epiphany 32-bit ELF ABI: R0-R3 arguments, R0-R1 return value, R4-R11 callee-saved,
;; R11 optional FP, R13 SP (8-byte aligned), R14 LR *(unverified: from memory)*.
(defabi epiphany-elf :isa epiphany :ref "[EPIPHANYARCH] *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 0 :param-save 0)
  :u64-arg-align t
  :word-bits 32
  :sp "R13" :grows :down :align 8 :red-zone 0
  :fp "R11" :fp-optional t :link "R14"
  :args (:int ("R0" "R1" "R2" "R3"))
  :results (:int ("R0" "R1"))
  :callee-saved ("R4" "R5" "R6" "R7" "R8" "R9" "R10" "R11")
  :reserved ()
  :c-model (:char-signed t :ldouble 8 :max-align 8)
  :object-model nil)
