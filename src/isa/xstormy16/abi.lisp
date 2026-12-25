;;;; abi.lisp - Sanyo Xstormy16 GCC / ELF calling convention.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; 16 x 16-bit registers R0-R15 (R14 hardwired PSW, R15 SP)
(defabi-isa xstormy16
  :gprs ("R0" "R1" "R2" "R3" "R4" "R5" "R6" "R7" "R8" "R9" "R10" "R11" "R12" "R13" "R14" "R15")
  :dwarf ("R0" "R1" "R2" "R3" "R4" "R5" "R6" "R7" "R8" "R9" "R10" "R11" "R12" "R13" "R14" "R15"))

;; Sanyo Xstormy16 GCC ABI: 16-bit int/ptr, 32-bit long, upward-growing stack (:grows :up) on R15
;; (2-byte aligned; push/call post-increment SP), R13 optional FP, R2-R7 integer arguments,
;; R2/R2:R3 return value, R10-R13 callee-saved, R14 hardwired PSW, unsigned char.
(defabi xstormy16-elf :isa xstormy16 :ref "[XSTORMY16ABI] *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 0 :param-save 0)
  :word-bits 16
  :sp "R15" :grows :up :align 2 :red-zone 0
  :fp "R13" :fp-optional t :link :stack
  :args (:int ("R2" "R3" "R4" "R5" "R6" "R7"))
  :results (:int ("R2" "R3"))
  :callee-saved ("R10" "R11" "R12" "R13")
  :reserved ((:flags "R14"))
  :c-model (:char-signed nil :short 2 :int 2 :long 4 :llong 8 :ptr 2 :ldouble 8 :max-align 2)
  :object-model nil)
