;;;; abi.lisp - Instructional minimal 32-bit RISC sample ISA calling convention and C data model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; 16 x 32-bit GPRs (register 0 hardwired ZERO, R1-R15 general purpose; src/isa/sample/sample.lisp).
(defabi-isa sample
  :gprs ("ZERO" "R1" "R2" "R3" "R4" "R5" "R6" "R7" "R8" "R9" "R10" "R11" "R12" "R13" "R14" "R15"))

;; Automatic assignment for sample 32-bit little-endian RISC ISA (skips ZERO; R15 SP, R14 FP).
(defabi-auto sample-auto :isa sample :ref "src/isa/sample/sample.lisp / automatic assignment (no published ABI)"
  :unwind :flag
  :word-bits 32
  :align 4
  :c-model (:short 2 :int 4 :long 4 :llong 8 :ptr 4 :ldouble 8 :max-align 4 :char-signed t))
