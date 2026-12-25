;;;; abi.lisp - Fairchild / Intergraph CLIPPER calling convention (CLIX / System V).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; [DS100] p.10: 16 32-bit user integer registers R0..R15 (R14=FP, R15=SP).
(defabi-isa clipper
  :gprs ("R0" "R1" "R2" "R3" "R4" "R5" "R6" "R7" "R8" "R9" "R10" "R11" "R12" "R13" "R14" "R15")
  :dwarf ("R0" "R1" "R2" "R3" "R4" "R5" "R6" "R7" "R8" "R9" "R10" "R11" "R12" "R13" "R14" "R15"))

;; Intergraph CLIX / System V CLIPPER ABI: R0-R1 integer arguments, F0-F1 float arguments,
;; R0-R1 and F0 results, R6-R14 callee-saved, R14 FP, R15 SP (8-byte aligned, return address
;; pushed on stack by CALL); little-endian ILP32 *(unverified: from memory)*.
(defabi clipper-sysv :isa clipper :ref "[DS100] *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 0 :param-save 0)
  :word-bits 32
  :sp "R15" :grows :down :align 8 :red-zone 0
  :fp "R14" :fp-optional t :link :stack
  :args (:int ("R0" "R1") :float ("F0" "F1"))
  :results (:int ("R0" "R1") :float ("F0"))
  :callee-saved ("R6" "R7" "R8" "R9" "R10" "R11" "R12" "R13" "R14")
  :reserved ()
  :c-model (:char-signed t :ldouble 8 :max-align 8)
  :object-model nil)
