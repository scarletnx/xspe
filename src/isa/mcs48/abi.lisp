;;;; abi.lisp - Intel MCS-48 (8048/8049) calling convention and C data model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; 8-bit accumulator A and internal RAM Bank 0 working registers R0-R7 (R0/R1 indirect pointers).
(defabi-isa mcs48
  :gprs ("A" "R0" "R1" "R2" "R3" "R4" "R5" "R6" "R7"))

;; Intel MCS-48 / PL/M-48 calling convention ([MCS48-UM] *(unverified: from memory)*):
;; 8-bit little-endian Harvard MCU with 8-level internal hardware return stack (:link :stack),
;; no general-purpose data stack pointer register (:sp nil), 16-bit int/ptr, unsigned char;
;; arguments in A, R2-R5, return in A (8b) / A:R2 (16b), R6-R7 callee-saved.
(defabi mcs48-cabi :isa mcs48 :ref "[MCS48-UM] / PL/M-48 calling convention *(unverified: from memory)*"
  :unwind :flag
  :word-bits 8
  :sp nil :grows :down :align 1 :red-zone 0
  :fp nil :link :stack
  :args (:int ("A" "R2" "R3" "R4" "R5"))
  :results (:int ("A" "R2"))
  :callee-saved ("R6" "R7")
  :reserved ()
  :c-model (:short 2 :int 2 :long 4 :llong 8 :ptr 2 :ldouble 4 :max-align 1 :char-signed nil)
  :object-model nil)
