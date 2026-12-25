;;;; abi.lisp - Signetics 2650 calling convention and C data model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; Shared R0 plus Bank 0 (R1-R3) and Bank 1 (R1P-R3P), 8 bits each; 8-level hardware RAS.
(defabi-isa s2650
  :gprs ("R0" "R1" "R2" "R3" "R1P" "R2P" "R3P"))

;; Automatic assignment for Signetics 2650 (8-bit big-endian, 15-bit paged address space -> 16-bit ptr).
(defabi-auto s2650-auto :isa s2650 :ref "[S2650-UM] / automatic assignment (no published ABI)"
  :unwind :flag
  :word-bits 16
  :align 1
  :link :stack
  :c-model (:short 2 :int 2 :long 4 :llong 8 :ptr 2 :ldouble 4 :max-align 1 :char-signed t))
