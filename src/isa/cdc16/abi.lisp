;;;; abi.lisp - CDC 16-bit line (CDC 1700 / Cyber 18) calling convention and C data model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; 16-bit accumulators A and Q plus Cyber 18 index/general registers R1-R4.
(defabi-isa cdc16
  :gprs ("A" "Q" "R1" "R2" "R3" "R4"))

;; Automatic assignment for CDC 1700 / Cyber 18 (16-bit word-addressed big-endian ones' complement:
;; CHAR_BIT = 16, 16-bit short/int/ptr, 32-bit long, 64-bit long long).
(defabi-auto cdc16-auto :isa cdc16 :ref "[C1700RM] / automatic assignment (no published ABI)"
  :unwind :flag
  :word-bits 16
  :align 1
  :c-model (:char-bits 16 :short 1 :int 1 :long 2 :llong 4 :ptr 1 :ldouble 4 :max-align 1 :char-signed t))
