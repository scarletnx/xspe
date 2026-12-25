;;;; abi.lisp - Apollo Guidance Computer (Block II) calling convention and C data model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; 15-bit ones' complement central registers A, L, Q (return address register for TC).
(defabi-isa agc
  :gprs ("A" "L" "Q"))

;; AGC Block II has no published C ABI: automatic assignment with Q as link register,
;; 15-bit word-addressed memory (CHAR_BIT = 15, 30-bit short/int, 45-bit long, 75-bit long long).
(defabi-auto agc-auto :isa agc :ref "[E2052] / automatic assignment (no published ABI)"
  :unwind :flag
  :word-bits 15
  :align 1
  :link "Q"
  :c-model (:char-bits 15 :short 2 :int 2 :long 3 :llong 5 :ptr 1 :ldouble 5 :max-align 1 :char-signed t))
