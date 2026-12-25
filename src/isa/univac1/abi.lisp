;;;; abi.lisp - UNIVAC I (12-character / 72-bit word) calling convention and C data model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; Single-word registers rA (accumulator), rX (transfer), rL (quotient/comparison), rF (extract mask) ([U1-M54]).
(defabi-isa univac1
  :gprs ("RA" "RX" "RL" "RF"))

;; Automatic assignment for UNIVAC I (big-endian, 12 x 6-bit character = 72-bit word-addressed:
;; CHAR_BIT = 72, 72-bit short/int/long/llong/ptr, 144-bit long double).
(defabi-auto univac1-auto :isa univac1 :ref "[U1-M54] / automatic assignment (no published ABI)"
  :unwind :flag
  :word-bits 72
  :align 1
  :c-model (:char-bits 72 :short 1 :int 1 :long 1 :llong 1 :ptr 1 :ldouble 2 :max-align 1 :char-signed t))
