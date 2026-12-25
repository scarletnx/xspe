;;;; abi.lisp - UNIVAC 1219 (18-bit) calling convention and C data model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; 18-bit lower and upper accumulators AL and AU (linked as 36-bit A; [PX3943]).
(defabi-isa u1219
  :gprs ("AL" "AU"))

;; Automatic assignment for UNIVAC 1219 (18-bit word-addressed big-endian ones' complement:
;; CHAR_BIT = 18, 18-bit short/int/ptr, 36-bit long, 72-bit long long and long double).
(defabi-auto u1219-auto :isa u1219 :ref "[PX3943] / automatic assignment (no published ABI)"
  :unwind :flag
  :word-bits 18
  :align 1
  :c-model (:char-bits 18 :short 1 :int 1 :long 2 :llong 4 :ptr 1 :ldouble 4 :max-align 1 :char-signed t))
