;;;; abi.lisp - UNIVAC 1100 / Unisys 2200 (36-bit) calling convention and C data model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; 36-bit accumulators A0-A15 and non-aliasing index registers X1-X11 (X12-X15 alias A0-A3; [U1108-R1]).
(defabi-isa u1100
  :gprs ("A0" "A1" "A2" "A3" "A4" "A5" "A6" "A7" "A8" "A9" "A10" "A11" "A12" "A13" "A14" "A15"
         "X1" "X2" "X3" "X4" "X5" "X6" "X7" "X8" "X9" "X10" "X11"))

;; Automatic assignment for UNIVAC 1100 / 1108 / 2200 (36-bit ones' complement, big-endian,
;; 9-bit quarter-word characters: CHAR_BIT = 9, 18-bit short, 36-bit int/long/ptr, 72-bit llong/ldouble;
;; X9 SP, X10 FP, X11 LMJ link register).
(defabi-auto u1100-auto :isa u1100 :ref "[U1108-R1] / automatic assignment (no published ABI)"
  :unwind :flag
  :word-bits 36
  :align 4
  :sp "X9"
  :fp "X10"
  :link "X11"
  :c-model (:char-bits 9 :short 2 :int 4 :long 4 :llong 8 :ptr 4 :ldouble 8 :max-align 4 :char-signed t))
