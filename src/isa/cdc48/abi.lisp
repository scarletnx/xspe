;;;; abi.lisp - CDC 48-bit / 24-bit line (CDC 1604, 3600, 3300) calling conventions and C data models.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; Accumulators A and Q (48-bit on 1604/3600, 24-bit on 3300) and index registers B1-B6 (B0 = 0).
(defabi-isa cdc48
  :gprs ("A" "Q" "B1" "B2" "B3" "B4" "B5" "B6"))

;; Automatic assignment for CDC 1604 / 3600 (48-bit word-addressed big-endian ones' complement:
;; CHAR_BIT = 48, 48-bit short/int/long/ptr, 96-bit long long and long double).
(defabi-auto cdc48-auto :isa cdc48 :ref "[C1604RM] / automatic assignment (no published ABI)"
  :unwind :flag
  :word-bits 48
  :align 1
  :c-model (:char-bits 48 :short 1 :int 1 :long 1 :llong 2 :ptr 1 :ldouble 2 :max-align 1 :char-signed t))

;; Automatic assignment for CDC 3300 (24-bit word-addressed big-endian ones' complement:
;; CHAR_BIT = 24, 24-bit short/int/ptr, 48-bit long, 72-bit long long and long double).
(defabi-auto cdc24-auto :isa cdc48 :ref "[C3300RM] / automatic assignment (no published ABI)"
  :unwind :flag
  :word-bits 24
  :align 1
  :c-model (:char-bits 24 :short 1 :int 1 :long 2 :llong 3 :ptr 1 :ldouble 3 :max-align 1 :char-signed t))
