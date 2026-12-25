;;;; abi.lisp - General Instrument CP1610 calling convention and C data model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; General registers R0-R6 (R4/R5 auto-increment indirect, R6 upward-growing SP; R7 is PC).
(defabi-isa cp1610
  :gprs ("R0" "R1" "R2" "R3" "R4" "R5" "R6"))

;; Automatic assignment for GI CP1610 (16-bit word-addressed big-endian, R6 grows upward).
(defabi-auto cp1610-auto :isa cp1610 :ref "[GI-CP1600] / automatic assignment (no published ABI)"
  :unwind :flag
  :word-bits 16
  :grows :up
  :align 1
  :sp "R6"
  :link :stack
  :c-model (:char-bits 16 :short 1 :int 1 :long 2 :llong 4 :ptr 1 :ldouble 4 :max-align 1 :char-signed t))
