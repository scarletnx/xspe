;;;; abi.lisp - brainfuck registerless tape calling convention and C data model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; brainfuck has no general-purpose registers: all values live on the memory tape.
(defabi-isa bf
  :gprs ())

;; Automatic registerless memory/stack ABI for brainfuck (32-bit tape pointer, little-endian).
(defabi-auto bf-auto :isa bf :ref "[ESO-BF] / automatic assignment (no published ABI)"
  :unwind :flag
  :word-bits 32
  :align 1
  :c-model (:char-bits 8 :short 2 :int 4 :long 4 :llong 8 :ptr 4 :ldouble 8 :max-align 1 :char-signed nil))
