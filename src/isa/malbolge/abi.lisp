;;;; abi.lisp - Malbolge / Malbolge Unshackled registerless calling conventions and C data models.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; Malbolge is treated as registerless for C ABI assignment (ternary A/D/C machine state).
(defabi-isa malbolge
  :gprs ())

;; Automatic registerless ABI for classic Malbolge (10-trit cells, 0..59048, modeled as 16-bit cells).
(defabi-auto malbolge-auto :isa malbolge :ref "[MBSPEC] / automatic assignment (no published ABI)"
  :unwind :flag
  :word-bits 16
  :align 1
  :c-model (:char-bits 16 :short 1 :int 1 :long 2 :llong 4 :ptr 1 :ldouble 4 :max-align 1 :char-signed nil))

;; Automatic registerless ABI for Malbolge Unshackled (40-trit cells, modeled in 64-bit slots).
(defabi-auto malbolge64-auto :isa malbolge :ref "[ESO-MU] / automatic assignment (no published ABI)"
  :unwind :flag
  :word-bits 64
  :align 1
  :c-model (:char-bits 8 :short 2 :int 4 :long 8 :llong 8 :ptr 8 :ldouble 8 :max-align 1 :char-signed t))
