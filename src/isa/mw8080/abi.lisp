;;;; abi.lisp - Midway 8080 pixel shifter ISA calling convention and C data model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; Pixel shifter state registers X, Y, DATA, RGB (src/isa/mw8080/pixel.lisp).
(defabi-isa mw8080
  :gprs ("X" "Y" "DATA" "RGB"))

;; Automatic assignment for Midway 8080 pixel ISA (no published C ABI).
(defabi-auto mw8080-auto :isa mw8080 :ref "src/isa/mw8080/pixel.lisp / automatic assignment (no published ABI)"
  :unwind :flag
  :word-bits 16
  :align 1
  :c-model (:short 2 :int 2 :long 4 :llong 8 :ptr 2 :ldouble 4 :max-align 1 :char-signed nil))
