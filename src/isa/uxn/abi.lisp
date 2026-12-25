;;;; abi.lisp - Uxn / Varvara registerless dual-stack calling convention and C data model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; Uxn is a registerless dual-stack machine (working stack wst, return stack rst; [UXNTAL7]).
(defabi-isa uxn
  :gprs ())

;; Automatic registerless stack ABI for Uxn (big-endian shorts/memory, 16-bit pointers/int, unsigned char).
(defabi-auto uxn-auto :isa uxn :ref "[UXNTAL7] / automatic assignment (no published ABI)"
  :unwind :flag
  :word-bits 16
  :align 1
  :c-model (:short 2 :int 2 :long 4 :llong 8 :ptr 2 :ldouble 4 :max-align 1 :char-signed nil))
