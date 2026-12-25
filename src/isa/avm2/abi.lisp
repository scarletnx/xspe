;;;; abi.lisp - Adobe Flash ActionScript 3 (AVM2 / ABC) calling convention and C data model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; AVM2 (ABC v46.16 / SWF 9+) is a stack-based virtual machine with per-frame local slots and no
;; fixed architectural GPR file.
(defabi-isa avm2 :gprs ())

;; AVM2 C target (32-bit little-endian domain memory, ILP32, 8-byte IEEE double long double,
;; 8-byte max alignment); no formal C ABI specification ([AVM2]).
(defabi-auto avm2-abc :isa avm2
  :ref "[AVM2] (no published C ABI, automatic assignment)"
  :unwind :flag
  :word-bits 32
  :align 8
  :c-model (:char-signed t :ldouble 8 :max-align 8))
