;;;; abi.lisp - PlayStation Vita SceGxm GPU command interface ABI and C data model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; SceGxm describes fixed-function GPU draw/command state (shader registers live in src/isa/usse).
(defabi-isa gxm :gprs ())

;; SceGxm has no C calling convention ([VITAHEADERS], [SCARLETNX]): automatic assignment with
;; 32-bit little-endian Vita GPU addresses (ILP32) and 8-byte double long double.
(defabi-auto gxm-vita :isa gxm
  :ref "[VITAHEADERS] / [SCARLETNX] (no published C ABI, automatic assignment)"
  :unwind :flag
  :word-bits 32
  :align 4
  :c-model (:char-signed t :ldouble 8 :max-align 4))
