;;;; abi.lisp - AMD R700 (TeraScale) shader ISA ABI (calling convention and C data model).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; 128 general-purpose registers R0..R127 (each vec4 of 32-bit channels XYZW; [R700ISA] ch. 4).
(defabi-isa-numbered r700 "R" 128)

;; AMD R700 (TeraScale) has no published C calling convention ([R700ISA]): automatic register
;; assignment, ILP32 data model, 8-byte double long double, 16-byte vec4 alignment.
(defabi-auto r700-terascale :isa r700
  :ref "[R700ISA] (no published C ABI, automatic assignment)"
  :unwind :flag
  :word-bits 32
  :align 16
  :c-model (:char-signed t :ldouble 8 :max-align 16))
