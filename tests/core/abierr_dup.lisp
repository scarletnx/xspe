;;;; abierr_dup.lisp - DEFABI rejects duplicate or overlapping :ptr registers (src/core/abi.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :core)
(defabi-isa bad-dup-isa :gprs ("D0" "A0" "A1"))
(defabi bad-dup-ptr :isa bad-dup-isa :ref "test" :word-bits 32
  :args (:int ("D0") :ptr ("A0" "A0")))
