;;;; abierr_reg.lisp - DEFABI rejects a :ptr register not in its ISA's :gprs (src/core/abi.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :core)
(defabi-isa bad-ptr-isa :gprs ("D0" "A0"))
(defabi bad-ptr-reg :isa bad-ptr-isa :ref "test" :word-bits 32
  :args (:int ("D0") :ptr ("Z9")))
