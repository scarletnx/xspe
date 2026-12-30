;;;; abierr_class.lisp - DEFABI rejects unknown register classes in :args or :results (src/core/abi.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :core)
(defabi-isa bad-cls-isa :gprs ("D0"))
(defabi bad-cls-abi :isa bad-cls-isa :ref "test" :word-bits 32
  :args (:int ("D0") :bogus ("D0")))
