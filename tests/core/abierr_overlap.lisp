;;;; abierr_overlap.lisp - DEFABI rejects :ptr overlapping :int in :args or :results (src/core/abi.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :core)
(defabi-isa bad-ovl-isa :gprs ("D0" "A0"))
(defabi bad-ovl-ptr :isa bad-ovl-isa :ref "test" :word-bits 32
  :args (:int ("D0") :ptr ("D0")))
