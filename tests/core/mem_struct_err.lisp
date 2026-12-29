;;;; mem_struct_err.lisp - compile-time error test for unaligned DEFMEM-STRUCT bitfields.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

(defmem-struct bad-unaligned-bf (:order :le)
  (a :type (unsigned-byte 3)))
