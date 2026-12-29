;;;; doderr_field.lisp - DEFINE-SOA refuses reserved field names that collide with table metadata/ops.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

(define-soa badtbl 8
  (count u32))
