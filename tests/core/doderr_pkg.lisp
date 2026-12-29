;;;; doderr_pkg.lisp - WITH-SOA-SLOTS refuses a table symbol qualified from another package instead of falling back to CORE.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

(define-soa pkgtbl 8 (a u32))

(with-soa-slots (a) (cl-user::pkgtbl 1)
  a)
