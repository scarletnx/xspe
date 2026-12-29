;;;; doderr_macrolet.lisp - WITH-SOA-SLOTS refuses a local MACROLET call that mentions a bound slot symbol.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

(define-soa mtbl 8 (a u32))

(with-soa-slots (a) (mtbl 1)
  (macrolet ((m (x) `(let ((,x 99)) ,x)))
    (m a)))
