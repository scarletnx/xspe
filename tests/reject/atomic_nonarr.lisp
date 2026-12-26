;; SPDX-License-Identifier: GPL-3.0-or-later
;; atomic-aref on a non-array value is refused
(in-package :core)
(define-entry main "main" ()
  (host-write-udec (atomic-aref 42 0))
  nil)
