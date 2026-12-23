;;;; galias.lisp - unaliasable shared embedded struct across two slots must be refused (#4255)
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :core)

(defstruct ga-in (n 0 :type (unsigned-byte 32)))
(defstruct ga-pair (a (make-ga-in) :type ga-in) (b (make-ga-in) :type ga-in))
(defvar *ga-pair* (let ((x (make-ga-in))) (make-ga-pair :a x :b x)))
(declaim (type ga-pair *ga-pair*))

(define-entry main "main" ()
  (setf (ga-in-n (ga-pair-a *ga-pair*)) 7)
  (host-write-udec (ga-in-n (ga-pair-b *ga-pair*))) (host-newline)
  nil)
