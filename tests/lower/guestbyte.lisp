;;;; guestbyte.lisp - lowering: a byte of the guest's text as the host's, and back, for a name that a guest asks the
;;;; host for. Each of the 256 comes back as it was. Expected: 256
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :core)
(define-entry main "main" ()
  (let ((same 0))
    (declare (type (unsigned-byte 32) same))
    (dotimes (i 256)
      (when (= (host-host-to-guest-byte (host-guest-to-host-byte i)) i) (setq same (+ same 1))))
    (host-write-udec same)
    (host-newline))
  nil)
#-ctil (main)
