;;;; callerr_signed.lisp - defcall must reject a signed parameter narrower than a register, naming it and what to take.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

(defstruct (ecall6 (:conc-name ecall6-))
  (box 0 :type (unsigned-byte 32)))

(defcall good-signed (cpu ecall6) ((v (signed-byte 64)) (n (unsigned-byte 16))) (signed-byte 16)
  (:memory nil :channels nil :blocking nil :registers nil :flags nil :end-block nil)
  (sext 16 (logxor (wrap 16 v) n)))
(format t "a signed parameter of 64 bits and a signed result are taken~%")

(defcall bad-signed (cpu ecall6) ((n (unsigned-byte 8)) (v (signed-byte 16))) nil
  (:memory nil :channels nil :blocking nil :registers nil :flags nil :end-block nil)
  (when (< v 0) (unless (= n 0) nil)))
