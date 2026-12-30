;;;; i286.lisp - the IA-32 model i286: Intel 80286.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The 80286: 16-bit protected mode, addresses of 24 bits.
;;;; No x87: an ESC does nothing (a board with no coprocessor), or #NM as CR0 says.
;;;; Not described: bus and prefetch timing, the unused bits an instruction leaves.

(in-package :isa.i386)

(define-i386-model i286
  :doc "Intel 80286"
  :base (:no-386)
  :optional ()
  :signature nil
  :march ((() . "i486")))
