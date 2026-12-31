;;;; i386.lisp - the IA-32 model i386: Intel386 DX, SX.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The Intel386: no x87 on chip, none of the 486's instructions.
;;;; No x87: an ESC does nothing (a board with no coprocessor), or #NM as CR0 says.
;;;; Not described: bus and prefetch timing, the unused bits an instruction leaves.

(in-package :isa.i386)

(define-i386-model i386
  :doc "Intel386 DX, SX"
  :base (:msw-ones :treg)
  :optional ()
  :signature #x308
  :march ((() . "i486")))
