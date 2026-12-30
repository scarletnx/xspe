;;;; i8086.lisp - the IA-32 model i8086: Intel 8086 and 8088.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The 8086 and 8088: 16-bit registers and addresses of 20 bits, no protected mode.
;;;; No x87: an ESC does nothing (a board with no coprocessor), or #NM as CR0 says.
;;;; Not described: bus and prefetch timing, the unused bits an instruction leaves.

(in-package :isa.i386)

(define-i386-model i8086
  :doc "Intel 8086 and 8088"
  :base (:no-186 :no-286 :no-386)
  :optional ()
  :signature nil
  :march ((() . "i486")))
