;;;; i80186.lisp - the IA-32 model i80186: Intel 80186 and 80188, NEC V20 and V30.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The 80186 and 80188: the 8086 and PUSHA, POPA, BOUND, ENTER, LEAVE, INS, OUTS, shifts by a constant.
;;;; No x87: an ESC does nothing (a board with no coprocessor), or #NM as CR0 says.
;;;; Not described: bus and prefetch timing, the unused bits an instruction leaves.

(in-package :isa.i386)

(define-i386-model i80186
  :doc "Intel 80186 and 80188, NEC V20 and V30"
  :base (:no-286 :no-386)
  :optional ()
  :signature nil
  :march ((() . "i486")))
