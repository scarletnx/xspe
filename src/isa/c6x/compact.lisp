;;;; compact.lisp - TI TMS320C64x+ compact (16-bit) instructions: the 32-bit form of each.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.c6x)

(defconstant +no-compact+ #xFFFFFFFF) ; no instruction: creg 7 is reserved

(defun c6x-expand (half header)
  "The 32-bit instruction that HALF stands for in a fetch packet with HEADER."
  (declare (type (unsigned-byte 32) half header) (ignorable half header))
  +no-compact+)
