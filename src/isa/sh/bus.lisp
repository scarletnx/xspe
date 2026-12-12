;;;; bus.lisp - a machine's memory map under SuperH's loads, stores and fetches (XSPE_SH_BUS).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loaded right after state.lisp (before any DEFSH body expands) when the
;;;; build's machine sets XSPE_SH_BUS (src/isa/sh/files.cmake): routes every
;;;; physical bus and P4 peripheral access through sh-bus-read8/16/32 and
;;;; sh-bus-write8/16/32, which the machine defines again (notinline).

(in-package :isa.sh)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun sh-bus-order ()
    (if (eq (getf (find-model (first (sh-models))) :endian) :little) :le :be)))

(defbus sh-bus sh :order (sh-bus-order) :addr-width 32 :sizes (8 16 32))
