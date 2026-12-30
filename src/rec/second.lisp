;;;; second.lisp - loaded right after the first recompiler's package.lisp in a kit that has a second one for another
;;;; guest (src/rec/files.cmake, XSPE_MACHINE_REC_SECOND; docs/rec.md, "Two recompilers in one kit").
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :rec)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (setq rec-kit:*shared* t))

(declaim (type core:u8 rec-kit:*main*))
(defparameter rec-kit:*main* 0 "which recompiler owns the region and the link cells: 0 the first, 1 the second")
