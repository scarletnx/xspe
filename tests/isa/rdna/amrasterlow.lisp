;;;; amrasterlow.lisp - lower amframe.lisp + amraster.lisp + grvrdna.lisp to C99 and verify compilation.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(defun present-pair-summary () nil)

(define-entry main "main" ()
  (let ((r (present-raster-memory 64 64 32)))
    (declare (type s32 r))
    (host-write-string "lower_am_raster: closed-open=") (host-write-dec r)
    (host-write-string " copy32=") (host-write-udec (amr-copy32-len))
    (host-write-string " copy16=") (host-write-udec (amr-copy16-len))
    (host-newline)))
