;;;; grvfindbad.lisp - grv.lisp without the file of the rules that the build finds (XSPE_GRV_FOUND): the first node is an error that names it.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isel)

(defun gfb-run ()
  (grv-reset)
  (let ((a (grv "input" :imm 0)))
    (declare (type u32 a))
    (format t "a node was made: ~D~%" (grv "not" a))))
(gfb-run)
