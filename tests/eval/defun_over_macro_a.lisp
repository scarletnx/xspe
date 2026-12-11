;; SPDX-License-Identifier: GPL-3.0-or-later
;; A DEFUN over another file's macro is refused (#867), naming both places; same-file redefinition stays allowed.
(defpackage :fm (:use :cl))
(in-package :fm)
(defmacro local-m () :local-macro)
(defun local-m () :local-fn)
(format t "local ~a~%" (local-m))
(defmacro m () :from-a)
