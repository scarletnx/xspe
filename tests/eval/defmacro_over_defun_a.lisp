;; SPDX-License-Identifier: GPL-3.0-or-later
;; A DEFMACRO over another file's function is refused (#867), naming both places; same-file redefinition stays allowed.
(defpackage :mf (:use :cl))
(in-package :mf)
(defun local-f () :local-fn)
(defmacro local-f () :local-macro)
(format t "local ~a~%" (local-f))
(declaim (notinline f))
(defun f () :from-a)
