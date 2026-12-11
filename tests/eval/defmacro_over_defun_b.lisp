;; SPDX-License-Identifier: GPL-3.0-or-later
;; DEFMACRO over another file's DEFUN is refused even when the function is notinline (#867).
(in-package :mf)
(defmacro f () :from-b)
(format t "f ~a~%" (f))
