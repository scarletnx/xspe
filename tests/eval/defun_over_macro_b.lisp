;; SPDX-License-Identifier: GPL-3.0-or-later
;; DEFUN over another file's DEFMACRO is refused even with notinline (#867).
(in-package :fm)
(declaim (notinline m))
(defun m () :from-b)
(format t "m ~a~%" (m))
