;;;; fontpath.lisp - APT's shared font stand-in path helper (reads :core.standin).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.ctr.hle)

(defmacro define-shared-font-path ()
  `(defun shared-font-path (ea)
     "the relative path of the shared font stand-in written at EA -> its length, 0 for none"
     (declare (type u32 ea) (ignorable ea))
     (put-literal ea ,(core.standin:standin-path 0))))
(define-shared-font-path)
