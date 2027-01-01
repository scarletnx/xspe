;;;; standin.lisp - :core.standin package declaration (tables populated by <build>/gen/standin.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :core.standin
  (:use :cl :core)
  (:export #:*standins* #:*standin-bytes* #:*standin-off* #:*standin-data*
           #:standin-path #:standin-name #:standin-bytes #:standin-word))
