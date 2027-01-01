;;;; package.lisp - the package of isagen, the one generator of the committed gen files (tools/isagen/README.md)
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isagen
  (:use :cl)
  (:export #:setting #:need-setting #:die #:file-string #:file-lines #:split #:trim #:prefixp #:suffixp #:c-integer
           #:emit #:emit-line))
