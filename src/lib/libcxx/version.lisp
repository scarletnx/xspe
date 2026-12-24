;;;; version.lisp - <version>: the library feature-test macros.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The header defines macros only ([version.syn]), which the form cannot declare. A macro says that a feature is
;;;; there, so none is to be defined before the feature is.

(in-package :libcxx)

(defcxx "version" (:clause "[version.syn]"))
