;;;; nolock.lisp - xcc holds no lock, so nobody asks what a host function does while one is held.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; src/lib/hosts.lisp says it of its functions with HOST-DOES, which src/core/lock.lisp defines beside the locks and their check.
;;;; That file is not in xcc's list (srcs.cmake): with a lock declared, ctil walks every function of the program for what is
;;;; reached under it, which took xcc's step from half a minute to more than seven.

(in-package :core)

(defmacro host-does (class &rest names)
  "nothing: this program declares no lock (DEFLOCK)"
  (declare (ignore class names))
  nil)
