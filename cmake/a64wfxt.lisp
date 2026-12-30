;;;; a64wfxt.lisp - select a :wfxt-capable A64 CPU model before reloading sys.lisp for waitgen.h (cmake/hosthw.cmake).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.a64)

(let* ((m (isa-model 'a64))
       (cur (copy-list (find-model m)))
       (feats (getf cur :features)))
  (unless (eq feats :all)
    (setf (getf cur :features) (adjoin :wfxt (copy-list feats))))
  (setf (getf cur :role) :cpu)
  (core::register-model m cur))
