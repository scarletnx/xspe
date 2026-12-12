;;;; profile.lisp - the Xbox Series X|S's build-time machine profile (device type, memory limits, names).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loaded by src/sys/xsx/files.cmake (overridden by XSPE_XBOX_PROFILE for
;;;; other machines on the shared Xbox family, such as src/sys/xone).
;;;; Facts from [BLACKWALL]: XboxScarlettAnaconda is device type 7; the
;;;; Series X title working set is 10 GiB GPU-optimal and 3.5 GiB standard.

(in-package :sys.xsx)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *xbox-form-name* "Xbox Series X")
  (defparameter *xbox-tag* "xsx"))

(defconstant +xbox-device-type+ 7)                 ; XboxScarlettAnaconda
(defconstant +xbox-gpu-optimal+ #x280000000)       ; 10 GiB
(defconstant +xbox-standard+ #xE0000000)           ; 3.5 GiB
(defconstant +xbox-esram-size+ 0)
