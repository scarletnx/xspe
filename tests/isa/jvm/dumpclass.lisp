;;;; dumpclass.lisp - JvmTest's class file (jvmtest.lisp) on stdout as hexadecimal, for a test that runs the
;;;; kit on it (tests/run/state.cmake).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.jvm)

(format t "~{~2,'0X~}~%" (jvm-class-bytes :se21 *jvmtest*))
