;;;; manytargets.lisp - a build whose table of render targets is as large as the RSX's machine has it, for the tests that
;;;; load no build.lisp of their own (tests/present/targetmarks.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

(defmodel build :family build :role :build :machine :ps3 :mode :hle :rt-targets 2048 :features ())
