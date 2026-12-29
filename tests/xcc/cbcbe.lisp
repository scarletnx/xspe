;;;; cbcbe.lisp - the build model of a test that runs a big-endian target's image: the bitcode's data is big-endian.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :core)

(defmodel build :family build :role :build :features (:cbc-be))
