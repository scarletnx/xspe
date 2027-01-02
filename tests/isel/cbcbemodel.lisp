;;;; cbcbemodel.lisp - the build model of a big-endian target's translator (tools/cbcaot/model.lisp.in with :cbc-be), for
;;;; the searches of cbcbe.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :core)

(defmodel build :family build :role :build :features (:cbc-native :threads-host :cbc-be) :rec-slot-bits 8)
