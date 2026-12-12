;;;; model/cy205.lisp - CDC Cyber 200 Model 205 processor model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.cy200)

(defmodel cy205 :family :cy200
  :features (:scalar :vector :control-vector :halfword :float)
  :doc "CDC Cyber 200 Model 205 scalar and memory-to-memory vector processor ([C205HR])")
