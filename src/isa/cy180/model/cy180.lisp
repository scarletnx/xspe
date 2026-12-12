;;;; model/cy180.lisp - CDC Cyber 180 Virtual State processor model (800/900 series).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.cy180)

(defmodel cy180 :family :cy180
  :features (:virtual-state :float :dual-state)
  :doc "CDC Cyber 180 64-bit Virtual State processor (800/900 series, [C180VS])")
