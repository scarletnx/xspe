;;;; tc13.lisp - Infineon TriCore 1.3 CPU model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.tricore)

(define-tc-model tc13
  :rev :tc13 :cpu-id #x00000130
  :features (:tc13)
  :doc "Infineon TriCore TC1.3")
