;;;; tc16.lisp - Infineon TriCore 1.6 CPU model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.tricore)

(define-tc-model tc16
  :rev :tc16 :cpu-id #x00000160
  :features (:tc13 :tc131 :tc16 :fpu)
  :doc "Infineon TriCore TC1.6")
