;;;; tc131.lisp - Infineon TriCore 1.3.1 CPU model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.tricore)

(define-tc-model tc131
  :rev :tc131 :cpu-id #x00000131
  :features (:tc13 :tc131 :fpu)
  :doc "Infineon TriCore TC1.3.1 (with FPU)")
