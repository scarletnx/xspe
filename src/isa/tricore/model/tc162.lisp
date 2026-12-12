;;;; tc162.lisp - Infineon TriCore 1.6.2 CPU model (AURIX TC3xx).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.tricore)

(define-tc-model tc162
  :rev :tc162 :cpu-id #x00000162
  :features (:tc13 :tc131 :tc16 :tc161 :tc162 :fpu)
  :doc "Infineon TriCore TC1.6.2 (AURIX TC3xx)")
