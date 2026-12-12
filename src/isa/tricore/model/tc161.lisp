;;;; tc161.lisp - Infineon TriCore 1.6.1 CPU model (AURIX TC2xx).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.tricore)

(define-tc-model tc161
  :rev :tc161 :cpu-id #x00000161
  :features (:tc13 :tc131 :tc16 :tc161 :fpu)
  :doc "Infineon TriCore TC1.6.1 (AURIX TC2xx)")
