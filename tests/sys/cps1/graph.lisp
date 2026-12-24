;;;; graph.lisp - the graph of the CPS-1 picture against the processor's, on random states (tests/grv/rowsjudge.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :isel)
(define-rows-judge cps-judge :rows sys.cps1::cps-rows :states sys.cps1::cps1-picture)
