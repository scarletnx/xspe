;;;; graph.lisp - the graph of the picture of src/isa/uvi/uvi.lisp against the processor's (tests/grv/rowsjudge.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :isel)
(define-rows-judge arcadia-judge :rows sys.arcadia::arc-uvi-rows :states sys.arcadia::arcadia-picture)
