;;;; graph.lisp - the graph of the picture of src/isa/vic2/vic.lisp against the processor's (tests/grv/rowsjudge.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :isel)
(define-rows-judge c64-judge :rows sys.c64::vic-rows :states sys.c64::c64-picture)
