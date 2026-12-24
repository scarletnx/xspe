;;;; graph.lisp - the graph of the picture of src/isa/denise against the processor's (tests/grv/rowsjudge.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :isel)
(define-rows-judge amiga-judge :rows sys.amiga::amiga-rows :states sys.amiga::amiga-picture-state)
