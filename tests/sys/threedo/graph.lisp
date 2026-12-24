;;;; graph.lisp - the graph of the picture of src/isa/vdl against the processor's (tests/grv/rowsjudge.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :isel)
(define-rows-judge threedo-judge :rows sys.threedo::vdl-rows :states sys.threedo::threedo-picture-state)
