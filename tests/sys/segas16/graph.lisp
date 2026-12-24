;;;; graph.lisp - the graph of the picture of src/isa/s16vid against the processor's (tests/grv/rowsjudge.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :isel)
(define-rows-judge s16-judge :rows sys.segas16::s16-rows :states sys.segas16::s16-picture)
