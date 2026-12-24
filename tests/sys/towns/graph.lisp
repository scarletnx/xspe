;;;; graph.lisp - the graph of the picture of src/isa/townsvid/screen.lisp against the processor's (tests/grv/rowsjudge.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :isel)
(define-rows-judge towns-judge :rows sys.towns::towns-vid-rows :states sys.towns::towns-picture)
