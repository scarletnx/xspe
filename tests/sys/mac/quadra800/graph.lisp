;;;; graph.lisp - the graph of the picture of src/isa/dafb against the processor's (tests/grv/rowsjudge.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :isel)
(define-rows-judge quadra800-judge :rows sys.mac::dafb-rows :states sys.mac::quadra-picture-state)
