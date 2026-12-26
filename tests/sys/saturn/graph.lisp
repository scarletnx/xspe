;;;; graph.lisp - the graph of the picture of src/isa/satvdp/vdp2.lisp against the processor's (tests/grv/rowsjudge.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :isel)
(define-rows-judge saturn-judge :rows sys.saturn::vdp2-picture-rows :states sys.saturn::saturn-picture)
