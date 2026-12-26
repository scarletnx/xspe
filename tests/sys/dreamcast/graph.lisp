;;;; graph.lisp - the graph of the Dreamcast's shown picture (src/isa/scanout) against the processor's (tests/grv/rowsjudge.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :isel)
(define-rows-judge dreamcast-judge :rows sys.dreamcast::screen :states sys.dreamcast::dreamcast-picture)
