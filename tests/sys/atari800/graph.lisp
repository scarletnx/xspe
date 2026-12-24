;;;; graph.lisp - the graph of the picture of src/isa/antic against the processor's (tests/grv/rowsjudge.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :isel)
(define-rows-judge atari800-judge :rows sys.atari800::a8-rows :states sys.atari800::atari800-picture-state)
