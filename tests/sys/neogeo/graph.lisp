;;;; graph.lisp - the graph of the Neo Geo's picture against the processor's, on random states (tests/grv/rowsjudge.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :isel)
(define-rows-judge neo-judge :rows sys.neogeo::lspc-rows :states sys.neogeo::neogeo-picture)
