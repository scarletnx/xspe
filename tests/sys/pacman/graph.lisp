;;;; graph.lisp - the graph of the picture of src/isa/pacvid/screen.lisp against the processor's (tests/grv/rowsjudge.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :isel)
(define-rows-judge pacman-judge :rows sys.pacman::pac-vid-rows :states sys.pacman::pacman-picture)
