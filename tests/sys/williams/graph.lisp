;;;; graph.lisp - the graph of the picture of src/isa/wmsvideo against the processor's (tests/grv/rowsjudge.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :isel)
(define-rows-judge williams-judge :rows sys.williams::wms-rows :states sys.williams::williams-picture-state)
