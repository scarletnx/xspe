;;;; graph.lisp - the graph of the picture of src/isa/vga against the processor's (tests/grv/rowsjudge.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :isel)
;; the rows are as wide as the widest picture there is; the states' pictures are 200 dots wide, and a judge takes no more
;; than 1024. The states from 24 on have text that goes on past the memory's end
(define-rows-judge vga-judge :rows dev.video.vga::vga-rows :states dev.video.vga::vga-picture-state :then (24 25 26) :width 200)
