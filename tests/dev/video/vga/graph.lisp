;;;; graph.lisp - the graph of the picture of src/isa/vga against the processor's (tests/grv/rowsjudge.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :isel)
;; the rows are as wide as the widest picture there is; the states' pictures are 200 dots wide, and a judge takes no more
;; than 1024
(define-rows-judge vga-judge :rows dev.video.vga::vga-rows :states dev.video.vga::vga-picture-state :width 200)
