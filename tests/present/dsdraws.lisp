;;;; dsdraws.lisp - the DS's polygons and passes by the graphics chip from their rules, for the tests of its hosts: the nodes
;;;; that a build writes (src/sys/nds/gxcard.lisp is loaded after this).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isel)
(macrolet ((nodes () (written-pixel-nodes 'core::ndsgx-px-nodes 'isa.ndsgx::px))) (nodes))
(macrolet ((nodes () (written-pixel-nodes 'core::ndsgx-pass-nodes 'isa.ndsgx::pass))) (nodes))
