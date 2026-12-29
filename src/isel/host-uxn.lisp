;;;; host-uxn.lisp - Uxn as an isel host: 8- and 16-bit stack tiles from DEFINSN semantics.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The tiles are host-stack.lisp's, of a byte-stack machine: the working and
;;;; the return stack of bytes (src/isa/uxn/state.lisp), shorts with the high
;;;; byte below. An instruction with more than one result (DUP, SWP), one that
;;;; removes a byte it does not read (NIP), a move between the stacks, a memory
;;;; or device access and a jump are no tile.
;;;; The 64-bit cell routines of uxn.lisp are still written by hand.

(in-package :isel)

(define-stack-host uxn
  :stacks (("WSP" "+UXN-WST+") ("RSP" "+UXN-RST+")))
