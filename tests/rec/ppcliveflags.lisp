;;;; ppcliveflags.lisp - Multi-slot live-flags registration for PPC CFG liveness tests.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :rec)

(define-rec-guest-live-flags :ppu
  ((isa.ppc::cr t)
   (isa.ppc::xer (isa.ppc::ca))))
