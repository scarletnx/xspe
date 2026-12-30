;;;; guest-a64.lisp - A64 as a guest: the data pages a model with an MMU finds at once, for declarative isel.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Under EL0's models a load or store is one of the wide space already. A model with the MMU (a57) translates each,
;;;; and keeps the pages it found (src/isa/arm/a64/mmu.lisp, "The data pages"): that table is declared here, once for
;;;; every host, and each load and store of the ISA is covered through it. What the table does not have, an address
;;;; that is not aligned and an SP that is not are left to the interpreter's functions, which keep the page.

(in-package :isel)

(defmacro define-a64-data-pages ()
  (when (isa.a64::a64-has :mmu)
    '(progn
       (define-guest-page-map isa.a64::a64 isa.a64::a64-read :at (isa.a64::a64-load-pages cpu))
       (define-guest-page-map isa.a64::a64 isa.a64::a64-write :value 3 :at (isa.a64::a64-store-pages cpu))
       (define-guest-left-call isa.a64::a64 isa.a64::a64-sp-misaligned))))
(define-a64-data-pages)
