;;;; microblaze.lisp - how MOP-SOLVE (src/rec/mopsolv.lisp) runs the ISA of the table mops/microblaze.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; isa: microblaze mbeb

(in-package :isa.microblaze)
(core::mop-solve "microblaze" :isas (microblaze)
  :make make-microblaze :step mb-step :word 32 :order :be :file (mb-r cpu) :data (22 23 24) :addr (25 26)
  :more (12 5 6 7 8 9 10 3 1) :settle 1 :nop (#x80 0 0 0))
