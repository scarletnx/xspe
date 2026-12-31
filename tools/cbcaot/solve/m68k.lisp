;;;; m68k.lisp - how MOP-SOLVE (src/rec/mopsolv.lisp) runs the ISA of the table mops/m68k.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; isa: m68k m68000

(in-package :isa.m68k)
(core::mop-solve "m68k"
  :stop (m68k-stop cpu) :isas (m68000) :make make-m68k :step m68000-step :word 32 :order :be
  :data (((aref (m68k-d cpu) 0) 0) ((aref (m68k-d cpu) 1) 1) ((aref (m68k-d cpu) 2) 2))
  :addr (((aref (m68k-a cpu) 0) 0) ((aref (m68k-a cpu) 1) 1)) :pad 6
  :more (((aref (m68k-d cpu) 3) 3) ((aref (m68k-d cpu) 4) 4) ((aref (m68k-d cpu) 5) 5) ((aref (m68k-a cpu) 7) 7)))
