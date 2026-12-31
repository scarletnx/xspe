;;;; ns32k.lisp - how MOP-SOLVE (src/rec/mopsolv.lisp) runs the ISA of the table mops/ns32k.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; isa: ns32k ns32532

(in-package :isa.ns32k)
(core::mop-solve "ns32k" :stop (ns32k-stop cpu) :exc (ns32k-exc cpu)
  :only ("addd" "subd" "andd" "ord" "xord" "movd" "movb" "movzbd" "movxbd" "lshd" "addr" "movqd" "addqd" "jump")
  :isas (ns32532) :make make-ns32k-cpu :step ns32532-step :word 32 :order :le :file (ns32k-r cpu) :data (0 1 2)
  :addr (3 4)
  ;; the operands' modes: the registers, a displacement from R3 or R4, an immediate
  :fix ((g1 0 1 2 3 4 11 12 20) (g2 0 1 2 3 4 11 12))
  ;; after the instruction: a constant of 4 bytes, or a displacement of 1 or, from C0h, 4 bytes; a count of -1 shifts right
  :tail ((0 1 #xC0 #xFF) (0) (0) (0 1)) :pad 1)
