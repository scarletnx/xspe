;;;; videocore.lisp - how MOP-SOLVE (src/rec/mopsolv.lisp) runs the ISA of the table mops/videocore.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; isa: videocore vc4

(in-package :isa.videocore)
(core::mop-solve "videocore" :isas (videocore) :make make-vc4-cpu :step vc4-step :word 32 :order :le
  :file (vc4-cpu-r cpu) :data (0 1 2) :addr (3 4)
  ;; the operation of the ALU forms is a field: every one, not the registers' numbers
  :fix ((op 0 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20 21 22 23 24 25 26 27 28 29 30 31 32 33 34 35 36 37 38 39 40 41 42 43 44 45 46 47 48 49 50 51 52 53 54 55 56 57 58 59 60 61 62 63))
  :tail ((0 8) (0)) :pad 4)
