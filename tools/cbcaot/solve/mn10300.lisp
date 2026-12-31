;;;; mn10300.lisp - how MOP-SOLVE (src/rec/mopsolv.lisp) runs the ISA of the table mops/mn10300.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; isa: mn10300 am33

(in-package :isa.mn10300)
(core::mop-solve "mn10300" :stop (mn10300-stop cpu)
  ;; the accumulator is not the program's
  :without ("mac.0" "mac.1" "mac.2" "mac.3" "mac.4" "macu.0" "macu.1" "macu.2" "macu.3" "macu.4"
            "macb.0" "macb.1" "macb.2" "macb.3" "macb.4" "macbu.0" "macbu.1" "macbu.2" "macbu.3" "macbu.4"
            "mach.0" "mach.1" "mach.2" "mach.3" "mach.4" "machu.0" "machu.1" "machu.2" "machu.3" "machu.4"
            "dmach.0" "dmach.1" "dmach.2" "dmachu.0" "dmachu.1" "dmachu.2" "dmach_add.0" "dmach_add.1" "dmach_sub.0" "dmach_sub.1"
            "dmach_cmp.0" "dmach_cmp.1" "dmach_mov.0" "dmach_mov.1" "dmach_asr.0" "dmach_asr.1" "dmach_lsr.0" "dmach_lsr.1" "dmach_asl.0" "dmach_asl.1")
  :isas (am33) :make make-mn10300 :step am33-step :word 32 :order :le
  ;; d0-d3 are the places 12 to 15 of the file, a0-a3 8 to 11; an instruction names each kind by 0 to 3
  :data (((aref (mn10300-r cpu) 12) 0) ((aref (mn10300-r cpu) 13) 1) ((aref (mn10300-r cpu) 14) 2))
  :addr (((aref (mn10300-r cpu) 8) 0) ((aref (mn10300-r cpu) 9) 1)) :pad 4
  ;; an instruction's operands are in its encoding's :OPS: a kind and the position of its lowest bit
  :fields (lambda (i)
            (let ((e (find (insn-name i) *mn-encodings* :key #'mne-name)))
              (loop for o in (and e (mne-ops e))
                    for w = (case (first o) ((:dreg :areg) 2) (:rreg 4) (:simm8 8) (:imm8 8))
                    when w collect (list (first o) (second o) w))))
  ;; :rreg names all sixteen
  :fix ((rreg 8 9 12 13 14)))
