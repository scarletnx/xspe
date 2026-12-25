;;;; cost.lisp - Sunplus S+core GCC-derived CPU cost models and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Historical GCC 4.9 gcc/config/score/ (score.c, score7.c, score.md) [GCC16]
;;;; *(unverified)* cost models for Sunplus S+core 3/5/5U/7/7D 32-bit RISC+DSP.

(in-package :isa.score)

(defmacro def-score-gcc-models ((&key base-props base-rows soft-float (src :gcc-md)) &body specs)
  `(progn
     ,@(loop for (name defaultp gcc-cpu arch features doc delta-props delta-rows) in specs
             for props = (let ((out (copy-list base-props)))
                           (loop for (k v) on (list* :priority :gcc :gcc-cpu gcc-cpu :arch arch
                                                     :isa-features features delta-props)
                                 by #'cddr
                                 do (setf (getf out k) v))
                           out)
             collect `(defarchcost ,name :isa :score :default ,defaultp :src ,src
                        :doc ,doc
                        :props ,props
                        :soft-float ,soft-float
                        :rows ,(append base-rows delta-rows)))))

(def-score-gcc-models
    (:base-props (:source "gcc/config/score/score.c, score7.c, score.md (GCC 4.9)"
                  :issue-width 1 :in-order t :pipeline-stages 7
                  :ports ("ALU" "CE" "LSU" "BR"))
     :soft-float (18 20 40 72 44 78 14 10 "CE")
     :base-rows
     (((:alu :shift :setcc :carry :bitcnt :bitmanip :mov-f2i :mov-i2f) 1 1 "ALU")
      ((:select :bitdeposit) 2 1 "ALU" :gcc-est) (:pause 1 1 "ALU" :gcc-est)
      (:timestamp 4 2 "ALU" :gcc-est) (:crc 8 6 4 "ALU" :gcc-est)
      (:mul 3 2 "CE") (:mulh 4 2 "CE") (:div32 34 34 "CE") (:div64 76 72 36 "CE" :gcc-rtx)
      (:branch 2 1 "BR") (:load 2 1 "LSU") (:store 1 1 "LSU")
      (:atomic 6 4 2 "LSU" :gcc-est) (:fence 6 6 "LSU" :gcc-est)))
  ;; Primary default S+core 7 GCC model (unchanged costs)
  (score7-gcc t "score7" "score7" (:score7 :16bit :pce :ce-dsp :ll-sc)
   "Sunplus S+core 7 32-bit RISC+DSP cost model derived from historical GCC 4.9 score.c/score.md ([GCC16] *(unverified)*)"
   () ())
  (score3-gcc nil "score3" "score3" (:score3 :16bit :48bit :ce-dsp)
   "Sunplus S+core 3 (-mscore3, 5-stage 16/32/48-bit) GCC cost model [GCC16] *(unverified)*"
   (:pipeline-stages 5) ((:mul 4 2 "CE") (:div32 36 36 "CE")))
  (score5-gcc nil "score5" "score5" (:score5 :16bit :ce-dsp)
   "Sunplus S+core 5 (-mscore5, 5-stage 16/32-bit) GCC cost model [GCC16] *(unverified)*"
   (:pipeline-stages 5) ((:div32 35 35 "CE")))
  (score5u-gcc nil "score5u" "score5u" (:score5 :score5u :16bit :unaligned :ce-dsp)
   "Sunplus S+core 5U (-mscore5u, unaligned load/store) GCC cost model [GCC16] *(unverified)*"
   (:pipeline-stages 5) ((:div32 35 35 "CE")))
  (score7d-gcc nil "score7d" "score7d" (:score7 :score7d :16bit :pce :ce-dsp :dsp-ext :ll-sc)
   "Sunplus S+core 7D (-mscore7d, 7-stage extended DSP MAC/SAT) GCC cost model [GCC16] *(unverified)*"
   (:has-dsp-simd t) ((:mul 2 1 "CE") (:mulh 3 1 "CE") (:div32 32 32 "CE"))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun score-insn-cost (insn &optional (isa 'score32) (model 'score7-gcc))
    "-> the cost-entry of S+core instruction INSN under MODEL (default SCORE7-GCC)."
    (let ((i (if (symbolp insn) (find-insn isa insn) insn)))
      (when (and i (insn-body i))
        (cost-sem-entry (insn-body i) model isa i))))

  (defun score-insn-cost-units (insn &optional (isa 'score32) (model 'score7-gcc))
    "-> the matcher cost units of S+core instruction INSN under MODEL."
    (cost-units (score-insn-cost insn isa model))))
