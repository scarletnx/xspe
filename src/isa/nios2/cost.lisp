;;;; cost.lisp - Altera/Intel Nios II GCC-derived CPU cost models and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Altera/Intel Nios II (R1/e, R1/s, R1/f, R2/f) RISC soft-core cost models
;;;; from GCC gcc/config/nios2/nios2.cc and nios2.md (GCC 14 / [GCC16] *(unverified)*).

(in-package :isa.nios2)

(defmacro def-nios2-gcc-models ((&key base-props base-rows div-rows soft-float (src :gcc-md)) &body specs)
  `(progn
     ,@(loop for (name defaultp gcc-cpu arch features doc hw-div-p delta-props delta-rows . extra) in specs
             for props = (let ((out (copy-list base-props)))
                           (loop for (k v) on (list* :priority :gcc :gcc-cpu gcc-cpu :arch arch
                                                     :isa-features features delta-props)
                                 by #'cddr
                                 do (setf (getf out k) v))
                           out)
             for sd = (getf extra :soft-div)
             for sf = (if (member :soft-float extra) (getf extra :soft-float) soft-float)
             for rows = (append base-rows (when hw-div-p div-rows) delta-rows)
             collect `(defarchcost ,name :isa :nios2 :default ,defaultp :src ,src
                        :doc ,doc
                        :props ,props
                        ,@(when sd `(:soft-div ,sd))
                        ,@(when sf `(:soft-float ,sf))
                        :rows ,rows))))

(def-nios2-gcc-models
    (:base-props (:source "gcc/config/nios2/nios2.cc, nios2.md"
                  :issue-width 1 :in-order t :pipeline-stages 6
                  :ports ("ALU" "MUL" "DIV" "LSU" "BR"))
     :soft-float (16 18 36 64 40 72 14 10 "ALU")
     :base-rows
     (((:alu :shift :setcc :bitmanip :mov-f2i :mov-i2f) 1 1 "ALU") (:bitdeposit 2 1 "ALU")
      (:select 2 1 "ALU" :gcc-est) (:carry 2 2 2 "ALU" :gcc-est) (:bitcnt 4 3 3 "ALU" :gcc-est)
      (:pause 1 1 "ALU" :gcc-est) (:timestamp 4 2 "ALU" :gcc-est) (:crc 8 6 4 "ALU" :gcc-est)
      (:mul 3 1 "MUL") (:mulh 4 1 "MUL")
      (:branch 2 1 "BR") (:load 2 1 "LSU") (:store 1 1 "LSU")
      (:atomic 6 4 2 "LSU" :gcc-est) (:fence 6 6 "LSU" :gcc-est))
     :div-rows
     ((:div32 35 35 "DIV") (:div64 76 72 36 "DIV" :gcc-rtx)))
  ;; Primary default Nios II/f GCC model (unchanged costs)
  (nios2-f-gcc t "nios2-r1-f" "r1" (:r1 :fast :hw-mul :hw-mulx :hw-div)
   "Altera/Intel Nios II/f 6-stage RISC soft-core cost model derived from GCC nios2.cc/nios2.md (GCC 14 / [GCC16] *(unverified)*)"
   t () ())
  ;; GCC Nios II R1/e, R1/s, R1/f, R2/f variants
  (nios2-r1-e-gcc nil "nios2-r1-e" "r1" (:r1 :economy :no-hw-mul :no-hw-div)
   "Altera/Intel Nios II/e R1 economy non-pipelined core (no HW mul/div) GCC cost model [GCC16] *(unverified)*"
   nil (:pipeline-stages 1 :ports ("ALU" "LSU" "BR"))
   (((:alu :shift :setcc :bitmanip) 6 6 "ALU") (:branch 6 6 "BR") (:load 8 8 "LSU") (:store 6 6 "LSU")
    (:mul 65 65 40 :libgcc) (:mulh 90 90 55 :libgcc))
   :soft-div (120 260) :soft-float (70 80 180 340 200 380 60 40 "ALU"))
  (nios2-r1-s-gcc nil "nios2-r1-s" "r1" (:r1 :standard :hw-mul :no-hw-div)
   "Altera/Intel Nios II/s R1 5-stage standard core (HW mul, no HW div) GCC cost model [GCC16] *(unverified)*"
   nil (:pipeline-stages 5 :ports ("ALU" "MUL" "LSU" "BR"))
   ((:branch 3 1 "BR"))
   :soft-div (65 150))
  (nios2-r1-f-gcc nil "nios2-r1-f" "r1" (:r1 :fast :hw-mul :hw-mulx :hw-div)
   "Altera/Intel Nios II/f R1 6-stage fast core (HW mul/mulx/div, branch pred) GCC cost model [GCC16] *(unverified)*"
   t () ())
  (nios2-r2-f-gcc nil "nios2-r2-f" "r2" (:r2 :fast :cdx :bmx :hw-mul :hw-mulx :hw-div :ll-sc)
   "Altera/Intel Nios II/f R2 6-stage fast core (CDX 16-bit, BMU, LL/SC) GCC cost model [GCC16] *(unverified)*"
   t () ((:bitdeposit 1 1 "ALU") (:bitcnt 2 1 "ALU") (:atomic 4 2 2 "LSU"))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun nios2-find-insn (insn &optional isa)
    "Resolve INSN (an insn-info or symbol) in ISA or across loaded Nios II models."
    (cond ((insn-info-p insn) insn)
          (isa (find-insn isa insn))
          (t (loop for m in (reverse (nios2-models))
                   for i32 = (find insn (isa-insn-list (nios2-model-isa m 32)) :key #'insn-name)
                   for i16 = (and (nios2-model-prop m :cdx)
                                  (find insn (isa-insn-list (nios2-model-isa m 16)) :key #'insn-name))
                   when (or i32 i16) return (or i32 i16)))))

  (defun nios2-insn-cost (insn &optional (model 'nios2-f-gcc) isa)
    "-> the cost entry of Nios II instruction INSN under MODEL (default NIOS2-F-GCC)."
    (let ((i (nios2-find-insn insn isa)))
      (when (and i (insn-body i))
        (cost-sem-entry (insn-body i) model (insn-isa i) i))))

  (defun nios2-insn-cost-units (insn &optional (model 'nios2-f-gcc) isa)
    "-> the matcher cost units of Nios II instruction INSN under MODEL."
    (let ((e (nios2-insn-cost insn model isa)))
      (and e (cost-units e)))))
