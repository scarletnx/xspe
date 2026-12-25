;;;; cost.lisp - OpenRISC 1000 GCC-derived CPU cost models and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; OpenRISC 1000 (OR1200, mor1kx Cappuccino/Espresso/ProntoEspresso) 32-bit
;;;; RISC cost models from GCC gcc/config/or1k/or1k.cc and or1k.md [GCC16] *(unverified)*.

(in-package :isa.or1k)

(defmacro def-or1k-gcc-models ((&key base-props base-rows fpu-rows (src :gcc-md)) &body specs)
  `(progn
     ,@(loop for (name defaultp gcc-cpu arch features doc fpu-p delta-props delta-rows . extra) in specs
             for props = (let ((out (copy-list base-props)))
                           (loop for (k v) on (list* :priority :gcc :gcc-cpu gcc-cpu :arch arch
                                                     :isa-features features delta-props)
                                 by #'cddr
                                 do (setf (getf out k) v))
                           out)
             for sf = (getf extra :soft-float)
             for rows = (append base-rows (when fpu-p fpu-rows) delta-rows)
             collect `(defarchcost ,name :isa :or1k :default ,defaultp :src ,src
                        :doc ,doc
                        :props ,props
                        ,@(when sf `(:soft-float ,sf))
                        :rows ,rows))))

(def-or1k-gcc-models
    (:base-props (:source "gcc/config/or1k/or1k.cc, or1k.md"
                  :issue-width 1 :in-order t :pipeline-stages 5 :branch-delay-slots 1
                  :ports ("ALU" "MUL" "DIV" "LSU" "BR" "FPU"))
     :base-rows
     (((:alu :shift :select :setcc :carry :bitcnt :bitmanip :mov-f2i :mov-i2f) 1 1 "ALU")
      (:bitdeposit 2 2 2 "ALU" :gcc-est) (:pause 1 1 "ALU" :gcc-est)
      (:timestamp 4 2 "ALU" :gcc-est) (:crc 8 6 4 "ALU" :gcc-est)
      (:mul 3 1 "MUL") (:mulh 4 2 "MUL") (:div32 33 33 "DIV") (:div64 72 68 34 "DIV" :gcc-rtx)
      (:branch 2 1 "BR") (:load 3 1 "LSU") (:store 1 1 "LSU")
      (:atomic 6 4 2 "LSU" :gcc-est) (:fence 6 6 "LSU" :gcc-est))
     :fpu-rows
     ((:libm 38 30 24 :gcc-est)
      ((:fadd :fround :fcvt :cvt-i2f :cvt-f2i) 4 1 "FPU")
      (:fmul 5 1 "FPU") (:fma 6 2 "FPU") (:fdiv32 17 16 "FPU") (:fdiv64 29 28 "FPU")
      (:fsqrt32 20 18 "FPU" :gcc-est) (:fsqrt64 34 32 "FPU" :gcc-est)
      (:frcp 12 10 "FPU" :gcc-est) (:fminmax 3 1 "FPU" :gcc-est) (:fcmp 2 1 "FPU")))
  ;; Primary default OR1K GCC model (unchanged costs)
  (or1k-gcc t "or1200" "or1k" (:orbis32 :delay-slot :mul :div :fpu-sp :fpu-dp)
   "OpenRISC 1000 (OR1200/mor1kx) 32-bit RISC cost model derived from GCC or1k.cc/or1k.md ([GCC16] *(unverified)*)"
   t () ())
  (or1200-gcc nil "or1200" "or1k" (:orbis32 :delay-slot :mul :div :mac :fpu-sp :fpu-dp)
   "OpenRISC OR1200 5-stage classic delay-slot core GCC cost model [GCC16] *(unverified)*"
   t () ())
  (mor1kx-cappuccino-gcc nil "mor1kx-cappuccino" "or1k" (:orbis32 :4stage :delay-slot :mul :div :cmov :sext :ror :fpu-sp :fpu-dp)
   "OpenRISC mor1kx Cappuccino 4-stage pipelined core GCC cost model [GCC16] *(unverified)*"
   t (:pipeline-stages 4) ((:load 2 1 "LSU") (:mul 2 1 "MUL") (:div32 32 32 "DIV")))
  (mor1kx-espresso-gcc nil "mor1kx-espresso" "or1k" (:orbis32 :2stage :no-delay-slot :mul :div :no-fpu)
   "OpenRISC mor1kx Espresso 2-stage low-area core (no delay slot, no FPU) GCC cost model [GCC16] *(unverified)*"
   nil (:pipeline-stages 2 :branch-delay-slots 0 :ports ("ALU" "MUL" "DIV" "LSU" "BR"))
   ((:load 2 2 "LSU") (:store 2 2 "LSU") (:branch 2 2 "BR") (:mul 4 4 "MUL"))
   :soft-float (42 48 100 220 110 240 34 18))
  (mor1kx-prontoespresso-gcc nil "mor1kx-prontoespresso" "or1k" (:orbis32 :2stage :no-delay-slot :fast-fetch :mul :div :no-fpu)
   "OpenRISC mor1kx ProntoEspresso 2-stage fast-fetch core (no delay slot, no FPU) GCC cost model [GCC16] *(unverified)*"
   nil (:pipeline-stages 2 :branch-delay-slots 0 :ports ("ALU" "MUL" "DIV" "LSU" "BR"))
   ((:load 2 1 "LSU") (:store 1 1 "LSU") (:branch 2 1 "BR") (:mul 3 2 "MUL"))
   :soft-float (38 44 94 205 102 225 30 16)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (def-isa-cost-accessors or1k :isas or1k :default-model or1k-gcc))
