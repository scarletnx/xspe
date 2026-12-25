;;;; cost.lisp - Renesas M32R/M32RX/M32R2 GCC-derived CPU cost models and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Mitsubishi/Renesas M32R, M32RX and M32R2 dual-issue (O/S-pipe) RISC+DSP
;;;; cost models from GCC gcc/config/m32r/m32r.cc and m32r.md [GCC16] *(unverified)*.

(in-package :isa.m32r)

(defmacro def-m32r-gcc-models ((&key base-props base-rows soft-float) &body specs)
  `(progn
     ,@(loop for (name defaultp gcc-cpu arch features doc delta-props delta-rows) in specs
             for props = (let ((out (copy-list base-props)))
                           (loop for (k v) on (list* :priority :gcc :gcc-cpu gcc-cpu :arch arch
                                                     :isa-features features delta-props)
                                 by #'cddr
                                 do (setf (getf out k) v))
                           out)
             collect `(defarchcost ,name :isa :m32r :default ,defaultp
                        :doc ,doc
                        :props ,props
                        :soft-float ,soft-float
                        :rows ,(append base-rows delta-rows)))))

(def-m32r-gcc-models
    (:base-props (:source "GCC gcc/config/m32r/m32r.cc, m32r.md [GCC16]"
                  :dispatch 2 :gpr-regs 16 :load-use-latency 3 :mispredict 3 :taken-branch-penalty 2
                  :ports ("O" "S"))
     :soft-float (30 34 64 116 68 124 22 12)
     :base-rows
     (((:alu :select :setcc :mov-f2i :mov-i2f) 1 0.5 "O S") (:branch 1 1 "O S")
      ((:shift :carry :bitmanip) 1 1 "O") ((:mul :mulh) 3 3 "O")
      (:div32 37 37 "O") (:div64 84 84 64 :gcc-soft)
      (:bitcnt 6 6 6 "O S" :gcc-soft) (:bitdeposit 3 3 3 "O S")
      (:crc 10 8 8 "O S" :gcc-soft) (:timestamp 4 4 "O")
      (:load 3 1 "S") (:store 1 1 "S") (:atomic 4 4 "S") (:fence 3 3 "S") (:pause 4 4)))
  ;; Primary default M32R GCC model (unchanged costs)
  (m32r-gcc t "m32r" "m32r" (:m32r :dsp-acc0)
   "Renesas M32R/M32R2 dual-issue 16-bit-pair RISC cost model from GCC m32r.cc and m32r.md [GCC16] *(unverified)*"
   () ())
  (m32rx-gcc nil "m32rx" "m32rx" (:m32r :m32rx :dual-issue :par16 :dsp-acc0 :dsp-acc1 :sat)
   "Renesas M32RX (-m32rx) dual-issue O/S-pipe + dual-accumulator DSP GCC cost model [GCC16] *(unverified)*"
   ()
   (((:mul :mulh) 2 1 "O") (:bitcnt 4 4 4 "O S")))
  (m32r2-gcc nil "m32r2" "m32r2" (:m32r :m32rx :m32r2 :dual-issue :par16 :dsp-acc0 :dsp-acc1 :sat :byte-div)
   "Renesas M32R2 (-m32r2) enhanced dual-issue RISC+DSP GCC cost model [GCC16] *(unverified)*"
   (:load-use-latency 2)
   (((:mul :mulh) 2 1 "O") (:div32 35 35 "O") (:load 2 1 "S") (:bitcnt 4 4 4 "O S"))))

(def-isa-cost-accessors m32r :isas m32r :default-model m32r-gcc)
