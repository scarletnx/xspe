;;;; cost.lisp - FTDI FT32 GCC-derived CPU cost models and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; FTDI FT32 (FT32A FT90x / FT32B FT93x) 32-bit Harvard RISC MCU cost models
;;;; from GCC gcc/config/ft32/ft32.cc and ft32.md [GCC16] *(unverified)*.

(in-package :isa.ft32)

(defmacro def-ft32-gcc-models ((&key base-props base-rows soft-float) &body specs)
  `(progn
     ,@(loop for (name defaultp gcc-cpu arch features doc delta-props delta-rows) in specs
             for props = (let ((out (copy-list base-props)))
                           (loop for (k v) on (list* :priority :gcc :gcc-cpu gcc-cpu :arch arch
                                                     :isa-features features delta-props)
                                 by #'cddr
                                 do (setf (getf out k) v))
                           out)
             collect `(defarchcost ,name :isa :ft32 :default ,defaultp
                        :doc ,doc
                        :props ,props
                        :soft-float ,soft-float
                        :rows ,(append base-rows delta-rows)))))

(def-ft32-gcc-models
    (:base-props (:gcc-backend "ft32" :word-bits 32 :gpr-regs 32 :vector-regs 0
                  :dispatch 1 :issue-width 1 :pipeline :in-order
                  :load-use-latency 2 :taken-branch-penalty 1 :mispredict 1
                  :has-hw-mul t :has-hw-div t :has-fpu nil :soft-float t
                  :ports ("ALU" "FFU" "LSU" "BR"))
     :soft-float (36 28 75 240 95 260 30 16)
     :base-rows
     (((:alu :shift :bitmanip :bitdeposit :fence :pause :mov-f2i :mov-i2f) 1 1 "ALU")
      (:select 3 3 2 "ALU") ((:setcc :carry) 2 2 2 "ALU")
      (:mul 3 3 "FFU") (:mulh 4 4 "FFU") (:div32 34 34 "FFU") (:div64 160 160 45 :libgcc)
      (:branch 2 2 "BR") ((:load :store :timestamp) 2 2 "LSU") (:atomic 3 3 "LSU")
      (:bitcnt 16 16 10 :libgcc) (:crc 16 16 12 :libgcc)))
  ;; Primary default FT32 GCC model (unchanged costs)
  (ft32-gcc t "ft32a" "ft32a" (:ft32a :ffu :bitfield :harvard)
   "FTDI FT32 32-bit Harvard RISC MCU GCC cost model [GCC16] *(unverified)*" () ())
  (ft32a-gcc nil "ft32a" "ft32a" (:ft32a :ffu :bitfield :harvard)
   "FTDI FT32A (FT90x) 32-bit fixed-width Harvard MCU GCC cost model [GCC16] *(unverified)*" () ())
  (ft32b-gcc nil "ft32b" "ft32b" (:ft32a :ft32b :compress :ffu :bitfield :harvard)
   "FTDI FT32B (FT93x, 16-bit compressed ISA) Harvard MCU GCC cost model [GCC16] *(unverified)*"
   () ((:mul 2 2 "FFU") (:branch 2 1 "BR") (:load 2 1 "LSU") (:store 1 1 "LSU"))))

(def-isa-cost-accessors ft32 :isas ft32 :default-model ft32-gcc :unit-offset 500)
