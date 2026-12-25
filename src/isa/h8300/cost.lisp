;;;; cost.lisp - Hitachi/Renesas H8/300 family GCC-derived CPU cost models and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hitachi/Renesas H8/300, H8/300H, H8S and H8SX CISC MCU cost models from GCC
;;;; gcc/config/h8300/h8300.cc and h8300.md [GCC16] *(unverified)*.

(in-package :isa.h8300)

(defmacro def-h8300-gcc-models ((&key base-props base-rows soft-float) &body specs)
  `(progn
     ,@(loop for (name defaultp gcc-cpu arch features doc delta-props delta-rows . extra) in specs
             for props = (let ((out (copy-list base-props)))
                           (loop for (k v) on (list* :priority :gcc :gcc-cpu gcc-cpu :arch arch
                                                     :isa-features features delta-props)
                                 by #'cddr
                                 do (setf (getf out k) v))
                           out)
             for sf = (if (member :soft-float extra) (getf extra :soft-float) soft-float)
             collect `(defarchcost ,name :isa :h8300 :default ,defaultp
                        :doc ,doc
                        :props ,props
                        ,@(when sf `(:soft-float ,sf))
                        :rows ,(append base-rows delta-rows)))))

(def-h8300-gcc-models
    (:base-props (:gcc-backend "h8300" :word-bits 32 :gpr-regs 8 :vector-regs 0
                  :dispatch 1 :issue-width 1 :pipeline :in-order-cisc
                  :load-use-latency 2 :taken-branch-penalty 1 :mispredict 1
                  :has-hw-mul t :has-hw-div t :has-fpu nil :soft-float t
                  :ports ("ALU" "MUL" "DIV" "LSU" "BR"))
     :soft-float (48 42 115 340 130 370 42 22)
     :base-rows
     (((:alu :shift :carry :bitmanip :fence :mov-f2i :mov-i2f) 1 1 "ALU")
      (:select 3 3 2 "ALU") (:setcc 2 2 2 "ALU") (:pause 2 2 "ALU") (:bitdeposit 12 12 8 "ALU")
      (:mul 4 4 "MUL") (:mulh 6 6 "MUL") (:div32 20 20 "DIV") (:div64 220 220 65 :libgcc)
      (:branch 2 2 "BR") ((:load :store :timestamp) 2 2 "LSU") (:atomic 4 4 "LSU")
      (:bitcnt 22 22 14 :libgcc) (:crc 18 18 12 :libgcc)))
  ;; Primary default H8/300 GCC model (unchanged costs)
  (h8300-gcc t "h8300" "h8300" (:h8300 :16bit)
   "Hitachi/Renesas H8/300H / H8S / H8SX CISC MCU GCC cost model [GCC16] *(unverified)*" () ())
  (h8300h-gcc nil "h8300h" "h8300h" (:h8300 :h8300h :32bit-regs :24bit-addr)
   "Hitachi/Renesas H8/300H (-mh) 32-bit GPR / 24-bit addr CISC GCC cost model [GCC16] *(unverified)*"
   (:addr-bits 24 :load-use-latency 4 :taken-branch-penalty 2)
   (((:alu :shift :carry :bitmanip) 2 2 "ALU") (:mul 14 14 "MUL") (:mulh 20 20 "MUL")
    (:div32 22 22 "DIV") (:branch 4 4 "BR") ((:load :store) 4 4 "LSU"))
   :soft-float (68 62 155 440 175 480 58 30))
  (h8300s-gcc nil "h8300s" "h8300s" (:h8300 :h8300h :h8300s :24bit-addr :mac :2bit-shift)
   "Hitachi/Renesas H8S (-ms) pipelined CISC+MAC GCC cost model [GCC16] *(unverified)*"
   (:addr-bits 24 :pipeline :in-order-3stage) ())
  (h8300sx-gcc nil "h8300sx" "h8300sx" (:h8300 :h8300h :h8300s :h8300sx :32bit-addr :barrel-shift :mul32 :div32)
   "Renesas H8SX (-msx) 32-bit flat CISC with 32x32 MUL/DIV and barrel shift GCC cost model [GCC16] *(unverified)*"
   (:addr-bits 32 :pipeline :in-order-4stage :load-use-latency 1)
   ((:mul 3 3 "MUL") (:mulh 4 4 "MUL") (:div32 18 18 "DIV") (:bitdeposit 4 4 3 "ALU")
    ((:load :store) 1 1 "LSU"))
   :soft-float (40 34 98 290 112 320 36 18)))

(def-isa-cost-accessors h8300 :models-fn h8300-models :model-isa-fn h8300-model-isa
  :default-model h8300-gcc)
