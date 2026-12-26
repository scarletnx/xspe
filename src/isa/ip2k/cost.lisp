;;;; cost.lisp - Ubicom IP2K GCC-derived CPU cost models and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Historical GCC 4.2 gcc/config/ip2k/ (ip2k.c, ip2k.md) [GCC16] *(unverified)*
;;;; cost models for Ubicom IP2022 and IP2022EXT 8-bit Harvard RISC cores.

(in-package :isa.ip2k)

(defmacro def-ip2k-gcc-models ((&key base-props base-rows soft-div soft-float) &body specs)
  `(progn
     ,@(loop for (name defaultp gcc-cpu arch features doc delta-props delta-rows) in specs
             for props = (let ((out (copy-list base-props)))
                           (loop for (k v) on (list* :priority :gcc :gcc-cpu gcc-cpu :arch arch
                                                     :isa-features features delta-props)
                                 by #'cddr
                                 do (setf (getf out k) v))
                           out)
             collect `(defarchcost ,name :isa :ip2k :default ,defaultp
                        :doc ,doc
                        :props ,props
                        :soft-div ,soft-div
                        :soft-float ,soft-float
                        :rows ,(append base-rows delta-rows)))))

(def-ip2k-gcc-models
    (:base-props (:gcc-backend "ip2k" :gcc-version "4.2" :word-bits 8 :gpr-regs 1 :vector-regs 0
                  :dispatch 1 :issue-width 1 :pipeline :in-order-3stage
                  :load-use-latency 1 :taken-branch-penalty 1 :mispredict 1
                  :has-hw-mul t :has-hw-div nil :has-fpu nil :soft-float t
                  :ports ("ALU" "MUL" "LSU" "BR"))
     :soft-div (650 2000)
     :soft-float (140 130 480 1600 500 1700 125 45)
     :base-rows
     (((:alu :shift :carry :bitmanip :fence :pause) 1 1 "ALU")
      (:select 3 3 2 "ALU") (:setcc 2 2 2 "ALU") ((:mov-f2i :mov-i2f) 4 4 4 "ALU") (:crc 12 12 10 "ALU")
      ((:mul :mulh) 1 1 "MUL") (:branch 2 2 "BR")
      ((:load :store :timestamp) 1 1 "LSU") (:atomic 2 2 "LSU")
      (:bitcnt 20 20 14 :libgcc) (:bitdeposit 24 24 16 :libgcc)))
  ;; Primary default IP2K GCC model (unchanged costs)
  (ip2k-gcc t "ip2022" "ip2022" (:ip2022 :harvard :hw-mul :skip)
   "Ubicom IP2022 8-bit Harvard RISC network processor historical GCC 4.2 cost model [GCC16] *(unverified)*"
   () ())
  (ip2022-gcc nil "ip2022" "ip2022" (:ip2022 :harvard :hw-mul :skip)
   "Ubicom IP2022 (-mip2022) 8-bit Harvard RISC GCC cost model [GCC16] *(unverified)*" () ())
  (ip2022ext-gcc nil "ip2022ext" "ip2022ext" (:ip2022 :ip2022ext :harvard :hw-mul :skip :ext-flash)
   "Ubicom IP2022EXT (-mip2022ext) extended-flash 8-bit Harvard RISC GCC cost model [GCC16] *(unverified)*"
   (:taken-branch-penalty 2) ((:branch 3 2 "BR") (:crc 10 10 8 "ALU"))))

(defun ip2k-insn-cost (insn &optional (model 'ip2k-gcc))
  "-> the cost-entry of IP2K instruction INSN under MODEL, and the kind it is priced as."
  (let ((i (if (symbolp insn) (find-insn 'ip2k insn) insn)))
    (when (and i (insn-body i))
      (cost-sem-entry (insn-body i) model 'ip2k i))))

(defun ip2k-insn-cost-units (name &optional cost-model)
  "Return COST-UNITS under COST-MODEL when supplied, or execution cycle count (1 ALU/bit/mov/mul, 2 branch/call/ret/skip) for NAME."
  (if cost-model
      (cost-units (ip2k-insn-cost name cost-model))
      (let ((n (string-upcase (symbol-name name))))
        (cond ((member n '("JMP" "CALL" "RET" "RETNP" "RETW_L" "RETI" "PAGE"
                           "SB" "SNB" "CSEW_L" "CSNEW_L" "CSEW_FR" "CSNEW_FR"
                           "INCSZ_FR" "INCSZW_FR" "DECSZ_FR" "DECSZW_FR"
                           "INCSNZ_FR" "INCSNZW_FR" "DECSNZ_FR" "DECSNZW_FR"
                           "PUSH_FR" "PUSH_L" "POP_FR" "FREAD" "FWRITE" "FERASE")
                       :test #'string=)
               2)
              (t 1)))))
