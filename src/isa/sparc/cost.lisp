;;;; cost.lisp - SPARC instruction cost pricing and GCC-derived UltraSPARC CPU cost model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; UltraSPARC III / T4-class 64-bit SPARC v9 superscalar cost model from GCC
;;;; gcc/config/sparc/sparc.cc, ultra1_2.md, ultra3.md and niagara4.md [GCC16] *(unverified)*.

(in-package :isa.sparc)

(defarchcost sparc-ultrasparc-gcc :isa :sparc
  :doc "UltraSPARC III / T4-class 4-wide superscalar SPARC v9 core derived from GCC gcc/config/sparc/sparc.cc, ultra1_2.md, ultra3.md and niagara4.md [GCC16] *(unverified)*"
  :props (:source :gcc :gcc-backend "sparc" :gcc-tune "ultrasparc3/niagara4"
          :issue-width 4 :in-order t :load-use-latency 3 :mispredict 9
          :l1i-line 32 :l1d-line 64 :gpr-regs 32 :vector-regs 32
          :features ("v9" "vis" "popc"))
  :rows
  (((:alu :setcc) 1 0.5 "IEU0 IEU1") ((:shift :bitmanip) 1 1.0 "IEU0") ((:select :carry) 1 1.0 "IEU1")
   (:bitcnt 3 1.0 "IEU0") (:bitdeposit 2 1.0 "IEU0") (:crc 4 2.0 "IEU0")
   ((:mul :mulh) 6 4.0 "IMUL") (:div32 37 37.0 "IDIV") (:div64 69 69.0 "IDIV")
   (:branch 1 1.0 "BR") (:load 3 1.0 "LSU") (:store 1 1.0 "LSU")
   (:atomic 20 16.0 2 "LSU") (:fence 10 10.0 "LSU")
   (:pause 8 8.0 "SYS") (:timestamp 4 4.0 "SYS")
   ((:mov-f2i :mov-i2f) 4 1.0 "LSU") (:libm 22 16.0 16 "FPA")
   ((:fadd :fround :fminmax :fcvt :cvt-i2f :cvt-f2i) 4 1.0 "FPA") (:fcmp 3 1.0 "FPA") (:frcp 5 2.0 "FPA")
   (:fmul 4 1.0 "FPM") (:fma 8 2.0 2 "FPA FPM")
   (:fdiv32 17 17.0 "FPDIV") ((:fdiv64 :fsqrt32) 20 20.0 "FPDIV") (:fsqrt64 29 29.0 "FPDIV")
   ;; VIS 64-bit media SIMD on FPA/FPM
   ((:valu :vcmp :vshift) 2 1.0 "FPA") (:vmul 4 1.0 "FPM") (:vshuf 2 1.0 "FPM")
   (:vload 4 1.0 "LSU") (:vstore 1 1.0 "LSU")))

(def-isa-cost-accessors sparc :isas sparc :default-model sparc-ultrasparc-gcc)
