;;;; cost.lisp - Intel Itanium (IA-64) instruction cost pricing and GCC-derived EPIC CPU cost models.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; GCC -mtune models for Intel Itanium (itanium1/merced, itanium2/mckinley/
;;;; madison/montecito/tukwila/poulson) derived from GCC gcc/config/ia64/ia64.cc,
;;;; itanium1.md and itanium2.md [GCC16] *(unverified)* and [ITANIUM].

(in-package :isa.ia64)

(defmacro define-ia64-gcc-models (&body specs)
  `(progn
     ,@(loop for (name cpu tune arch doc . kw) in specs
             collect
             (destructuring-bind (&key (w 6) (bundles 2) (ld 1) (mp 6) (fp 4) (f2i 5) (i2f 6)
                                       (bitcnt 2) (vld 6) feat default)
                 kw
               (let ((alu-r (if (>= w 12) 0.125 0.17))
                     (alu-p (if (>= w 12) "I0 I1 I2 I3 M0 M1 M2 M3" "I0 I1 M0 M1 M2 M3"))
                     (f-r (if (>= w 12) 0.25 0.5))
                     (f-p (if (>= w 12) "F0 F1 F2 F3" "F0 F1")))
                 `(defarchcost ,name :isa :ia64 :default ,default
                    :doc ,(format nil "~A derived from GCC gcc/config/ia64/ia64.cc [GCC16] *(unverified)*" doc)
                    :props (:source :gcc :priority :gcc :gcc-backend "ia64"
                            :gcc-cpu ,cpu :gcc-tune ,tune :arch ,arch
                            :issue-width ,w :bundle-slots 3 :bundles-per-cycle ,bundles :epic t
                            :in-order t :load-use-latency ,ld :mispredict ,mp
                            :l1i-line 64 :l1d-line 64 :gpr-regs 128 :vector-regs 128
                            :cpu-features ,feat :features ,feat)
                    :rows
                    ((:alu 1 ,alu-r ,alu-p)
                     ((:select :setcc :carry) 1 0.25 "I0 I1 M0 M1")
                     ((:shift :bitmanip :bitdeposit) 1 0.5 "I0 I1")
                     (:bitcnt ,bitcnt 1.0 "I0")
                     (:branch 1 0.33 "B0 B1 B2")
                     (:load ,ld 0.5 "M0 M1") (:store 1 0.5 "M2 M3")
                     (:atomic 12 8.0 "M0") (:fence 8 8.0 "M0")
                     (:pause 4 4.0 "I0 M0") (:timestamp 6 4.0 "M0")
                     (:crc 8 4.0 4 "I0 I1") (:libm 20 12.0 16 ,f-p)
                     ((:mul :mulh :fadd :fmul :fma :frcp :fround :fminmax :fcvt :cvt-i2f :cvt-f2i) ,fp ,f-r ,f-p)
                     (:fcmp 2 ,f-r ,f-p)
                     (:div32 ,(+ 18 fp) 12.0 8 ,f-p) (:div64 ,(+ 24 fp) 16.0 10 ,f-p)
                     (:fdiv32 ,(+ 14 fp) 10.0 6 ,f-p) (:fdiv64 ,(+ 20 fp) 14.0 8 ,f-p)
                     (:fsqrt32 ,(+ 16 fp) 12.0 7 ,f-p) (:fsqrt64 ,(+ 22 fp) 16.0 9 ,f-p)
                     (:mov-f2i ,f2i 1.0 "M0") (:mov-i2f ,i2f 1.0 "M0")
                     ((:valu :vcmp :vshift :vmul :vshuf :vperm) 2 0.5 "I0 I1")
                     (:vload ,vld 0.5 "M0 M1") (:vstore 1 0.5 "M2 M3"))))))))

(define-ia64-gcc-models
  (ia64-itanium1-gcc "itanium1" "itanium1" "itanium1" "Intel Itanium (Merced, 6-wide EPIC)"
   :w 6 :bundles 2 :ld 2 :mp 9 :fp 5 :f2i 9 :i2f 9 :vld 9 :feat ("ia64" "itanium1" "fp82" "fpp"))
  (ia64-merced-gcc "merced" "itanium1" "itanium1" "Intel Itanium Merced (6-wide EPIC)"
   :w 6 :bundles 2 :ld 2 :mp 9 :fp 5 :f2i 9 :i2f 9 :vld 9 :feat ("ia64" "itanium1" "merced" "fp82" "fpp"))
  (ia64-itanium2-gcc "itanium2" "itanium2" "itanium2" "Intel Itanium 2 (McKinley/Madison, 6-wide EPIC)"
   :w 6 :bundles 2 :ld 1 :mp 6 :fp 4 :f2i 5 :i2f 6 :vld 6 :default t
   :feat ("ia64" "itanium2" "brl" "fp82" "fpp"))
  (ia64-mckinley-gcc "mckinley" "itanium2" "itanium2" "Intel Itanium 2 McKinley (6-wide EPIC)"
   :w 6 :bundles 2 :ld 1 :mp 6 :fp 4 :f2i 5 :i2f 6 :vld 6
   :feat ("ia64" "itanium2" "mckinley" "brl" "fp82" "fpp"))
  (ia64-madison-gcc "madison" "itanium2" "itanium2" "Intel Itanium 2 Madison (6-wide EPIC)"
   :w 6 :bundles 2 :ld 1 :mp 6 :fp 4 :f2i 5 :i2f 6 :vld 6
   :feat ("ia64" "itanium2" "madison" "brl" "fp82" "fpp"))
  (ia64-montecito-gcc "montecito" "itanium2" "itanium2" "Intel Itanium 9000/9100 Montecito (6-wide EPIC)"
   :w 6 :bundles 2 :ld 1 :mp 6 :fp 4 :f2i 5 :i2f 6 :vld 6
   :feat ("ia64" "itanium2" "montecito" "brl" "ld16" "fp82" "fpp"))
  (ia64-tukwila-gcc "tukwila" "itanium2" "itanium2" "Intel Itanium 9300 Tukwila (6-wide EPIC)"
   :w 6 :bundles 2 :ld 1 :mp 6 :fp 4 :f2i 5 :i2f 6 :vld 6
   :feat ("ia64" "itanium2" "tukwila" "brl" "ld16" "fp82" "fpp"))
  (ia64-poulson-gcc "poulson" "itanium2" "itanium2" "Intel Itanium 9500 Poulson (12-wide EPIC)"
   :w 12 :bundles 4 :ld 1 :mp 7 :fp 4 :f2i 5 :i2f 6 :bitcnt 1 :vld 6
   :feat ("ia64" "itanium2" "poulson" "brl" "ld16" "clz" "mpy4" "fp82" "fpp")))

(def-isa-cost-accessors ia64 :isas ia64 :default-model ia64-itanium2-gcc)
