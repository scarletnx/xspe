;;;; cost.lisp - PA-RISC (HPPA) instruction cost pricing and GCC-derived CPU cost models.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; GCC -mschedule/-march models for PA-RISC 1.1 and 2.0 (PA-7000..PA-8500)
;;;; derived from GCC gcc/config/pa/pa.cc and pa-700.md..pa-8000.md [GCC16] *(unverified)*.

(in-package :isa.hppa)

(defmacro define-hppa-gcc-models (&body specs)
  `(progn
     ,@(loop for (name cpu arch doc . kw) in specs
             collect
             (destructuring-bind (&key (w 2) (io t) (ld 2) (mp 3) (alu-r 0.5) (ls-r 1.0)
                                       (fp-lat 2) (fp-r 1.0) (fd32 8) (fd64 15) max feat default)
                 kw
               (let ((alu-p (if (< alu-r 1.0) "ALU0 ALU1" "ALU0"))
                     (sm-p (if (<= w 2) "SM0" "SM0 SM1"))
                     (sm-r (if (<= w 2) 1.0 0.5))
                     (ls-p (if (< ls-r 1.0) "LS0 LS1" "LS0"))
                     (fm-p (if (< fp-r 1.0) "FMAC0 FMAC1" "FMAC0")))
                 `(defarchcost ,name :isa :hppa :default ,default
                    :doc ,(format nil "~A derived from GCC gcc/config/pa/pa.cc [GCC16] *(unverified)*" doc)
                    :props (:source :gcc :priority :gcc :gcc-backend "pa"
                            :gcc-cpu ,cpu :gcc-tune ,cpu :arch ,arch
                            :issue-width ,w :in-order ,io :load-use-latency ,ld :mispredict ,mp
                            :l1i-line 32 :l1d-line 32 :gpr-regs 32 :vector-regs 0
                            :cpu-features ,feat :features ,feat)
                    :rows
                    (((:alu :select :setcc :carry) 1 ,alu-r ,alu-p)
                     ((:shift :bitmanip :bitdeposit) 1 ,sm-r ,sm-p)
                     (:bitcnt 3 1.0 2 ,sm-p)
                     (:mul ,(+ fp-lat 2) 1.0 2 ,fm-p) (:mulh ,(+ fp-lat 3) 1.0 2 ,fm-p)
                     (:div32 32 32.0 8 "ALU0") (:div64 64 64.0 16 "ALU0")
                     (:branch 1 1.0 "ALU0") (:load ,ld ,ls-r ,ls-p) (:store 1 ,ls-r ,ls-p)
                     (:atomic 18 16.0 2 "LS0") (:fence 8 8.0 "LS0")
                     (:pause 4 4.0 "SYS") (:timestamp 4 2.0 "SYS")
                     (:crc 12 8.0 4 ,alu-p) (:libm 24 18.0 16 "FMAC0")
                     ((:fadd :fmul :fma :fround :fminmax :fcvt) ,fp-lat ,fp-r ,fm-p)
                     (:fcmp ,fp-lat 1.0 ,fm-p)
                     ((:fdiv32 :fsqrt32) ,fd32 ,(float fd32 1.0) ,(if (< fp-r 1.0) "FDIV0 FDIV1" "FDIV0"))
                     ((:fdiv64 :fsqrt64) ,fd64 ,(float fd64 1.0) ,(if (< fp-r 1.0) "FDIV0 FDIV1" "FDIV0"))
                     (:frcp 6 2.0 "FMAC0")
                     ((:cvt-i2f :cvt-f2i) ,(+ fp-lat 2) 1.0 2 "FMAC0")
                     ((:mov-f2i :mov-i2f) 5 1.0 2 ,ls-p)
                     ,@(when max
                         `((:valu 1 ,alu-r ,alu-p)
                           ((:vshift :vshuf :vperm) 1 ,sm-r ,sm-p)
                           (:vload ,ld ,ls-r ,ls-p) (:vstore 1 ,ls-r ,ls-p))))))))))

(define-hppa-gcc-models
  (hppa-pa7000-gcc "700" "1.1" "HP PA-7000 (PA-RISC 1.1, 1-wide in-order)"
   :w 1 :io t :ld 2 :mp 3 :alu-r 1.0 :ls-r 1.0 :fp-lat 3 :fp-r 1.0 :fd32 10 :fd64 12 :feat ("pa11"))
  (hppa-pa7100-gcc "7100" "1.1" "HP PA-7100 (PA-RISC 1.1, 2-wide int+FP in-order)"
   :w 2 :io t :ld 2 :mp 3 :alu-r 1.0 :ls-r 1.0 :fp-lat 2 :fp-r 1.0 :fd32 8 :fd64 15 :feat ("pa11"))
  (hppa-pa7100lc-gcc "7100LC" "1.1" "HP PA-7100LC (PA-RISC 1.1, 2-wide + MAX-1)"
   :w 2 :io t :ld 2 :mp 3 :alu-r 0.5 :ls-r 1.0 :fp-lat 2 :fp-r 1.0 :fd32 8 :fd64 15 :max t :feat ("pa11" "max1"))
  (hppa-pa7200-gcc "7200" "1.1" "HP PA-7200 (PA-RISC 1.1, 2-wide + assist cache)"
   :w 2 :io t :ld 2 :mp 3 :alu-r 0.5 :ls-r 1.0 :fp-lat 2 :fp-r 1.0 :fd32 8 :fd64 15 :feat ("pa11"))
  (hppa-pa7300lc-gcc "7300LC" "1.1" "HP PA-7300LC (PA-RISC 1.1, 2-wide + L1 + MAX-1)"
   :w 2 :io t :ld 2 :mp 3 :alu-r 0.5 :ls-r 1.0 :fp-lat 2 :fp-r 1.0 :fd32 8 :fd64 15 :max t :feat ("pa11" "max1"))
  (hppa-pa8000-gcc "8000" "2.0" "HP PA-8000 (PA-RISC 2.0, 4-wide OoO, 2x ALU, 2x SM, 2x LS, 2x FMAC)"
   :w 4 :io nil :ld 3 :mp 8 :alu-r 0.5 :ls-r 0.5 :fp-lat 3 :fp-r 0.5 :fd32 17 :fd64 31
   :max t :default t :feat ("pa20" "max2" "fmpyfadd"))
  (hppa-pa8200-gcc "8200" "2.0" "HP PA-8200 (PA-RISC 2.0, 4-wide OoO)"
   :w 4 :io nil :ld 3 :mp 8 :alu-r 0.5 :ls-r 0.5 :fp-lat 3 :fp-r 0.5 :fd32 17 :fd64 31
   :max t :feat ("pa20" "max2" "fmpyfadd"))
  (hppa-pa8500-gcc "8500" "2.0" "HP PA-8500 (PA-RISC 2.0, 4-wide OoO, on-chip L1)"
   :w 4 :io nil :ld 2 :mp 8 :alu-r 0.5 :ls-r 0.5 :fp-lat 3 :fp-r 0.5 :fd32 17 :fd64 31
   :max t :feat ("pa20" "max2" "fmpyfadd")))

(def-isa-cost-accessors hppa :models-fn hppa-models :model-isa-fn hppa-model-isa
  :default-model hppa-pa8000-gcc)
