;;;; cost.lisp - SPARC instruction cost pricing and GCC-derived CPU cost models.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; GCC -mcpu/-mtune models for SPARC v7/v8/v9 derived from GCC
;;;; gcc/config/sparc/sparc.cc and *.md (cypress, supersparc, hypersparc, leon,
;;;; leon5, sparclet, sparclite, ultra1_2, ultra3, niagara..m8) [GCC16] *(unverified)*.

(in-package :isa.sparc)

(defmacro define-sparc-gcc-models (&body specs)
  `(progn
     ,@(loop for (name cpu arch doc . kw) in specs
             collect
             (destructuring-bind (&key (w 1) (io t) (ld 2) (mp 4) (l1i 32) (l1d 32)
                                       (mul 6) (mul-r 2.0) (d32 37) (d64 69)
                                       fp vis soft-div soft-float feat default)
                 kw
               (let* ((alu-r (cond ((>= w 4) 0.5) ((>= w 2) 0.5) (t 1.0)))
                      (alu-p (if (>= w 2) "IEU0 IEU1" "IEU"))
                      (lsu-r (if (and (>= w 4) (not io)) 0.5 1.0))
                      (rows
                        `(((:alu :setcc) 1 ,alu-r ,alu-p)
                          ((:shift :bitmanip) 1 1.0 "IEU0")
                          ((:select :carry) 1 1.0 ,(if (>= w 2) "IEU1" "IEU"))
                          (:bitcnt ,(if (member "popc" feat :test #'string=) 3 6) 1.0 "IEU0")
                          (:bitdeposit 2 1.0 "IEU0") (:crc 4 2.0 "IEU0")
                          ((:mul :mulh) ,mul ,mul-r "IMUL")
                          ,@(unless soft-div
                              `((:div32 ,d32 ,(float d32 1.0) "IDIV")
                                (:div64 ,d64 ,(float d64 1.0) "IDIV")))
                          (:branch 1 1.0 "BR") (:load ,ld ,lsu-r "LSU") (:store 1 ,lsu-r "LSU")
                          (:atomic 20 16.0 2 "LSU") (:fence 10 10.0 "LSU")
                          (:pause 8 8.0 "SYS") (:timestamp 4 4.0 "SYS")
                          ,@(when fp
                              (destructuring-bind (fa fm fd32 fd64 fs32 fs64) fp
                                `(((:mov-f2i :mov-i2f) 4 1.0 "LSU")
                                  (:libm 22 16.0 16 "FPA")
                                  ((:fadd :fround :fminmax :fcvt :cvt-i2f :cvt-f2i) ,fa 1.0 "FPA")
                                  (:fcmp ,(max 1 (1- fa)) 1.0 "FPA") (:frcp ,(1+ fa) 2.0 "FPA")
                                  (:fmul ,fm 1.0 "FPM")
                                  (:fma ,(if (member "fmaf" feat :test #'string=) fm (+ fa fm))
                                        ,(if (member "fmaf" feat :test #'string=) 1.0 2.0)
                                        ,(if (member "fmaf" feat :test #'string=) 1 2) "FPA FPM")
                                  (:fdiv32 ,fd32 ,(float fd32 1.0) "FPDIV")
                                  (:fdiv64 ,fd64 ,(float fd64 1.0) "FPDIV")
                                  (:fsqrt32 ,fs32 ,(float fs32 1.0) "FPDIV")
                                  (:fsqrt64 ,fs64 ,(float fs64 1.0) "FPDIV"))))
                          ,@(when vis
                              `(((:valu :vcmp :vshift) 2 1.0 "FPA")
                                (:vmul 4 1.0 "FPM") (:vshuf 2 1.0 "FPM")
                                (:vload ,(1+ ld) 1.0 "LSU") (:vstore 1 1.0 "LSU"))))))
                 `(defarchcost ,name :isa :sparc :default ,default
                    :doc ,(format nil "~A derived from GCC gcc/config/sparc/sparc.cc [GCC16] *(unverified)*" doc)
                    :props (:source :gcc :priority :gcc :gcc-backend "sparc"
                            :gcc-cpu ,cpu :gcc-tune ,cpu :arch ,arch
                            :issue-width ,w :in-order ,io :load-use-latency ,ld :mispredict ,mp
                            :l1i-line ,l1i :l1d-line ,l1d :gpr-regs 32 :vector-regs ,(if vis 32 0)
                            :cpu-features ,feat :features ,feat)
                    ,@(when soft-div `(:soft-div ,soft-div))
                    ,@(when soft-float `(:soft-float ,soft-float))
                    :rows ,rows))))))

(define-sparc-gcc-models
  (sparc-v7-gcc "v7" "v7" "SPARC v7 (Cypress CY7C601) 1-wide core"
   :w 1 :io t :ld 2 :mp 2 :mul 18 :mul-r 18.0 :soft-div (40 80) :fp (5 7 20 35 28 50) :feat ("v7"))
  (sparc-v8-gcc "v8" "v8" "SPARC v8 1-wide scalar core"
   :w 1 :io t :ld 2 :mp 3 :mul 5 :mul-r 5.0 :d32 20 :d64 40 :fp (4 5 18 32 24 44) :feat ("v8"))
  (sparc-supersparc-gcc "supersparc" "v8" "TI SuperSPARC 3-wide in-order v8 core"
   :w 3 :io t :ld 2 :mp 3 :mul 4 :mul-r 4.0 :d32 20 :d64 40 :fp (3 3 6 9 8 12) :feat ("v8" "supersparc"))
  (sparc-hypersparc-gcc "hypersparc" "v8" "Ross hyperSPARC 2-wide in-order v8 core"
   :w 2 :io t :ld 2 :mp 3 :mul 17 :mul-r 17.0 :d32 37 :d64 70 :fp (2 2 8 12 17 20) :feat ("v8" "hypersparc"))
  (sparc-leon-gcc "leon" "v8" "Gaisler LEON2 5-stage in-order v8 core"
   :w 1 :io t :ld 2 :mp 3 :mul 5 :mul-r 5.0 :d32 35 :d64 70 :fp (4 4 16 17 24 25) :feat ("v8" "leon"))
  (sparc-leon3-gcc "leon3" "v8" "Gaisler LEON3 7-stage in-order v8 core"
   :w 1 :io t :ld 2 :mp 4 :mul 4 :mul-r 4.0 :d32 35 :d64 70 :fp (4 4 16 17 24 25) :feat ("v8" "leon3" "casa"))
  (sparc-leon5-gcc "leon5" "v8" "Gaisler LEON5 2-wide in-order v8 core"
   :w 2 :io t :ld 2 :mp 4 :mul 3 :mul-r 1.0 :d32 35 :d64 70 :fp (4 4 16 17 24 25) :feat ("v8" "leon5" "casa"))
  (sparc-sparclet-gcc "sparclet" "v8" "TEMIC SPARClet embedded v8 core"
   :w 1 :io t :ld 2 :mp 2 :mul 2 :mul-r 2.0 :d32 35 :d64 70 :soft-float (28 32 60 110 64 120 22 12)
   :feat ("v8" "sparclet"))
  (sparc-sparclite-gcc "sparclite" "v8" "Fujitsu SPARClite embedded v8 core"
   :w 1 :io t :ld 2 :mp 2 :mul 5 :mul-r 5.0 :d32 35 :d64 70 :soft-float (28 32 60 110 64 120 22 12)
   :feat ("v8" "sparclite"))
  (sparc-v9-gcc "v9" "v9" "Generic 64-bit SPARC v9 2-wide core"
   :w 2 :io t :ld 3 :mp 5 :l1d 64 :mul 6 :mul-r 4.0 :d32 37 :d64 69 :fp (4 4 13 22 16 28) :feat ("v9"))
  (sparc-ultrasparc-gcc "ultrasparc" "v9" "UltraSPARC I/II/III 4-wide superscalar SPARC v9 core"
   :w 4 :io t :ld 3 :mp 9 :l1d 64 :mul 6 :mul-r 4.0 :d32 37 :d64 69 :fp (4 4 17 20 20 29)
   :vis t :default t :feat ("v9" "vis" "popc"))
  (sparc-ultrasparc3-gcc "ultrasparc3" "v9" "UltraSPARC III/IV 4-wide superscalar SPARC v9 core"
   :w 4 :io t :ld 3 :mp 9 :l1d 64 :mul 6 :mul-r 4.0 :d32 37 :d64 69 :fp (4 4 17 20 20 29)
   :vis t :feat ("v9" "vis" "vis2" "popc"))
  (sparc-niagara-gcc "niagara" "v9" "UltraSPARC T1 (Niagara) CMT SPARC v9 core"
   :w 1 :io t :ld 3 :mp 5 :l1i 32 :l1d 16 :mul 11 :mul-r 11.0 :d32 72 :d64 72 :fp (7 7 36 64 40 68)
   :vis t :feat ("v9" "vis" "vis2" "niagara"))
  (sparc-niagara2-gcc "niagara2" "v9" "UltraSPARC T2 (Niagara 2) 2-wide CMT SPARC v9 core"
   :w 2 :io t :ld 3 :mp 6 :l1i 32 :l1d 16 :mul 6 :mul-r 6.0 :d32 35 :d64 67 :fp (6 6 23 37 26 40)
   :vis t :feat ("v9" "vis" "vis2" "popc" "niagara2"))
  (sparc-niagara3-gcc "niagara3" "v9" "SPARC T3 (Niagara 3) 2-wide CMT SPARC v9 core"
   :w 2 :io t :ld 3 :mp 6 :l1i 32 :l1d 16 :mul 6 :mul-r 6.0 :d32 35 :d64 67 :fp (6 6 23 37 26 40)
   :vis t :feat ("v9" "vis" "vis2" "vis3" "fmaf" "popc" "niagara3"))
  (sparc-niagara4-gcc "niagara4" "v9" "SPARC T4/T5 (Niagara 4, S3) 2-wide OoO SPARC v9 core"
   :w 2 :io nil :ld 5 :mp 12 :l1d 32 :mul 12 :mul-r 1.0 :d32 27 :d64 35 :fp (11 11 24 37 26 39)
   :vis t :feat ("v9" "vis" "vis2" "vis3" "cbcond" "fmaf" "popc" "crypto" "niagara4"))
  (sparc-niagara7-gcc "niagara7" "v9" "SPARC M7/S7 (Niagara 7, S4) 4-wide OoO SPARC v9 core"
   :w 4 :io nil :ld 4 :mp 12 :l1d 32 :mul 6 :mul-r 1.0 :d32 22 :d64 30 :fp (8 8 20 32 22 34)
   :vis t :feat ("v9" "vis" "vis2" "vis3" "vis4" "cbcond" "fmaf" "popc" "crypto" "niagara7"))
  (sparc-m8-gcc "m8" "v9" "SPARC M8 (S5) 4-wide OoO SPARC v9 core"
   :w 4 :io nil :ld 4 :mp 12 :l1d 32 :mul 5 :mul-r 1.0 :d32 20 :d64 28 :fp (7 7 18 28 20 30)
   :vis t :feat ("v9" "vis" "vis2" "vis3" "vis4" "vis4b" "cbcond" "fmaf" "popc" "crypto" "m8")))

(def-isa-cost-accessors sparc :isas sparc :default-model sparc-ultrasparc-gcc)
