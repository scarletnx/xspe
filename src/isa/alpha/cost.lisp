;;;; cost.lisp - what each Alpha instruction costs on each model: the price the matcher sums, from the chips' latency tables.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Decision J (the maintainer chose it): the Alpha's own cost model, from
;;;; the 21064, 21164 and 21264 tables of lat.lisp [EV4HRM] [EV5HRM]
;;;; [EV6HRM] *(unverified)*, takes priority over GCC fallback models.
;;;;
;;;; The price is core's unit (COST-UNITS, src/core/cost.lisp): 1000 per
;;;; cycle of repeat rate, plus the latency as the tie-break. Gaps: the
;;;; issue rules (the 21164's four pipes, the 21264's clusters and the
;;;; cycle between them), the branch mispredict penalty, the 21064A's
;;;; faster divider.
;;;;
;;;; GCC -mcpu/-mtune fallback models (ev4..ev67) derived from GCC
;;;; gcc/config/alpha/alpha.cc, ev4.md, ev5.md and ev6.md [GCC16] *(unverified)*
;;;; are registered with :default nil and :priority :gcc so lat.lisp keeps priority.

(in-package :isa.alpha)

(defun alpha-insn-cost-units (m name)
  "the price of instruction NAME on model M (a keyword); nil when M has no NAME"
  (multiple-value-bind (lat rtp) (alpha-insn-timing m name)
    (and lat (+ (* 1000 rtp) lat))))

(defmacro define-alpha-gcc-models (&body specs)
  `(progn
     ,@(loop for (name cpu arch doc . kw) in specs
             collect
             (destructuring-bind (&key (w 4) (io t) (ld 2) (mp 5) (alu-r 0.5) (sh 1)
                                       (mul 12) (mul-r 8.0) (fp 4) (fd32 15) (fd64 22)
                                       fsq32 fsq64 (bcnt 8) (movf 6) mvi feat)
                 kw
               (let ((alu-p (cond ((<= alu-r 0.25) "E0 E1 E2 E3") ((<= alu-r 0.5) "E0 E1") (t "E0")))
                     (fp-p (if (>= w 4) "FA FM" "FPU")))
                 `(defarchcost ,name :isa :alpha :default nil :src :gcc-md
                    :doc ,(format nil "~A derived from GCC gcc/config/alpha/alpha.cc [GCC16] *(unverified)*" doc)
                    :props (:source :gcc :priority :gcc :gcc-backend "alpha"
                            :gcc-cpu ,cpu :gcc-tune ,cpu :arch ,arch
                            :issue-width ,w :in-order ,io :load-use-latency ,ld :mispredict ,mp
                            :l1i-line 64 :l1d-line 64 :gpr-regs 32 :vector-regs 32
                            :cpu-features ,feat :features ,feat)
                    :soft-div (50 100)
                    :rows
                    (((:alu :setcc :carry) 1 ,alu-r ,alu-p)
                     ((:shift :bitmanip) ,sh ,(if (> sh 1) 1.0 alu-r) ,alu-p)
                     (:select 2 1.0 ,alu-p) (:bitcnt ,bcnt 1.0 "E0") (:bitdeposit 2 1.0 "E0")
                     ((:mul :mulh) ,mul ,mul-r "IMUL")
                     (:branch 1 1.0 "BR") (:load ,ld 0.5 "LS0 LS1") (:store 1 0.5 "LS0 LS1")
                     (:atomic 16 12.0 2 "LS0") (:fence 8 8.0 "LS0")
                     (:pause 4 4.0 "SYS") (:timestamp 2 1.0 "SYS") (:crc 10 6.0 4 ,alu-p)
                     (:libm 24 18.0 16 ,fp-p)
                     ((:fadd :fmul :fround :fminmax :fcmp :fcvt :cvt-i2f :cvt-f2i) ,fp 1.0 ,fp-p)
                     (:fma ,(* 2 fp) 2.0 2 ,fp-p) (:frcp ,(+ fp 2) 2.0 ,fp-p)
                     (:fdiv32 ,fd32 ,(float fd32 1.0) "FDIV")
                     (:fdiv64 ,fd64 ,(float fd64 1.0) "FDIV")
                     (:fsqrt32 ,(or fsq32 (+ fd32 10)) ,(float (or fsq32 (+ fd32 10)) 1.0) "FDIV")
                     (:fsqrt64 ,(or fsq64 (+ fd64 18)) ,(float (or fsq64 (+ fd64 18)) 1.0) "FDIV")
                     ((:mov-f2i :mov-i2f) ,movf 1.0 "LS0")
                     ,@(when mvi
                         `(((:valu :vcmp :vshuf :vperm) ,mvi 1.0 "E0")
                           (:vload ,ld 0.5 "LS0 LS1") (:vstore 1 0.5 "LS0 LS1"))))))))))

(define-alpha-gcc-models
  (alpha-ev4-gcc "ev4" "ev4" "DEC Alpha 21064 (EV4, 2-wide in-order)"
   :w 2 :io t :ld 3 :mp 4 :alu-r 1.0 :sh 2 :mul 23 :mul-r 23.0 :fp 6 :fd32 34 :fd64 63 :feat ("ev4"))
  (alpha-ev5-gcc "ev5" "ev5" "DEC Alpha 21164 (EV5, 4-wide in-order)"
   :w 4 :io t :ld 2 :mp 5 :alu-r 0.5 :sh 1 :mul 12 :mul-r 8.0 :fp 4 :fd32 15 :fd64 22 :feat ("ev5"))
  (alpha-ev56-gcc "ev56" "ev56" "DEC Alpha 21164A (EV56, 4-wide in-order + BWX)"
   :w 4 :io t :ld 2 :mp 5 :alu-r 0.5 :sh 1 :mul 12 :mul-r 8.0 :fp 4 :fd32 15 :fd64 22 :feat ("ev5" "bwx"))
  (alpha-pca56-gcc "pca56" "pca56" "DEC Alpha 21164PC (PCA56, 4-wide in-order + BWX/MVI)"
   :w 4 :io t :ld 2 :mp 5 :alu-r 0.5 :sh 1 :mul 12 :mul-r 8.0 :fp 4 :fd32 15 :fd64 22 :mvi 2
   :feat ("ev5" "bwx" "mvi"))
  (alpha-ev6-gcc "ev6" "ev6" "DEC Alpha 21264 (EV6, 4-wide OoO + BWX/FIX/MVI)"
   :w 4 :io nil :ld 3 :mp 7 :alu-r 0.25 :sh 1 :mul 7 :mul-r 1.0 :fp 4 :fd32 12 :fd64 15
   :fsq32 18 :fsq64 33 :movf 3 :mvi 3 :feat ("ev6" "bwx" "fix" "mvi"))
  (alpha-ev67-gcc "ev67" "ev67" "DEC Alpha 21264A (EV67, 4-wide OoO + BWX/FIX/MVI/CIX)"
   :w 4 :io nil :ld 3 :mp 7 :alu-r 0.25 :sh 1 :mul 7 :mul-r 1.0 :fp 4 :fd32 12 :fd64 15
   :fsq32 18 :fsq64 33 :bcnt 3 :movf 3 :mvi 3 :feat ("ev6" "bwx" "fix" "mvi" "cix")))
