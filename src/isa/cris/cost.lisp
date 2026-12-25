;;;; cost.lisp - Axis CRIS GCC-derived CPU cost models and instruction pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; GCC -march/-mtune models for Axis CRIS (v0, v3, v8, v10, v32) derived from
;;;; GCC gcc/config/cris/cris.cc and cris.md [GCC16] *(unverified)*.

(in-package :isa.cris)

(defmacro define-cris-gcc-models (&body specs)
  `(progn
     ,@(loop for (name cpu arch doc . kw) in specs
             collect
             (destructuring-bind (&key (mul 1) (mulh 2) (bcnt 1) (ld 2) (mp 2)
                                       (sf '(28 32 60 110 64 120 22 12)) feat default)
                 kw
               `(defarchcost ,name :isa :cris :default ,default
                  :doc ,(format nil "~A derived from GCC gcc/config/cris/cris.cc [GCC16] *(unverified)*" doc)
                  :props (:source :gcc :priority :gcc :gcc-backend "cris"
                          :gcc-cpu ,cpu :gcc-tune ,cpu :arch ,arch
                          :issue-width 1 :dispatch 1 :in-order t :gpr-regs 16
                          :load-use-latency ,ld :mispredict ,mp :taken-branch-penalty 0
                          :ports ("ALU" "MEM" "MUL" "BR")
                          :cpu-features ,feat :features ,feat)
                  :soft-div (36 80)
                  :soft-float ,sf
                  :rows
                  (((:alu :shift :select :setcc :carry :bitmanip :mov-f2i :mov-i2f) 1 1 "ALU")
                   (:bitcnt ,bcnt ,bcnt "ALU")
                   (:mul ,mul ,mul "MUL") (:mulh ,mulh ,(max 1 (floor mulh 2)) 2 "MUL")
                   (:bitdeposit 3 3 3 "ALU") (:timestamp 4 4 "ALU") (:crc 10 10 8 "ALU" :gcc-soft)
                   (:branch 1 1 "BR") (:load ,ld 1 "MEM") (:store 1 1 "MEM")
                   (:atomic 8 8 4 "MEM" :gcc-soft) (:fence 4 4 "MEM") (:pause 4 4)))))))

(define-cris-gcc-models
  (crisv0-gcc "v0" "v0" "Axis CRIS v0 (ETRAX 1..3, mstep mul)"
   :mul 32 :mulh 40 :bcnt 12 :sf (36 60 80 144 88 156 26 14) :feat ("crisv0"))
  (crisv3-gcc "v3" "v3" "Axis CRIS v3 (ETRAX 4, +lz)"
   :mul 32 :mulh 40 :bcnt 1 :sf (34 56 76 138 84 150 24 14) :feat ("crisv3" "lz"))
  (crisv8-gcc "v8" "v8" "Axis CRIS v8 (ETRAX 100, +lz/swap/bound)"
   :mul 32 :mulh 40 :bcnt 1 :sf (32 52 72 130 80 142 24 13) :feat ("crisv8" "lz" "swap"))
  (crisv10-gcc "v10" "v10" "Axis CRIS v10 (ETRAX 100 LX, +hw mul)"
   :mul 1 :mulh 2 :bcnt 1 :sf (28 32 60 110 64 120 22 12) :feat ("crisv10" "lz" "swap" "mul"))
  (crisv32-gcc "v32" "v32" "Axis CRIS v32 (ETRAX FS, 5-stage + hw mul/addc)"
   :mul 1 :mulh 2 :bcnt 1 :sf (28 32 60 110 64 120 22 12) :feat ("crisv32" "lz" "swap" "mul" "addc"))
  (cris-gcc "v32" "v32" "Axis CRIS v32 default 32-bit RISC core"
   :mul 1 :mulh 2 :bcnt 1 :default t :feat ("crisv32" "lz" "swap" "mul" "addc")))

(def-isa-cost-accessors cris :isas cris :default-model cris-gcc)
