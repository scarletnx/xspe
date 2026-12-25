;;;; cost.lisp - RV64 instruction cost pricing and GCC-derived RISC-V CPU cost models.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Generic / SiFive 7-series dual-issue RISC-V core plus the full GCC RISC-V
;;;; -mtune/-mcpu catalog derived from GCC gcc/config/riscv/riscv-cores.def,
;;;; riscv.cc, generic.md, sifive-7.md, sifive-p400.md, sifive-p600.md,
;;;; thead.md, xiangshan.md, mips-p8700.md and tt-ascalon-d8.md [GCC16] *(unverified)*.
;;;; RV64-INSN-COST derives classes via DERIVE-INSN-COST and keeps GENERIC-CPU
;;;; default so tests/golden/rv64_cost.out stays stable; (ARCH-COST-MODEL :rv64) -> RV64-GCC.

(in-package :isa.rv64)

(defarchcost rv64-gcc :isa :rv64
  :doc "Generic / SiFive 7-series dual-issue RISC-V core derived from GCC gcc/config/riscv/riscv.cc, generic.md and sifive-7.md [GCC16] *(unverified)*"
  :props (:source :gcc :priority :gcc :gcc-fallback t
          :gcc-backend "riscv" :gcc-tune "generic/sifive-7-series"
          :issue-width 2 :in-order t :load-use-latency 3 :mispredict 6
          :l1i-line 64 :l1d-line 64 :gpr-regs 32 :vector-regs 32
          :features ("rv64g" "zba" "zbb" "rvv"))
  :rows
  (((:alu :shift :select :setcc :carry :bitcnt :bitmanip) 1 0.5 "ALU0 ALU1")
   (:bitdeposit 2 1.0 "ALU0") (:crc 3 1.0 "ALU0") ((:mul :mulh) 3 1.0 "MUL")
   (:div32 20 20.0 "DIV") (:div64 36 36.0 "DIV") (:branch 1 1.0 "BR")
   (:load 3 1.0 "LSU") (:store 1 1.0 "LSU") (:atomic 12 10.0 "LSU")
   (:fence 10 10.0 "SYS") (:pause 6 6.0 "SYS") (:timestamp 4 4.0 "SYS") (:libm 20 14.0 16 "FPU")
   ((:fadd :fmul :frcp :cvt-i2f :cvt-f2i) 5 1.0 "FPU") (:fma 7 1.0 "FPU")
   ((:fround :fcvt) 4 1.0 "FPU") ((:fminmax :fcmp :mov-f2i :mov-i2f) 2 1.0 "FPU")
   ((:fdiv32 :fsqrt32) 15 14.0 "FPDIV") ((:fdiv64 :fsqrt64) 28 27.0 "FPDIV")
   ;; RISC-V Vector extension (RVV, 128-bit baseline VLEN)
   ((:valu :vcmp :vshift :vblend :vselect) 2 1.0 "VPU")
   ((:vshuf :vextract :vinsert :vwiden :vbitcnt) 3 1.0 "VPU")
   ((:vmul :vmul32 :vperm :vcvt) 4 1.0 "VPU") (:vhadd 4 2.0 "VPU") (:vmul64 5 2.0 "VPU")
   (:vload 5 1.0 "VLSU") (:vstore 2 1.0 "VLSU") (:vmaskload 6 2.0 "VLSU") (:vmaskstore 3 2.0 "VLSU")))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun rv64-merge-props (base extra)
    (let ((out (copy-list base)))
      (loop for (k v) on extra by #'cddr do (setf (getf out k) v))
      out))

  (defun rv64-expand-rows (rows)
    (loop for r in rows
          append (if (consp (car r))
                     (mapcar (lambda (k) (cons k (cdr r))) (car r))
                     (list r))))

  (defun rv64-merge-rows (base extra)
    (let* ((eb (rv64-expand-rows base))
           (ee (rv64-expand-rows extra))
           (ov (mapcar #'car ee)))
      (append (remove-if (lambda (r) (member (car r) ov :test #'eq)) eb) ee)))

  (defparameter *rv64-gcc-bases*
    '(;; Single-issue in-order (Rocket / SiFive 3 & 5 / T-Head C906 / Andes 25)
      (rv-ino1
       (:issue-width 1 :in-order t :load-use-latency 3 :mispredict 4
        :l1i-line 64 :l1d-line 64 :gpr-regs 32 :vector-regs 0)
       (((:alu :shift :select :setcc :carry :bitcnt :bitmanip) 1 1.0 "ALU")
        (:bitdeposit 2 1.0 "ALU") (:crc 4 2.0 "ALU") ((:mul :mulh) 4 1.0 "MUL")
        (:div32 24 24.0 "DIV") (:div64 40 40.0 "DIV") (:branch 1 1.0 "BR")
        (:load 3 1.0 "LSU") (:store 1 1.0 "LSU") (:atomic 14 14.0 "LSU")
        (:fence 10 10.0 "SYS") (:pause 6 6.0 "SYS") (:timestamp 4 4.0 "SYS") (:libm 24 18.0 16 "FPU")
        ((:fadd :fmul :frcp :cvt-i2f :cvt-f2i) 5 1.0 "FPU") (:fma 7 1.0 "FPU")
        ((:fround :fcvt) 4 1.0 "FPU") ((:fminmax :fcmp :mov-f2i :mov-i2f) 2 1.0 "FPU")
        ((:fdiv32 :fsqrt32) 18 17.0 "FPDIV") ((:fdiv64 :fsqrt64) 32 31.0 "FPDIV")))
      ;; Dual-issue in-order (SiFive 7 / X280 / T-Head C908 / Andes 45 / SpacemiT X60)
      (rv-ino2
       (:issue-width 2 :in-order t :load-use-latency 3 :mispredict 6
        :l1i-line 64 :l1d-line 64 :gpr-regs 32 :vector-regs 32)
       (((:alu :shift :select :setcc :carry :bitcnt :bitmanip) 1 0.5 "ALU0 ALU1")
        (:bitdeposit 2 1.0 "ALU0") (:crc 3 1.0 "ALU0") ((:mul :mulh) 3 1.0 "MUL")
        (:div32 20 20.0 "DIV") (:div64 36 36.0 "DIV") (:branch 1 1.0 "BR")
        (:load 3 1.0 "LSU") (:store 1 1.0 "LSU") (:atomic 12 10.0 "LSU")
        (:fence 10 10.0 "SYS") (:pause 6 6.0 "SYS") (:timestamp 4 4.0 "SYS") (:libm 20 14.0 16 "FPU")
        ((:fadd :fmul :frcp :cvt-i2f :cvt-f2i) 5 1.0 "FPU") (:fma 7 1.0 "FPU")
        ((:fround :fcvt) 4 1.0 "FPU") ((:fminmax :fcmp :mov-f2i :mov-i2f) 2 1.0 "FPU")
        ((:fdiv32 :fsqrt32) 15 14.0 "FPDIV") ((:fdiv64 :fsqrt64) 28 27.0 "FPDIV")
        ((:valu :vcmp :vshift :vblend :vselect) 2 1.0 "VPU")
        ((:vshuf :vextract :vinsert :vwiden :vbitcnt) 3 1.0 "VPU")
        ((:vmul :vmul32 :vperm :vcvt) 4 1.0 "VPU") (:vhadd 4 2.0 "VPU") (:vmul64 5 2.0 "VPU")
        (:vload 5 1.0 "VLSU") (:vstore 2 1.0 "VLSU") (:vmaskload 6 2.0 "VLSU") (:vmaskstore 3 2.0 "VLSU")))
      ;; 3-4 wide out-of-order (SiFive P400/P600, T-Head C910/C920, MIPS P8700, Syntacore SCR7)
      (rv-ooo3
       (:issue-width 3 :in-order nil :load-use-latency 4 :mispredict 12
        :l1i-line 64 :l1d-line 64 :gpr-regs 32 :vector-regs 32)
       (((:alu :shift :select :setcc :carry :bitcnt :bitmanip) 1 0.33 "ALU0 ALU1 ALU2")
        (:bitdeposit 2 0.5 "ALU0 ALU1") (:crc 3 1.0 "ALU0") ((:mul :mulh) 3 1.0 "MUL")
        (:div32 14 10.0 "DIV") (:div64 22 18.0 "DIV") (:branch 1 0.5 "BR0 BR1")
        (:load 4 0.5 "LSU0 LSU1") (:store 1 0.5 "LSU0 LSU1") (:atomic 16 12.0 "LSU0")
        (:fence 10 10.0 "SYS") (:pause 8 8.0 "SYS") (:timestamp 4 2.0 "SYS") (:libm 18 12.0 16 "FPU0")
        ((:fadd :fmul :frcp :fround :fcvt :cvt-i2f :cvt-f2i) 4 0.5 "FPU0 FPU1")
        (:fma 5 0.5 "FPU0 FPU1") ((:fminmax :fcmp :mov-f2i :mov-i2f) 2 0.5 "FPU0 FPU1")
        ((:fdiv32 :fsqrt32) 12 8.0 "FPDIV") ((:fdiv64 :fsqrt64) 20 14.0 "FPDIV")
        ((:valu :vcmp :vshift :vblend :vselect) 2 0.5 "VPU0 VPU1")
        ((:vshuf :vextract :vinsert :vwiden :vbitcnt) 3 0.5 "VPU0 VPU1")
        ((:vmul :vmul32 :vperm :vcvt) 4 0.5 "VPU0 VPU1") (:vhadd 4 1.0 "VPU0 VPU1") (:vmul64 5 1.0 "VPU0 VPU1")
        (:vload 5 0.5 "LSU0 LSU1") (:vstore 1 0.5 "LSU0 LSU1")
        (:vmaskload 6 1.0 "LSU0 LSU1") (:vmaskstore 2 1.0 "LSU0 LSU1")))
      ;; 6-8 wide out-of-order server/high-perf (XiangShan Nanhu/Kunminghu, Veyron V1, TT Ascalon D8)
      (rv-ooo6
       (:issue-width 6 :in-order nil :load-use-latency 4 :mispredict 14
        :l1i-line 64 :l1d-line 64 :gpr-regs 32 :vector-regs 32)
       (((:alu :shift :select :setcc :carry :bitcnt :bitmanip) 1 0.25 "ALU0 ALU1 ALU2 ALU3")
        (:bitdeposit 1 0.5 "ALU0 ALU1") (:crc 2 0.5 "ALU0 ALU1") ((:mul :mulh) 3 0.5 "MUL0 MUL1")
        (:div32 10 6.0 "DIV") (:div64 16 10.0 "DIV") (:branch 1 0.5 "BR0 BR1")
        (:load 4 0.33 "LD0 LD1 LD2") (:store 1 0.5 "ST0 ST1") (:atomic 16 10.0 "LD0")
        (:fence 10 10.0 "SYS") (:pause 8 8.0 "SYS") (:timestamp 4 2.0 "SYS") (:libm 16 10.0 16 "FPU0")
        ((:fadd :frcp :fround :fcvt :cvt-i2f :cvt-f2i) 3 0.5 "FPU0 FPU1")
        ((:fmul :fma) 4 0.5 "FPU0 FPU1") ((:fminmax :fcmp :mov-f2i :mov-i2f) 2 0.5 "FPU0 FPU1")
        ((:fdiv32 :fsqrt32) 10 5.0 "FPDIV") ((:fdiv64 :fsqrt64) 16 9.0 "FPDIV")
        ((:valu :vcmp :vshift :vblend :vselect) 1 0.5 "VPU0 VPU1")
        ((:vshuf :vextract :vinsert :vwiden :vbitcnt) 2 0.5 "VPU0 VPU1")
        ((:vmul :vmul32 :vperm :vcvt) 3 0.5 "VPU0 VPU1") (:vhadd 3 1.0 "VPU0 VPU1") (:vmul64 4 1.0 "VPU0 VPU1")
        (:vload 5 0.5 "LD0 LD1") (:vstore 1 0.5 "ST0 ST1")
        (:vmaskload 6 1.0 "LD0 LD1") (:vmaskstore 2 1.0 "ST0 ST1"))))))

(defmacro def-rv64-gcc-models (&body specs)
  "Register RISC-V GCC -mtune/-mcpu fallback cost models from family baselines with delta overrides."
  `(progn
     ,@(loop for (name base tune doc extra-props extra-rows) in specs
             for b = (or (assoc base *rv64-gcc-bases*)
                         (error "unknown RV64 GCC baseline ~S for ~S" base name))
             for props = (rv64-merge-props
                          (second b)
                          (list* :source :gcc :priority :gcc :gcc-fallback t
                                 :gcc-backend "riscv" :gcc-tune tune extra-props))
             for rows = (rv64-merge-rows (third b) extra-rows)
             collect `(defarchcost ,name :isa :rv64 :default nil
                        :doc ,doc :props ,props :rows ,rows))))

(def-rv64-gcc-models
  ;; Rocket & SiFive 3/5/7/P400/P600/X-series
  (rv64-rocket-gcc rv-ino1 "rocket"
   "UC Berkeley Rocket single-issue in-order RV64GC core (GCC -mtune=rocket) [GCC16] *(unverified)*"
   (:gcc-arch "rv64gc" :features ("rv64g"))
   nil)
  (rv64-sifive-3-series-gcc rv-ino1 "sifive-3-series"
   "SiFive 3-series (E31/E34/S21) single-issue embedded RISC-V core (GCC -mtune=sifive-3-series) [GCC16] *(unverified)*"
   (:gcc-arch "rv32imafc" :features ("rv32i" "m" "a" "f" "c"))
   ((:load 2 1.0 "LSU") (:mul 3 1.0 "MUL") (:div32 18 18.0 "DIV")))
  (rv64-sifive-5-series-gcc rv-ino1 "sifive-5-series"
   "SiFive 5-series (S51/S54/U54) single-issue RV64GC core (GCC -mtune=sifive-5-series) [GCC16] *(unverified)*"
   (:gcc-arch "rv64gc" :features ("rv64g"))
   ((:load 2 1.0 "LSU") (:mul 3 1.0 "MUL") (:div64 34 34.0 "DIV")))
  (rv64-sifive-7-series-gcc rv-ino2 "sifive-7-series"
   "SiFive 7-series (E76/S76/U74) dual-issue in-order RV64GC core (GCC -mtune=sifive-7-series) [GCC16] *(unverified)*"
   (:gcc-arch "rv64gc" :vector-regs 0 :features ("rv64g"))
   nil)
  (rv64-sifive-p400-series-gcc rv-ooo3 "sifive-p400-series"
   "SiFive Performance P400-series (P450/P470) 3-wide OoO RV64GCB+V core (GCC -mtune=sifive-p400-series) [GCC16] *(unverified)*"
   (:gcc-arch "rv64gcbv" :issue-width 3 :features ("rv64g" "zba" "zbb" "zbs" "rvv" "zfh"))
   nil)
  (rv64-sifive-p600-series-gcc rv-ooo3 "sifive-p600-series"
   "SiFive Performance P600-series (P650/P670) 4-wide OoO RV64GCB+V core (GCC -mtune=sifive-p600-series) [GCC16] *(unverified)*"
   (:gcc-arch "rv64gcbv" :issue-width 4 :mispredict 13 :features ("rv64g" "zba" "zbb" "zbs" "rvv" "zfh" "zvk"))
   (((:alu :shift :select :setcc :carry :bitcnt :bitmanip) 1 0.25 "ALU0 ALU1 ALU2 ALU3")
    (:div32 12 8.0 "DIV") (:div64 19 14.0 "DIV")))
  (rv64-sifive-x280-gcc rv-ino2 "sifive-x280"
   "SiFive Intelligence X280 dual-issue RV64GCV (512-bit VLEN) core (GCC -mcpu=sifive-x280) [GCC16] *(unverified)*"
   (:gcc-arch "rv64gcv" :vlen 512 :features ("rv64g" "zba" "zbb" "rvv" "zfh" "zvfh"))
   (((:valu :vcmp :vshift :vblend :vselect) 2 0.5 "VPU0 VPU1")
    ((:vmul :vmul32 :vperm :vcvt) 4 0.5 "VPU0 VPU1") (:vload 4 0.5 "VLSU")))
  (rv64-sifive-x390-gcc rv-ino2 "sifive-x390"
   "SiFive Intelligence X390 dual-issue RV64GCV (1024-bit VLEN) core (GCC -mcpu=sifive-x390) [GCC16] *(unverified)*"
   (:gcc-arch "rv64gcv" :vlen 1024 :features ("rv64g" "zba" "zbb" "zbs" "rvv" "zfh" "zvfh"))
   (((:valu :vcmp :vshift :vblend :vselect) 2 0.25 "VPU")
    ((:vmul :vmul32 :vperm :vcvt) 4 0.5 "VPU") (:vload 4 0.5 "VLSU")))
  ;; T-Head XuanTie family
  (rv64-thead-c906-gcc rv-ino1 "thead-c906"
   "T-Head XuanTie C906 single-issue in-order RV64GC+XThead core (GCC -mtune=thead-c906) [GCC16] *(unverified)*"
   (:gcc-arch "rv64gc_xtheadba_xtheadbb_xtheadbs_xtheadcondmov_xtheadmemidx" :mispredict 5
    :features ("rv64g" "xthead" "rvv071"))
   ((:load 3 1.0 "LSU") (:mul 3 1.0 "MUL") (:div32 16 16.0 "DIV") (:div64 30 30.0 "DIV")))
  (rv64-thead-c908-gcc rv-ino2 "thead-c908"
   "T-Head XuanTie C908 dual-issue in-order RV64GCV core (GCC -mtune=thead-c908) [GCC16] *(unverified)*"
   (:gcc-arch "rv64gcv" :vlen 128 :features ("rv64g" "zba" "zbb" "zbs" "rvv" "xthead"))
   ((:div32 16 14.0 "DIV") (:div64 28 24.0 "DIV")))
  (rv64-thead-c910-gcc rv-ooo3 "thead-c910"
   "T-Head XuanTie C910 3-wide OoO RV64GC+XThead core (GCC -mtune=thead-c910) [GCC16] *(unverified)*"
   (:gcc-arch "rv64gc_xtheadba_xtheadbb_xtheadbs_xtheadcondmov_xtheadmemidx_xtheadmempair" :issue-width 3
    :features ("rv64g" "xthead"))
   ((:load 3 0.5 "LSU0 LSU1") (:mul 3 1.0 "MUL") (:div32 12 10.0 "DIV") (:div64 20 18.0 "DIV")))
  (rv64-thead-c920-gcc rv-ooo3 "thead-c920"
   "T-Head XuanTie C920 3-wide OoO RV64GC+RVV0.7.1 core (GCC -mtune=thead-c920) [GCC16] *(unverified)*"
   (:gcc-arch "rv64gc_xthead" :issue-width 3 :vlen 128 :features ("rv64g" "xthead" "rvv071"))
   ((:load 3 0.5 "LSU0 LSU1") (:div32 12 10.0 "DIV") (:div64 20 18.0 "DIV")))
  ;; XiangShan open-source high-performance cores
  (rv64-xiangshan-nanhu-gcc rv-ooo6 "xiangshan-nanhu"
   "CAS XiangShan Nanhu 6-wide OoO RV64GCB core (GCC -mtune=xiangshan-nanhu) [GCC16] *(unverified)*"
   (:gcc-arch "rv64gcb" :issue-width 6 :mispredict 14
    :features ("rv64g" "zba" "zbb" "zbc" "zbs" "zbkc"))
   ((:load 4 0.5 "LD0 LD1") (:div32 12 8.0 "DIV") (:div64 18 12.0 "DIV")))
  (rv64-xiangshan-kunminghu-gcc rv-ooo6 "xiangshan-kunminghu"
   "CAS XiangShan Kunminghu 8-wide OoO RV64GCBV+RVA23 core (GCC -mtune=xiangshan-kunminghu) [GCC16] *(unverified)*"
   (:gcc-arch "rv64gcbv" :issue-width 8 :vlen 128 :mispredict 15
    :features ("rv64g" "zba" "zbb" "zbc" "zbs" "rvv" "zfh" "zicond" "zcb"))
   (((:alu :shift :select :setcc :carry :bitcnt :bitmanip) 1 0.17 "ALU0 ALU1 ALU2 ALU3 ALU4 ALU5")
    (:load 4 0.33 "LD0 LD1 LD2")))
  ;; Ventana, MIPS, Tenstorrent, SpacemiT, Andes, Syntacore, Generic-OOO, Size
  (rv64-veyron-v1-gcc rv-ooo6 "veyron-v1"
   "Ventana Veyron V1 8-wide OoO datacentre RV64GCB core (GCC -mcpu=veyron-v1) [GCC16] *(unverified)*"
   (:gcc-arch "rv64gcb_zicbom_zicbop_zicboz_zihintpause_zba_zbb_zbc_zbs_xventanacondops"
    :issue-width 8 :mispredict 15 :features ("rv64g" "zba" "zbb" "zbc" "zbs" "xventanacondops"))
   (((:alu :shift :select :setcc :carry :bitcnt :bitmanip) 1 0.25 "ALU0 ALU1 ALU2 ALU3")
    (:mul 3 0.5 "MUL0 MUL1") (:div32 9 5.0 "DIV") (:div64 14 8.0 "DIV")))
  (rv64-mips-p8700-gcc rv-ooo3 "mips-p8700"
   "MIPS eVocore P8700 4-wide OoO RV64GCB core (GCC -mcpu=mips-p8700) [GCC16] *(unverified)*"
   (:gcc-arch "rv64gc_zba_zbb_xmipscmov_xmipslsp" :issue-width 4 :mispredict 13
    :features ("rv64g" "zba" "zbb" "xmipscmov"))
   (((:alu :shift :select :setcc :carry :bitcnt :bitmanip) 1 0.25 "ALU0 ALU1 ALU2 ALU3")))
  (rv64-tt-ascalon-d8-gcc rv-ooo6 "tt-ascalon-d8"
   "Tenstorrent Ascalon D8 8-wide OoO RV64GCV (256-bit VLEN, RVA23) core (GCC -mcpu=tt-ascalon-d8) [GCC16] *(unverified)*"
   (:gcc-arch "rv64gcbv" :issue-width 8 :vlen 256 :mispredict 15
    :features ("rv64g" "zba" "zbb" "zbc" "zbs" "rvv" "zfh" "zvfh" "zicond" "zvk"))
   (((:alu :shift :select :setcc :carry :bitcnt :bitmanip) 1 0.17 "ALU0 ALU1 ALU2 ALU3 ALU4 ALU5")
    ((:valu :vcmp :vshift :vblend :vselect) 1 0.25 "VPU0 VPU1 VPU2 VPU3")
    ((:vmul :vmul32 :vperm :vcvt) 3 0.33 "VPU0 VPU1 VPU2") (:vload 4 0.33 "LD0 LD1 LD2")))
  (rv64-spacemit-x60-gcc rv-ino2 "spacemit-x60"
   "SpacemiT X60 dual-issue in-order RV64GCV (256-bit VLEN, RVA22) core (GCC -mcpu=spacemit-x60) [GCC16] *(unverified)*"
   (:gcc-arch "rv64gcbv" :vlen 256 :features ("rv64g" "zba" "zbb" "zbc" "zbs" "rvv" "zfh" "zicond"))
   (((:valu :vcmp :vshift :vblend :vselect) 2 0.5 "VPU0 VPU1")
    (:div32 16 15.0 "DIV") (:div64 30 28.0 "DIV")))
  (rv64-andes-25-series-gcc rv-ino1 "andes-25-series"
   "Andes 25-series (A25/AX25/N25) 5-stage single-issue in-order core (GCC -mtune=andes-25-series) [GCC16] *(unverified)*"
   (:gcc-arch "rv64gc" :load-use-latency 2 :features ("rv64g"))
   ((:load 2 1.0 "LSU") (:mul 3 1.0 "MUL")))
  (rv64-andes-45-series-gcc rv-ino2 "andes-45-series"
   "Andes 45-series (A45/AX45/NX45V) 8-stage dual-issue in-order core (GCC -mtune=andes-45-series) [GCC16] *(unverified)*"
   (:gcc-arch "rv64gcv" :features ("rv64g" "zba" "zbb" "rvv"))
   ((:load 3 1.0 "LSU") (:mul 3 1.0 "MUL")))
  (rv64-syntacore-scr7-gcc rv-ooo3 "syntacore-scr7"
   "Syntacore SCR7 3-wide OoO RV64GCB core (GCC -mtune=syntacore-scr7) [GCC16] *(unverified)*"
   (:gcc-arch "rv64gcb" :issue-width 3 :features ("rv64g" "zba" "zbb" "zbs"))
   nil)
  (rv64-generic-ooo-gcc rv-ooo3 "generic-ooo"
   "GCC generic out-of-order RISC-V scheduling model (GCC -mtune=generic-ooo) [GCC16] *(unverified)*"
   (:gcc-arch "rv64gcbv" :issue-width 4 :features ("rv64g" "zba" "zbb" "zbs" "rvv"))
   nil)
  (rv64-size-gcc rv-ino1 "size"
   "GCC RISC-V code-size tuning model (GCC -mtune=size) [GCC16] *(unverified)*"
   (:gcc-arch "rv64gc" :optimize-size t :features ("rv64g"))
   nil))

(defun rv64-insn-cost (insn &optional (model 'generic-cpu))
  "-> the cost-entry of RV64 instruction INSN (an insn-info or its name) under
   MODEL, a model of kinds, and the kind it is priced as; nil when INSN has no
   semantics"
  (derive-insn-cost insn model :isa 'rv64 :syscall-exc-keys '(:ecall)))

(defun rv64-insn-cost-units (insn &optional (model 'generic-cpu))
  "INSN's price as the matcher sums it (COST-UNITS); nil without semantics"
  (derive-insn-cost-units insn model :isa 'rv64 :syscall-exc-keys '(:ecall)))
