;;;; cost.lisp - declarative Cell Broadband Engine PPU (PPE) cost model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Models the Cell PPE (64-bit PowerISA 2.02 + VMX at 3.2 GHz, dual-issue in-order,
;;;; two SMT threads, 32 KiB L1I + 32 KiB L1D + 512 KiB L2 + 256 MiB XDR main RAM).
;;;; Pipeline latencies and issue ports follow [CBEPH] (Cell Broadband Engine Programming
;;;; Handbook, PPE Execution Pipeline); interconnect latencies, streaming bandwidths, and
;;;; in-order effective IPC are calibrated against real 2006 Cell BE hardware measurements
;;;; captured via the 79.8 MHz PowerPC timebase (mftb).
;;;;
;;;; Instruction cost classes are derived automatically from DEFINSN metadata and
;;;; semantics via DERIVE-INSN-COST-CLASS (src/core/cost/derive.lisp), keeping only
;;;; genuine Cell PPE microarchitectural pipeline exceptions in *PPC-COST-EXCEPTIONS*.
;;;; Registering CELL-PPU preserves the build's *COST-CPU* and records the Cell PPU
;;;; model in *PPC-COST*.

(in-package :isa.ppc)

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defvar *ppc-cost* nil "the Cell PPU cost model symbol (CELL-PPU)")

  (defun ppc-merge-props (base extra)
    (let ((out (copy-list base)))
      (loop for (k v) on extra by #'cddr do (setf (getf out k) v))
      out))

  (defun ppc-expand-rows (rows)
    (loop for r in rows
          append (if (consp (car r))
                     (mapcar (lambda (k) (cons k (cdr r))) (car r))
                     (list r))))

  (defun ppc-merge-rows (base extra)
    (let* ((eb (ppc-expand-rows base))
           (ee (ppc-expand-rows extra))
           (ov (mapcar #'car ee)))
      (append (remove-if (lambda (r) (member (car r) ov :test #'eq)) eb) ee)))

  ;; GCC PowerPC -mcpu= fallback baselines from gcc/config/rs6000/rs6000-cpus.def,
  ;; rs6000.cc, 601.md, 603.md, 604.md, 7xx.md, 7450.md, cell.md, e300c2c3.md,
  ;; e500mc.md, e5500.md, e6500.md, power4.md..power10.md [GCC16] *(unverified)*.
  ;; Registered BEFORE hardware-calibrated CELL-PPU with :default nil so CELL-PPU
  ;; always stays at the head of *COST-MODELS* and retains priority.
  (defparameter *ppc-gcc-bases*
    '(;; Classic 32-bit PowerPC (601, 603/603e, 604/604e)
      (ppc-classic32
       (:issue-width 2 :in-order nil :load-use-latency 2 :mispredict 5
        :l1i-line 32 :l1d-line 32 :gpr-regs 32 :vector-regs 0 :xlen 32)
       (((:alu :setcc :shift :bitcnt :select :carry :bitmanip) 1 0.5 "FXU0 FXU1")
        (:mul 5 2.0 "FXU0") (:mulh 5 2.0 "FXU0")
        (:div32 36 36.0 "FXU0") (:div64 72 72.0 2 "FXU0")
        (:branch 1 1.0 "BRU") (:syscall 800 800.0 "BRU")
        (:load 2 1.0 "LSU") (:store 1 1.0 "LSU") (:atomic 20 18.0 "LSU")
        (:fence 10 10.0 "LSU") (:pause 4 4.0 "SYS") (:timestamp 4 4.0 "SYS")
        ((:fadd :fmul :fma :fcmp :fcvt :cvt-f2i :cvt-i2f :fminmax :fround :mov-f2i :mov-i2f) 3 1.0 "FPU")
        ((:fdiv32 :fsqrt32) 18 18.0 "FPU") ((:fdiv64 :fsqrt64) 33 33.0 "FPU")
        (:libm 36 28.0 16 "FPU")))
      ;; G3 / G4 (750, 7400, 7450) with optional 128-bit AltiVec/VMX
      (ppc-g3g4
       (:issue-width 3 :in-order nil :load-use-latency 2 :mispredict 7
        :l1i-line 32 :l1d-line 32 :gpr-regs 32 :vector-regs 32 :xlen 32)
       (((:alu :setcc :shift :bitcnt :select :carry :bitmanip) 1 0.5 "FXU0 FXU1")
        (:mul 4 1.0 "FXU0") (:mulh 5 2.0 "FXU0")
        (:div32 19 19.0 "FXU0") (:div64 38 38.0 2 "FXU0")
        (:branch 1 1.0 "BRU") (:syscall 800 800.0 "BRU")
        (:load 2 1.0 "LSU") (:store 1 1.0 "LSU") (:atomic 20 18.0 "LSU")
        (:fence 10 10.0 "LSU") (:pause 4 4.0 "SYS") (:timestamp 4 4.0 "SYS")
        ((:fadd :fmul :fma :fcmp :fcvt :cvt-f2i :cvt-i2f :fminmax :fround :mov-f2i :mov-i2f) 3 1.0 "FPU")
        ((:fdiv32 :fsqrt32) 17 17.0 "FPU") ((:fdiv64 :fsqrt64) 31 31.0 "FPU")
        (:libm 32 24.0 16 "FPU")
        (:valu 1 1.0 "VIU1") (:vcomplex 4 1.0 "VIU2") (:vperm 2 1.0 "VPU")
        ((:vfadd :vfmul :vfma) 4 1.0 "VFPU") (:vload 3 1.0 "LSU") (:vstore 1 1.0 "LSU")))
      ;; Embedded BookE / 4xx / Freescale e300..e6500 / A2 / Titan
      (ppc-embedded
       (:issue-width 2 :in-order t :load-use-latency 3 :mispredict 8
        :l1i-line 64 :l1d-line 64 :gpr-regs 32 :vector-regs 32)
       (((:alu :setcc :shift :bitcnt :select :carry :bitmanip) 1 0.5 "SFX0 SFX1")
        (:mul 4 1.0 "CFX") (:mulh 4 1.0 "CFX")
        (:div32 16 14.0 "CFX") (:div64 26 24.0 "CFX")
        (:branch 1 1.0 "BRU") (:syscall 800 800.0 "BRU")
        (:load 3 1.0 "LSU") (:store 1 1.0 "LSU") (:atomic 22 18.0 "LSU")
        (:fence 10 10.0 "LSU") (:pause 6 6.0 "SYS") (:timestamp 4 4.0 "SYS")
        ((:fadd :fmul :fma :fcmp :fcvt :cvt-f2i :cvt-i2f :fminmax :fround :mov-f2i :mov-i2f) 6 1.0 "FPU")
        ((:fdiv32 :fsqrt32) 22 20.0 "FPU") ((:fdiv64 :fsqrt64) 36 34.0 "FPU")
        (:libm 36 28.0 16 "FPU")
        (:valu 1 1.0 "VSU") (:vcomplex 4 1.0 "VSU") (:vperm 2 1.0 "VPU")
        ((:vfadd :vfmul :vfma) 6 1.0 "VFPU") (:vload 3 1.0 "LSU") (:vstore 1 1.0 "LSU")))
      ;; 64-bit POWER4..POWER7 & PPC 970 (G5)
      (ppc-power-mid
       (:issue-width 4 :in-order nil :load-use-latency 3 :mispredict 14
        :l1i-line 128 :l1d-line 128 :gpr-regs 32 :vector-regs 32 :xlen 64)
       (((:alu :setcc :shift :bitcnt :select :carry :bitmanip) 2 0.5 "FXU0 FXU1")
        (:mul 5 1.0 "FXU0 FXU1") (:mulh 7 2.0 "FXU0 FXU1")
        (:div32 36 35.0 "FXU0") (:div64 68 67.0 "FXU0")
        (:branch 1 1.0 "BRU") (:syscall 1200 1200.0 "BRU")
        (:load 3 0.5 "LSU0 LSU1") (:store 1 0.5 "LSU0 LSU1") (:atomic 24 20.0 "LSU0")
        (:fence 12 12.0 "LSU0") (:pause 8 8.0 "SYS") (:timestamp 6 4.0 "SYS")
        ((:fadd :fmul :fma :fcmp :fcvt :cvt-f2i :cvt-i2f :fminmax :fround :mov-f2i :mov-i2f) 6 0.5 "FPU0 FPU1")
        ((:fdiv32 :fsqrt32) 33 32.0 "FPU0") ((:fdiv64 :fsqrt64) 36 35.0 "FPU0")
        (:libm 28 20.0 16 "FPU0")
        (:valu 2 1.0 "VSFX") (:vcomplex 5 1.0 "VCFX") (:vperm 2 1.0 "VPERM")
        ((:vfadd :vfmul :vfma) 6 1.0 "VFP") (:vload 4 0.5 "LSU0 LSU1") (:vstore 1 0.5 "LSU0 LSU1")))
      ;; Modern 64-bit POWER8..POWER11 (wide superscalar OoO, VSX/VMX, MMA)
      (ppc-power-mod
       (:issue-width 8 :in-order nil :load-use-latency 4 :mispredict 16
        :l1i-line 128 :l1d-line 128 :gpr-regs 32 :vector-regs 64 :xlen 64)
       (((:alu :setcc :shift :bitcnt :select :carry :bitmanip) 2 0.25 "FXU0 FXU1 FXU2 FXU3")
        ((:mul :mulh) 4 0.5 "FXU0 FXU1")
        (:div32 18 12.0 "FXU0") (:div64 24 16.0 "FXU0")
        (:branch 1 0.5 "BRU") (:syscall 1000 1000.0 "BRU")
        (:load 4 0.25 "LSU0 LSU1 LSU2 LSU3") (:store 1 0.5 "LSU0 LSU1")
        (:atomic 20 14.0 "LSU0") (:fence 10 10.0 "LSU0")
        (:pause 8 8.0 "SYS") (:timestamp 4 2.0 "SYS")
        ((:fadd :fmul :fma :fcmp :fcvt :cvt-f2i :cvt-i2f :fminmax :fround) 6 0.25 "VSU0 VSU1 VSU2 VSU3")
        ((:mov-f2i :mov-i2f) 4 0.5 "VSU0 VSU1")
        ((:fdiv32 :fsqrt32) 22 10.0 "VSU0 VSU1") ((:fdiv64 :fsqrt64) 28 14.0 "VSU0 VSU1")
        (:libm 20 12.0 16 "VSU0")
        (:valu 2 0.25 "VSU0 VSU1 VSU2 VSU3") (:vcomplex 6 0.5 "VSU0 VSU1")
        (:vperm 3 0.5 "VSU0 VSU1") ((:vfadd :vfmul :vfma) 6 0.25 "VSU0 VSU1 VSU2 VSU3")
        (:vload 5 0.25 "LSU0 LSU1 LSU2 LSU3") (:vstore 1 0.5 "LSU0 LSU1")))))

  (defun register-ppc-cost (name unit doc props base-rows &optional extra-aliases)
    "Register a PPC cost model in core. Select it as *COST-CPU* when the build's
     CPU host is :PPC (or *COST-CPU* is already a :PPC model) and no non-generic
     foreign-host model is active; otherwise preserve *COST-CPU*."
    (let* ((cpu *cost-cpu*)
           (cur (and cpu (find-cost-model cpu nil)))
           (host (getf (find-model 'build nil) :rec-host))
           (select (and (or (eq host :ppc)
                            (and cur (eq (costm-isa cur) :ppc)))
                        (or (null cur)
                            (eq (costm-isa cur) :generic)
                            (eq (costm-isa cur) :ppc))))
           (rows (derive-cpu-cost-rows base-rows :extra-aliases extra-aliases :derived-src nil)))
      (core::register-cost-model name :ppc :cpu unit doc props rows)
      (unless select
        (setq *cost-cpu* cpu))
      (setq *ppc-cost* name)
      name)))

(defmacro def-ppc-gcc-models (&body specs)
  "Register PowerPC GCC -mcpu= fallback cost models from family baselines with delta overrides."
  `(progn
     ,@(loop for (name base tune doc extra-props extra-rows) in specs
             for b = (or (assoc base *ppc-gcc-bases*)
                         (error "unknown PPC GCC baseline ~S for ~S" base name))
             for props = (ppc-merge-props
                          (second b)
                          (list* :source :gcc :priority :gcc :gcc-fallback t
                                 :gcc-backend "rs6000" :gcc-tune tune extra-props))
             for rows = (ppc-merge-rows (third b) extra-rows)
             collect `(defarchcost ,name :isa :ppc :default nil
                        :doc ,doc :props ,props :rows ,rows))))

(def-ppc-gcc-models
  ;; Classic 32-bit PowerPC (601, 603, 604) & G3/G4 (750, 7400, 7450)
  (ppc-601-gcc ppc-classic32 "601"
   "PowerPC 601 (MPC601) 3-issue transitional Power/PPC core (GCC -mcpu=601) [GCC16] *(unverified)*"
   (:gcc-arch "601" :features ("ppc32"))
   ((:alu 1 1.0 "FXU") (:mul 5 5.0 "FXU") (:fadd 4 1.0 "FPU") (:fmul 5 2.0 "FPU")))
  (ppc-603-gcc ppc-classic32 "603"
   "PowerPC 603 low-power 32-bit core (GCC -mcpu=603) [GCC16] *(unverified)*"
   (:gcc-arch "603" :features ("ppc32"))
   ((:alu 1 1.0 "FXU") (:mul 5 5.0 "FXU") (:div32 37 37.0 "FXU")))
  (ppc-603e-gcc ppc-classic32 "603e"
   "PowerPC 603e enhanced low-power 32-bit core (GCC -mcpu=603e) [GCC16] *(unverified)*"
   (:gcc-arch "603e" :features ("ppc32"))
   ((:alu 1 1.0 "FXU") (:mul 5 5.0 "FXU") (:div32 37 37.0 "FXU")))
  (ppc-604-gcc ppc-classic32 "604"
   "PowerPC 604 4-issue superscalar OoO 32-bit core (GCC -mcpu=604) [GCC16] *(unverified)*"
   (:gcc-arch "604" :issue-width 4 :features ("ppc32"))
   ((:mul 4 2.0 "MCIU") (:div32 20 20.0 "MCIU")))
  (ppc-604e-gcc ppc-classic32 "604e"
   "PowerPC 604e 4-issue superscalar OoO 32-bit core (GCC -mcpu=604e) [GCC16] *(unverified)*"
   (:gcc-arch "604e" :issue-width 4 :features ("ppc32"))
   ((:mul 3 1.0 "MCIU") (:div32 20 20.0 "MCIU")))
  (ppc-750-gcc ppc-g3g4 "750"
   "PowerPC 750 (G3 / Gekko / Broadway / Espresso family) core (GCC -mcpu=750) [GCC16] *(unverified)*"
   (:gcc-arch "750" :vector-regs 0 :features ("ppc32"))
   ((:mul 5 2.0 "FXU0") (:div32 19 19.0 "FXU0")))
  (ppc-7400-gcc ppc-g3g4 "7400"
   "PowerPC 7400 (G4) with 128-bit AltiVec/VMX (GCC -mcpu=7400) [GCC16] *(unverified)*"
   (:gcc-arch "7400" :features ("ppc32" "vmx"))
   nil)
  (ppc-7450-gcc ppc-g3g4 "7450"
   "PowerPC 7450 (G4+) 7-stage superscalar with AltiVec/VMX (GCC -mcpu=7450) [GCC16] *(unverified)*"
   (:gcc-arch "7450" :issue-width 4 :load-use-latency 3 :mispredict 9 :features ("ppc32" "vmx"))
   (((:alu :setcc :shift :bitcnt :select :carry :bitmanip) 1 0.33 "FXU0 FXU1 FXU2")
    (:load 3 1.0 "LSU") ((:fadd :fmul :fma) 5 1.0 "FPU") (:div32 23 23.0 "FXU3")))
  ;; Embedded PowerPC (405, 440, 476, A2, e300, e500, e5500, e6500, Titan)
  (ppc-405-gcc ppc-embedded "405"
   "IBM PowerPC 405 single-issue embedded core (GCC -mcpu=405) [GCC16] *(unverified)*"
   (:gcc-arch "405" :xlen 32 :issue-width 1 :vector-regs 0 :features ("ppc32" "mulhw"))
   (((:alu :setcc :shift :bitcnt) 1 1.0 "FXU") (:mul 3 1.0 "MAC") (:div32 35 35.0 "FXU")))
  (ppc-440-gcc ppc-embedded "440"
   "IBM PowerPC 440 dual-issue BookE embedded core (GCC -mcpu=440) [GCC16] *(unverified)*"
   (:gcc-arch "440" :xlen 32 :vector-regs 0 :features ("ppc32" "booke"))
   ((:mul 4 1.0 "FXU") (:div32 34 34.0 "FXU")))
  (ppc-476-gcc ppc-embedded "476"
   "IBM PowerPC 476FP 11-stage OoO BookE embedded core (GCC -mcpu=476) [GCC16] *(unverified)*"
   (:gcc-arch "476" :xlen 32 :in-order nil :vector-regs 0 :features ("ppc32" "booke" "fsqrt"))
   ((:mul 4 1.0 "CFX") (:div32 20 20.0 "CFX")))
  (ppc-a2-gcc ppc-embedded "a2"
   "IBM PowerPC A2 4-thread in-order 64-bit Book3E core (GCC -mcpu=a2) [GCC16] *(unverified)*"
   (:gcc-arch "a2" :xlen 64 :load-use-latency 6 :mispredict 14 :vector-regs 0 :features ("ppc64" "booke" "fsqrt"))
   ((:load 6 1.0 "LSU") (:mul 5 1.0 "XU") (:div32 38 38.0 "XU") (:div64 70 70.0 "XU")))
  (ppc-e300c2-gcc ppc-embedded "e300c2"
   "Freescale e300c2 dual-IU 32-bit embedded core (GCC -mcpu=e300c2) [GCC16] *(unverified)*"
   (:gcc-arch "e300c2" :xlen 32 :vector-regs 0 :features ("ppc32"))
   ((:mul 5 2.0 "FXU") (:div32 37 37.0 "FXU")))
  (ppc-e300c3-gcc ppc-embedded "e300c3"
   "Freescale e300c3 dual-IU + FPU 32-bit embedded core (GCC -mcpu=e300c3) [GCC16] *(unverified)*"
   (:gcc-arch "e300c3" :xlen 32 :vector-regs 0 :features ("ppc32"))
   ((:mul 5 2.0 "FXU") (:div32 37 37.0 "FXU")))
  (ppc-e500mc-gcc ppc-embedded "e500mc"
   "Freescale e500mc dual-issue 32-bit Book3E core (GCC -mcpu=e500mc) [GCC16] *(unverified)*"
   (:gcc-arch "e500mc" :xlen 32 :vector-regs 0 :features ("ppc32" "booke" "isel"))
   ((:mul 4 1.0 "CFX") (:div32 16 14.0 "CFX")))
  (ppc-e500mc64-gcc ppc-embedded "e500mc64"
   "Freescale e500mc64 dual-issue 64-bit Book3E core (GCC -mcpu=e500mc64) [GCC16] *(unverified)*"
   (:gcc-arch "e500mc64" :xlen 64 :vector-regs 0 :features ("ppc64" "booke" "isel"))
   ((:mul 4 1.0 "CFX") (:div32 16 14.0 "CFX") (:div64 26 24.0 "CFX")))
  (ppc-e5500-gcc ppc-embedded "e5500"
   "Freescale/NXP e5500 64-bit Book3E 7-stage core (GCC -mcpu=e5500) [GCC16] *(unverified)*"
   (:gcc-arch "e5500" :xlen 64 :vector-regs 0 :features ("ppc64" "booke" "isel" "popcnt"))
   ((:mul 4 1.0 "CFX") (:div32 16 14.0 "CFX") (:div64 26 24.0 "CFX")))
  (ppc-e6500-gcc ppc-embedded "e6500"
   "Freescale/NXP e6500 64-bit 2-thread Book3E core with AltiVec/VMX (GCC -mcpu=e6500) [GCC16] *(unverified)*"
   (:gcc-arch "e6500" :xlen 64 :vector-regs 32 :features ("ppc64" "booke" "isel" "popcnt" "vmx"))
   ((:mul 4 1.0 "CFX") (:div32 16 14.0 "CFX") (:div64 26 24.0 "CFX")))
  (ppc-titan-gcc ppc-embedded "titan"
   "APM Titan dual-issue OoO 32-bit PowerPC core (GCC -mcpu=titan) [GCC16] *(unverified)*"
   (:gcc-arch "titan" :xlen 32 :in-order nil :vector-regs 0 :features ("ppc32" "booke"))
   ((:mul 3 1.0 "CFX") (:div32 24 24.0 "CFX")))
  ;; 64-bit Server / Console / POWER4..POWER11 (CELL-PPU keeps hardware priority below!)
  (ppc-970-gcc ppc-power-mid "970"
   "IBM PowerPC 970 (G5) 64-bit OoO core with AltiVec/VMX (GCC -mcpu=970) [GCC16] *(unverified)*"
   (:gcc-arch "970" :features ("ppc64" "vmx" "fsqrt"))
   nil)
  (ppc-cell-gcc ppc-power-mid "cell"
   "IBM Cell PPE GCC fallback scheduling model (GCC -mcpu=cell; CELL-PPU takes hardware priority) [GCC16] *(unverified)*"
   (:gcc-arch "cell" :issue-width 2 :in-order t :load-use-latency 2 :mispredict 23
    :features ("ppc64" "vmx" "fsqrt"))
   (((:alu :setcc :shift :bitcnt) 2 1.0 "FXU") (:mul 9 2.0 "FXU") (:mulh 11 4.0 "FXU")
    (:load 2 1.0 "LSU") (:store 1 1.0 "LSU")
    ((:fadd :fmul :fma :fcmp :fcvt :cvt-f2i :cvt-i2f :fminmax :fround) 10 1.0 "FPU")
    ((:fdiv32 :fsqrt32) 56 56.0 "FPU") ((:fdiv64 :fsqrt64) 74 74.0 "FPU")
    (:vcomplex 7 1.0 "VCFX") ((:vfadd :vfmul :vfma) 12 1.0 "VFP") (:vload 3 1.0 "LSU") (:vstore 2 1.0 "LSU")))
  (ppc-power4-gcc ppc-power-mid "power4"
   "IBM POWER4 64-bit OoO PowerISA 2.00 server core (GCC -mcpu=power4) [GCC16] *(unverified)*"
   (:gcc-arch "power4" :vector-regs 0 :features ("ppc64" "fsqrt"))
   nil)
  (ppc-power5-gcc ppc-power-mid "power5"
   "IBM POWER5 2-way SMT OoO PowerISA 2.02 server core (GCC -mcpu=power5) [GCC16] *(unverified)*"
   (:gcc-arch "power5" :vector-regs 0 :features ("ppc64" "fsqrt" "popcntb"))
   nil)
  (ppc-power5p-gcc ppc-power-mid "power5+"
   "IBM POWER5+ 2-way SMT OoO PowerISA 2.02+ server core (GCC -mcpu=power5+) [GCC16] *(unverified)*"
   (:gcc-arch "power5+" :vector-regs 0 :features ("ppc64" "fsqrt" "popcntb" "fprnd"))
   nil)
  (ppc-power6-gcc ppc-power-mid "power6"
   "IBM POWER6 high-frequency in-order PowerISA 2.05 core with VMX (GCC -mcpu=power6) [GCC16] *(unverified)*"
   (:gcc-arch "power6" :in-order t :issue-width 2 :load-use-latency 4 :mispredict 18
    :features ("ppc64" "vmx" "fsqrt" "popcntb" "fprnd" "dfp"))
   ((:load 4 1.0 "LSU") (:mul 6 1.0 "FXU") (:div32 32 30.0 "FXU") (:div64 56 54.0 "FXU")))
  (ppc-power7-gcc ppc-power-mid "power7"
   "IBM POWER7 4-way SMT OoO PowerISA 2.06 core with VSX (GCC -mcpu=power7) [GCC16] *(unverified)*"
   (:gcc-arch "power7" :issue-width 6 :vector-regs 64 :features ("ppc64" "vmx" "vsx" "fsqrt" "popcntd" "isel"))
   (((:alu :setcc :shift :bitcnt) 2 0.5 "FXU0 FXU1")
    (:div32 28 24.0 "FXU0") (:div64 40 36.0 "FXU0")
    ((:fdiv32 :fsqrt32) 27 14.0 "VSU") ((:fdiv64 :fsqrt64) 33 18.0 "VSU")))
  (ppc-power8-gcc ppc-power-mod "power8"
   "IBM POWER8 8-way SMT OoO PowerISA 2.07 core with VSX2 and crypto (GCC -mcpu=power8) [GCC16] *(unverified)*"
   (:gcc-arch "power8" :issue-width 8 :features ("ppc64" "vmx" "vsx" "fsqrt" "popcntd" "isel" "crypto" "htm"))
   (((:alu :setcc :shift :bitcnt) 2 0.5 "FXU0 FXU1")
    (:load 4 0.5 "LSU0 LSU1") (:vload 5 0.5 "LSU0 LSU1")))
  (ppc-power9-gcc ppc-power-mod "power9"
   "IBM POWER9 OoO PowerISA 3.0B core with VSX3 and IEEE float128 (GCC -mcpu=power9) [GCC16] *(unverified)*"
   (:gcc-arch "power9" :issue-width 8 :features ("ppc64" "vmx" "vsx" "fsqrt" "popcntd" "isel" "crypto" "isa30"))
   ((:div32 16 10.0 "FXU0") (:div64 22 14.0 "FXU0")))
  (ppc-power10-gcc ppc-power-mod "power10"
   "IBM Power10 8-wide OoO PowerISA 3.1 core with prefixed insns and MMA (GCC -mcpu=power10) [GCC16] *(unverified)*"
   (:gcc-arch "power10" :issue-width 8 :features ("ppc64" "vmx" "vsx" "fsqrt" "popcntd" "isel" "crypto" "isa31" "mma"))
   ((:div32 14 8.0 "FXU0") (:div64 20 12.0 "FXU0")
    ((:fadd :fmul :fma :vfadd :vfmul :vfma) 5 0.25 "VSU0 VSU1 VSU2 VSU3")))
  (ppc-power11-gcc ppc-power-mod "power11"
   "IBM Power11 8-wide OoO PowerISA 3.1C core with enhanced MMA (GCC -mcpu=power11) [GCC16] *(unverified)*"
   (:gcc-arch "power11" :issue-width 8 :features ("ppc64" "vmx" "vsx" "fsqrt" "popcntd" "isel" "crypto" "isa31" "mma"))
   ((:div32 14 8.0 "FXU0") (:div64 19 11.0 "FXU0")
    ((:fadd :fmul :fma :vfadd :vfmul :vfma) 5 0.25 "VSU0 VSU1 VSU2 VSU3"))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  ;; Hardware-calibrated Cell PPU registered LAST so it stays at the head of
  ;; *COST-MODELS* and retains priority over all GCC fallback models above.

  (let ((wait-look (getf isa.ppc.wait:*cell-ppe-wait-cycles* :look))
        (wait-idle (getf isa.ppc.wait:*cell-ppe-wait-cycles* :look-idle))
        (wait-clk  (getf isa.ppc.wait:*cell-ppe-wait-cycles* :clock))
        (sys-cyc   isa.ppc.wait:*cell-ppe-syscall-cycles*))
    (register-ppc-cost
     'cell-ppu :cycle
     "Cell Broadband Engine PPE (64-bit PowerPC + VMX, 3.2 GHz, dual-issue in-order, 32 KiB L1 / 512 KiB L2 / 256 MiB XDR)"
     `(:clock-mhz ,isa.ppc.wait:*cell-ppe-clock-mhz*
       :cores 1
       :smt-threads 2
       :issue-width 2
       :in-order t
       :features ("ppc64" "vmx" "fsqrt")
       ;; Memory hierarchy capacities and access latencies ([CBEPH])
       :l1i-bytes 32768
       :l1d-bytes 32768
       :l2-bytes 524288
       :xdr-bytes 268435456
       :cache-line-bytes 128
       :l1-hit-cycles 2
       :l2-hit-cycles 24
       :xdr-miss-cycles 280
       :xdr-peak-mbps 25600
       ;; Real 79.8 MHz mftb silicon calibration: single-PPE VMX 2 MiB XDR stream = 1.18 GB/s
       :xdr-stream-mbps 1200
       ;; 23-stage in-order PPE effective IPC (milli-IPC) calibrated from W1 scalar (374.8 ns / 356 insns)
       ;; and W2 VMX (30,965 ns / 24,584 insns + L2 misses): ~0.30-0.33 IPC
       :in-order-ipc-milli 330
       ;; Control-flow and OS penalties (23-stage in-order pipeline; [CBEPH], unverified section)
       :branch-mispredict-cycles 23
       ;; Store-to-load forwarding (LHS) stall when 8-byte std feeds 16-byte lvx or stvx feeds ld
       ;; ([CBEPH], *(unverified: to be measured on console)*)
       :lhs-stall-cycles 40
       :branch (:miss 23 :taken nil :expects :learns :hint :in-word
                :miss-source :documented :taken-source :unknown
                :ref "[CBEPH] (23-stage PPE pipeline, unverified section)")
       :syscall-cycles ,sys-cyc
       :dispatch-overhead-ns 40
       ;; Real-silicon Cell PPE wait & SMT sibling-slowdown facts (src/isa/ppc/wait.lisp, 2026-12-29, #5628)
       :pause-idle-cycles ,wait-idle
       :wait-clock-share ,isa.ppc.wait:*cell-ppe-clock-share*
       :wait-looks ,(isa.ppc.wait:cell-ppe-wait-looks)
       :wait-line-spins ,(isa.ppc.wait:cell-ppe-line-spins)
       :smt-wait-slowdown-milli ,(getf isa.ppc.wait:*cell-ppe-smt-wait-slowdown* :share-16-milli)
       :smt-wait-unshared-slowdown-milli ,(getf isa.ppc.wait:*cell-ppe-smt-wait-slowdown* :per-look-milli)
       ;; Cross-domain transfer & sync parameters (79.8 MHz mftb real-silicon calibrated)
       ;; PPU<->SPU mailbox kickoff+wait round-trip measured 1,568 ns (1,887.1 - 319.2 ns) -> 785 ns one-way
       :spu-mbox-kick-ns 785
       :spu-signal-ns 110
       :rsx-fifo-write-ns 80
       ;; Real-silicon 64 KiB uncached PPE GDDR3 readback measured 8,592.4 us (7.63 MB/s)
       :gddr3-read-mbps 8
       :gddr3-write-mbps 4000
       :gddr3-read-setup-ns 350
       ;; Domain descriptor for heterogeneous DAG solvers
       :domain :ppu
       :capabilities (:scalar :control :branch :syscall :vmx :dma-kick :fifo-write :coherent-xdr)
       :local-memory :l2
       :local-capacity-bytes 524288
       :backing-memory :xdr)
     `(;; Fixed-point unit (FXU) & branch unit (BRU)
       (:alu      (:x 2    1.0    1 "FXU"   :cbeph))
       (:mul      (:x 9    2.0    1 "FXU"   :cbeph))
       (:mulh     (:x 11   4.0    1 "FXU"   :cbeph))
       (:div32    (:x 36   36.0   1 "FXU"   :cbeph))
       (:div64    (:x 68   68.0   1 "FXU"   :cbeph))
       (:branch   (:x 2    1.0    1 "BRU"   :cbeph))
       (:syscall  (:x ,sys-cyc ,(float sys-cyc 1.0) 1 "BRU" :est))
       ;; Load/store unit (LSU): L1 hit latency; L2/XDR misses priced separately
       (:load     (:x 2    1.0    1 "LSU"   :cbeph))
       (:store    (:x 1    1.0    1 "LSU"   :cbeph))
       (:atomic   (:x 30   24.0   1 "LSU"   :est))
       ;; Synchronization, Cell PPE pause look (word read + compare + 4x or 31,31,31: 54 cyc SMT busy / 23 idle),
       ;; and timebase read (mftb: 48 cyc) from real 3.2 GHz PS3 silicon (src/isa/ppc/wait.lisp)
       (:fence    (:x 12   12.0   1 "LSU"   :cbeph))
       (:pause    (:x ,wait-look ,(float wait-look 1.0) 1 "FXU" :silicon))
       (:timestamp (:x ,wait-clk ,(float wait-clk 1.0) 1 "FXU" :silicon))
       ;; Scalar floating-point unit (FPU: 10-cycle pipeline, unpipelined div/sqrt)
       (:fadd     (:x 10   1.0    1 "FPU"   :cbeph))
       (:fdiv32   (:x 56   56.0   1 "FPU"   :cbeph))
       (:fdiv64   (:x 74   74.0   1 "FPU"   :cbeph))
       (:libm     (:x 48   32.0   1 "FPU"   :est))
       ;; VMX / AltiVec unit (VXU: 128-bit 4x32-bit, simple / complex / permute / FP)
       (:valu     (:x 2    1.0    1 "VSFX"  :cbeph))
       (:vcomplex (:x 7    1.0    1 "VCFX"  :cbeph))
       (:vperm    (:x 2    1.0    1 "VPERM" :cbeph))
       (:vfadd    (:x 12   1.0    1 "VFP"   :cbeph))
       (:vload    (:x 3    1.0    1 "LSU"   :cbeph))
       (:vstore   (:x 2    1.0    1 "LSU"   :cbeph)))
     '((:alu :shift :bitcnt)
       (:fadd :fmul :fma :cvt-f2i :cvt-i2f)
       (:vfadd :vfmul :vfma))))

  ;; Core kind -> Cell PPU class mapping (128-bit VMX where vectorizable, else scalar)
  (defcostkinds :ppc
    :widths ((:x 128 "vmx"))
    :vector-files (vr)
    :rows ((:alu :valu 32) (:setcc :valu 32) (:shift :valu 32)
           (:mul :vcomplex 32) (:mulh :mulh nil)
           (:div32 :div32 nil) (:div64 :div64 nil) (:bitcnt :bitcnt nil)
           (:load :vload 32) (:store :vstore 32) (:branch :branch nil)
           (:fadd :vfadd 32) (:fmul :vfmul 32) (:fma :vfma 32)
           (:fdiv32 :fdiv32 nil) (:fdiv64 :fdiv64 nil)
           (:fsqrt32 :fsqrt32 nil) (:fsqrt64 :fsqrt64 nil)
           (:fminmax :vfadd 32) (:fcmp :vfadd 32)
           (:fcvt :vfadd 32) (:cvt-f2i :vfadd 32) (:cvt-i2f :vfadd 32)
           (:fround :vfadd 32) (:libm :libm nil)))

  ;; Genuine Cell PPE microarchitectural pipeline exceptions where silicon differs
  ;; from pure DEFINSN semantics:
  ;;   - MULLD: 64-bit integer multiply runs on the 11-cycle / 4-rtp MULH pipe (MULHW/U run on 9-cycle MUL)
  ;;   - FRES/FRSQRTE: scalar FP estimates run on the 10-cycle FPU pipe (not 56-cycle FDIV from NaN/Inf/0 helper)
  ;;   - MFSPR/MFTB: emulator ppu-fast-timebase host-TSC scaling multiply is not a hardware FXU multiply
  ;;   - VSUM*: horizontal vector sums execute on the 7-cycle VCFX pipe despite only adding
  ;;   - VREFP/VRSQRTEFP/VEXPTEFP/VLOGEFP: VMX FP estimates run on the 12-cycle VFP pipe (not scalar FDIV)
  ;;   - VSL/VSR/VSLO/VSRO/VSLDOI & saturating/pixel VPK*/VUPK*PX: execute on Cell PPE's 2-cycle VPERM pipe ([CBEPH])
  ;;   - LVLX/LVRX*/LVSL/LVSR: unaligned vector loads & shift-control vector generators execute on LSU (:vload)
  (defparameter *ppc-cost-exceptions*
    '((mulld . :mulh) (mulhw . :mul) (mulhwu . :mul)
      (fres . :fadd) (frsqrte . :fadd)
      (mfspr . :alu) (mftb . :alu)
      (vsum4ubs . :vcomplex) (vsum4sbs . :vcomplex) (vsum4shs . :vcomplex)
      (vsum2sws . :vcomplex) (vsumsws . :vcomplex)
      (vrefp . :vfma) (vrsqrtefp . :vfma) (vexptefp . :vfma) (vlogefp . :vfma)
      (vsl . :vperm) (vsr . :vperm) (vslo . :vperm) (vsro . :vperm) (vsldoi . :vperm)
      (vpkuhus . :vperm) (vpkuwus . :vperm) (vpkshus . :vperm) (vpkswus . :vperm)
      (vpkshss . :vperm) (vpkswss . :vperm) (vpkpx . :vperm)
      (vupkhpx . :vperm) (vupklpx . :vperm)
      (lvsl . :vload) (lvsr . :vload)
      (lvlx . :vload) (lvlxl . :vload) (lvrx . :vload) (lvrxl . :vload)))

  (defparameter *ppc-syscall-ops* '("LV2-SYSCALL" "SC64-ACTION")
    "PPU-specific syscall hooks recognized by DERIVE-INSN-COST-CLASS.")

  (defun ppc-resolve-insn (insn)
    "Resolve INSN (symbol or insn-info) on the host PPU ISA first, falling back to PPU."
    (if (symbolp insn)
        (or (gethash insn (core::isa-insns-by-name (find-isa (ppu-host-isa))))
            (gethash insn (core::isa-insns-by-name (find-isa 'ppu))))
        insn))

  (defun ppc-insn-class (insn)
    "Classify a PPU instruction (symbol or insn-info) into a CELL-PPU cost class
     automatically from DEFINSN metadata/semantics and *PPC-COST-EXCEPTIONS*."
    (let ((i (ppc-resolve-insn insn)))
      (when i
        (values (derive-insn-cost-class i 'cell-ppu :isa (insn-isa i)
                                        :exceptions *ppc-cost-exceptions*
                                        :ignore-kinds '(:setcc :shift)
                                        :fp-files '(fpr)
                                        :syscall-ops *ppc-syscall-ops*
                                        :empty-class :alu)))))

  (defun ppc-insn-cost (insn &optional (model 'cell-ppu))
    "-> (values cost-entry class) for PPU instruction INSN under MODEL (default CELL-PPU)."
    (let ((i (ppc-resolve-insn insn))
          (ppc-p (eq (costm-isa (find-cost-model model)) :ppc)))
      (when i
        (derive-insn-cost i model :isa (insn-isa i)
                          :exceptions (and ppc-p *ppc-cost-exceptions*)
                          :ignore-kinds (and ppc-p '(:setcc :shift))
                          :fp-files (and ppc-p '(fpr))
                          :syscall-ops *ppc-syscall-ops*
                          :empty-class (and ppc-p :alu)))))

  (defun ppc-insn-cost-units (insn &optional (model 'cell-ppu))
    "INSN's integer matcher price (COST-UNITS) under MODEL (default CELL-PPU)."
    (cost-units (ppc-insn-cost insn model)))

  (defun ppc-working-set-latency-cycles (bytes &optional (model 'cell-ppu))
    "Effective PPU load latency in cycles for WORKING-SET BYTES (L1 <= 32 KiB, L2 <= 512 KiB, else XDR)."
    (let ((props (costm-props (find-cost-model model))))
      (cond ((<= bytes (getf props :l1d-bytes)) (getf props :l1-hit-cycles))
            ((<= bytes (getf props :l2-bytes)) (getf props :l2-hit-cycles))
            (t (getf props :xdr-miss-cycles)))))

  (defun ppc-gddr3-transfer-ns (bytes &key (direction :read) (model 'cell-ppu))
    "Nanoseconds for PPU direct access to RSX GDDR3 VRAM (readback measured 7.63 MB/s uncached on silicon)."
    (if (<= bytes 0)
        0
        (let* ((props (costm-props (find-cost-model model)))
               (mbps (if (eq direction :read)
                         (getf props :gddr3-read-mbps)
                         (getf props :gddr3-write-mbps)))
               (setup (if (eq direction :read) (getf props :gddr3-read-setup-ns) 80)))
          (+ setup (ceiling (* bytes 1000) mbps)))))

  (defun ppc-work-cost-ns (&key (ops '((:alu . 1))) (items 1) (working-set-bytes 0)
                                (vectorizable-p nil) (branch-mispredicts 0) (syscalls 0)
                                (mem-bytes 0) (gddr3-read-bytes 0) (gddr3-write-bytes 0)
                                (model 'cell-ppu))
    "Total estimated PPU execution time in nanoseconds from declarative CELL-PPU facts:
     compute (scalar or 4-lane VMX) + cache-tier miss penalty + branch mispredicts +
     syscalls + XDR streaming + RSX GDDR3 read/write penalties."
    (let* ((m (find-cost-model model))
           (props (costm-props m))
           (mhz (getf props :clock-mhz))
           (issue-w (getf props :issue-width))
           (cycles-per-item 0.0d0))
      (dolist (op ops)
        (let* ((kind (car op))
               (cnt (cdr op))
               (u (if vectorizable-p
                      (multiple-value-bind (v why) (cost-kind-units m kind)
                        (declare (ignore why))
                        (or v 1.0d0))
                      (let ((e (cost-class-entry m kind)))
                        (if e (float (cost-rtp e) 1d0) 1.0d0)))))
          ;; Dual-issue in-order scalar gets modest ILP (~1.35x); VMX is single-pipe per unit
          (let ((eff (if vectorizable-p u (/ u (min 1.35d0 (float issue-w 1d0))))))
            (incf cycles-per-item (* cnt eff)))))
      (let* ((compute-cycles (ceiling (* items cycles-per-item)))
             ;; Cache-line miss latency scaled by working-set tier above L1
             (lines (ceiling (max 0 mem-bytes) (getf props :cache-line-bytes)))
             (mem-lat (ppc-working-set-latency-cycles working-set-bytes m))
             (miss-cycles (if (> working-set-bytes (getf props :l1d-bytes))
                              (* lines (max 0 (- mem-lat (getf props :l1-hit-cycles))))
                              0))
             ;; Sustained XDR bandwidth floor when streaming past L2
             (xdr-stream-ns (if (and (> working-set-bytes (getf props :l2-bytes)) (> mem-bytes 0))
                                (ceiling (* mem-bytes 1000) (getf props :xdr-stream-mbps))
                                0))
             (br-cycles (* branch-mispredicts (getf props :branch-mispredict-cycles)))
             (sys-cycles (* syscalls (getf props :syscall-cycles)))
             (total-cycles (+ compute-cycles miss-cycles br-cycles sys-cycles))
             (cpu-ns (max xdr-stream-ns (ceiling (* total-cycles 1000) mhz)))
             (gddr3-ns (+ (ppc-gddr3-transfer-ns gddr3-read-bytes :direction :read :model m)
                          (ppc-gddr3-transfer-ns gddr3-write-bytes :direction :write :model m))))
        (+ (getf props :dispatch-overhead-ns) cpu-ns gddr3-ns)))))
