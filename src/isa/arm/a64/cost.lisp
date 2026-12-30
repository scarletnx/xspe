;;;; cost.lisp - AArch64 A64 instruction cost pricing and real-silicon A64 CPU cost models.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Prices A64 instructions automatically from their DEFA64 semantics and metadata
;;;; (DERIVE-INSN-COST, src/core/cost/derive.lisp). By default A64-INSN-COST keeps
;;;; GENERIC-CPU for host-neutral builds, and registers four hardware-calibrated A64
;;;; silicon cost models captured directly on real Android devices via Amberlith's
;;;; universal soccost suite (scarletnx/amberlith#272):
;;;;
;;;;   - A64-A53         : SM6115 (bengal) little cluster, 4x Cortex-A53 @ 1.805 GHz
;;;;   - A64-A73         : SM6115 (bengal) big cluster,    4x Cortex-A73 @ 2.016 GHz
;;;;   - A64-ORYON-PERF  : SM8750 (sun)    perf cluster,   6x Oryon Perf @ 3.533 GHz
;;;;   - A64-ORYON-PRIME : SM8750 (sun)    prime cluster,  2x Oryon Prime @ 4.320 GHz
;;;;
;;;; Each silicon core supplies only its measured/distinct pipe rows; sibling classes
;;;; are derived via DERIVE-CPU-COST-ROWS (src/core/cost/derive.lisp). Registering
;;;; these models preserves the build's *COST-CPU* so x86-64 builds keep their own
;;;; host cost model while A64-targeting planners and tests query any real A64 core
;;;; model directly via FIND-COST-MODEL or (A64-INSN-COST insn model).

(in-package :isa.a64)

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defvar *a64-cost-models* nil
    "registered hardware-calibrated A64 cost model symbols")

  (defun a64-merge-props (base extra)
    (let ((out (copy-list base)))
      (loop for (k v) on extra by #'cddr do (setf (getf out k) v))
      out))

  (defun a64-expand-rows (rows)
    (loop for r in rows
          append (if (consp (car r))
                     (mapcar (lambda (k) (cons k (cdr r))) (car r))
                     (list r))))

  (defun a64-merge-rows (base extra)
    (let* ((eb (a64-expand-rows base))
           (ee (a64-expand-rows extra))
           (ov (mapcar #'car ee)))
      (append (remove-if (lambda (r) (member (car r) ov :test #'eq)) eb) ee)))

  ;; GCC AArch64 -mcpu= fallback baselines derived from gcc/config/aarch64/
  ;; aarch64-cores.def, aarch64-tuning-models.def, aarch64-cost-tables.h,
  ;; cortex-a53.md, cortex-a57.md, thunderx*.md, falkor.md, saphira.md,
  ;; tsv110.md and neoverse*.md [GCC16] *(unverified)*.
  ;; Registered BEFORE our Amberlith real-silicon models (A64-A53, A64-A73,
  ;; A64-ORYON-PERF, A64-ORYON-PRIME) with :default nil so real silicon
  ;; always stays at the head of *COST-MODELS* and retains priority.
  (defparameter *a64-gcc-bases*
    '(;; In-order little cores (Cortex-A34/A35/A53/A55/A510/A520/R82, ThunderX)
      (a64-ino
       (:issue-width 2 :in-order t :load-use-latency 3 :mispredict 8
        :l1i-line 64 :l1d-line 64 :gpr-regs 32 :vector-regs 32)
       (((:alu :shift :bitmanip :bitcnt :select :setcc :carry) 1 0.5 "ALU0 ALU1")
        (:mul 4 1.0 "MAC") (:mulh 5 2.0 "MAC")
        (:div32 12 12.0 "DIV") (:div64 20 20.0 "DIV")
        (:branch 1 1.0 "BR") (:load 3 1.0 "LDST") (:store 1 1.0 "LDST")
        (:atomic 16 14.0 2 "LDST") (:fence 10 10.0 "SYS") (:timestamp 20 20.0 "SYS")
        ((:fadd :fmul :fcmp :fcvt :fround :fminmax :frcp :mov-f2i :mov-i2f) 4 1.0 "FP")
        (:fma 6 1.0 "FP") ((:cvt-i2f :cvt-f2i) 5 1.0 "FP")
        ((:fdiv32 :fsqrt32) 15 14.0 "FPDIV") ((:fdiv64 :fsqrt64) 28 27.0 "FPDIV")
        ((:valu :vcmp :vshift :vshuf :vperm :vblend :vselect :vextract :vinsert :vwiden :vbitcnt) 3 1.0 "NEON")
        ((:vmul :vmul32 :vhadd :vcvt :clmul) 4 1.0 "NEON") (:vmul64 5 2.0 "NEON")
        (:vload 3 1.0 "LDST") (:vstore 1 1.0 "LDST") (:crc 3 1.0 "CRC")))
      ;; Mid-width OoO cores (Cortex-A57/A65/A72/A73/A75, Neoverse-E1, X-Gene1, Falkor, ThunderX2, TSV110, Exynos-M1/M3, A64FX)
      (a64-ooo-mid
       (:issue-width 3 :in-order nil :load-use-latency 4 :mispredict 14
        :l1i-line 64 :l1d-line 64 :gpr-regs 32 :vector-regs 32)
       (((:alu :shift :bitmanip :bitcnt :select :setcc :carry) 1 0.5 "ALU0 ALU1")
        (:mul 3 1.0 "MAC") (:mulh 4 1.0 "MAC")
        (:div32 10 8.0 "DIV") (:div64 16 14.0 "DIV")
        (:branch 1 1.0 "BR") (:load 4 0.5 "LD0 LD1") (:store 1 1.0 "ST")
        (:atomic 18 14.0 2 "LD0") (:fence 10 10.0 "SYS") (:timestamp 16 16.0 "SYS")
        ((:fadd :fcmp :fcvt :fround :fminmax :frcp) 3 0.5 "FP0 FP1")
        (:fmul 4 0.5 "FP0 FP1") (:fma 5 0.5 "FP0 FP1")
        ((:cvt-i2f :cvt-f2i :mov-f2i :mov-i2f) 4 1.0 "FP0")
        ((:fdiv32 :fsqrt32) 11 7.0 "FPDIV") ((:fdiv64 :fsqrt64) 18 13.0 "FPDIV")
        ((:valu :vcmp :vshift :vblend :vselect) 2 0.5 "NEON0 NEON1")
        ((:vshuf :vperm :vextract :vinsert :vwiden :vhadd :vbitcnt :vcvt) 3 0.5 "NEON0 NEON1")
        ((:vmul :vmul32 :clmul) 4 0.5 "NEON0 NEON1") (:vmul64 5 1.0 "NEON0")
        (:vload 4 0.5 "LD0 LD1") (:vstore 1 1.0 "ST") (:crc 2 1.0 "CRC")))
      ;; Wide OoO big/server cores (Cortex-A76..A725, Neoverse-N1/N2/N3, Ampere1/1A/1B, Saphira, ThunderX3, OcteonTX2, Exynos-M4/M5)
      (a64-ooo-wide
       (:issue-width 4 :in-order nil :load-use-latency 4 :mispredict 12
        :l1i-line 64 :l1d-line 64 :gpr-regs 32 :vector-regs 32)
       (((:alu :shift :bitmanip :bitcnt :select :setcc :carry) 1 0.33 "ALU0 ALU1 ALU2")
        (:mul 2 0.5 "MAC0 MAC1") (:mulh 3 1.0 "MAC0")
        (:div32 8 6.0 "DIV") (:div64 12 10.0 "DIV")
        (:branch 1 0.5 "BR0 BR1") (:load 4 0.5 "LD0 LD1") (:store 1 0.5 "ST0 ST1")
        (:atomic 16 10.0 1 "LD0") (:fence 8 8.0 "SYS") (:timestamp 8 8.0 "SYS")
        ((:fadd :fcmp :fcvt :fround :fminmax :frcp) 2 0.5 "FP0 FP1")
        (:fmul 3 0.5 "FP0 FP1") (:fma 4 0.5 "FP0 FP1")
        ((:cvt-i2f :cvt-f2i) 3 0.5 "FP0 FP1") ((:mov-f2i :mov-i2f) 2 0.5 "FP0 FP1")
        ((:fdiv32 :fsqrt32) 9 5.0 "FPDIV") ((:fdiv64 :fsqrt64) 14 9.0 "FPDIV")
        ((:valu :vcmp :vshift :vblend :vselect) 2 0.5 "NEON0 NEON1")
        ((:vshuf :vperm :vextract :vinsert :vwiden :vhadd :vbitcnt :vcvt) 2 0.5 "NEON0 NEON1")
        ((:vmul :vmul32 :clmul) 3 0.5 "NEON0 NEON1") (:vmul64 4 1.0 "NEON0")
        (:vload 4 0.5 "LD0 LD1") (:vstore 1 0.5 "ST0 ST1") (:crc 2 0.5 "CRC")))
      ;; Ultra-wide OoO prime/datacentre cores (Cortex-X1..X925, Neoverse-V1/V2/V3, Grace, Olympus, Apple A12/M1..M4, Oryon-1, Fujitsu Monaka)
      (a64-ooo-ultra
       (:issue-width 8 :in-order nil :load-use-latency 4 :mispredict 14
        :l1i-line 64 :l1d-line 64 :gpr-regs 32 :vector-regs 32)
       (((:alu :shift :bitmanip :bitcnt :select :setcc :carry) 1 0.17 "ALU0 ALU1 ALU2 ALU3 ALU4 ALU5")
        (:mul 2 0.33 "MAC0 MAC1 MAC2") (:mulh 3 0.5 "MAC0 MAC1")
        (:div32 7 4.0 "DIV") (:div64 10 6.0 "DIV")
        (:branch 1 0.5 "BR0 BR1") (:load 4 0.33 "LD0 LD1 LD2") (:store 1 0.5 "ST0 ST1")
        (:atomic 14 8.0 1 "LD0") (:fence 6 6.0 "SYS") (:timestamp 5 5.0 "SYS")
        ((:fadd :fcmp :fcvt :fround :fminmax :frcp) 2 0.25 "FP0 FP1 FP2 FP3")
        (:fmul 3 0.25 "FP0 FP1 FP2 FP3") (:fma 4 0.25 "FP0 FP1 FP2 FP3")
        ((:cvt-i2f :cvt-f2i) 3 0.33 "FP0 FP1 FP2") ((:mov-f2i :mov-i2f) 2 0.33 "FP0 FP1 FP2")
        ((:fdiv32 :fsqrt32) 8 4.0 "FPDIV") ((:fdiv64 :fsqrt64) 12 6.0 "FPDIV")
        ((:valu :vcmp :vshift :vblend :vselect) 2 0.25 "NEON0 NEON1 NEON2 NEON3")
        ((:vshuf :vperm :vextract :vinsert :vwiden :vhadd :vbitcnt :vcvt) 2 0.25 "NEON0 NEON1 NEON2 NEON3")
        ((:vmul :vmul32 :clmul) 3 0.25 "NEON0 NEON1 NEON2 NEON3") (:vmul64 4 0.5 "NEON0 NEON1")
        (:vload 4 0.33 "LD0 LD1 LD2") (:vstore 1 0.5 "ST0 ST1") (:crc 2 0.33 "CRC")))))

  (defun register-a64-cost (name unit doc props base-rows &optional extra-aliases)
    "Register an A64 CPU cost model in core. Select it as *COST-CPU* when the build's
     CPU host is :A64 (or *COST-CPU* is already an :A64 model) and no non-generic
     foreign-host model is active; otherwise preserve *COST-CPU*."
    (let* ((cpu *cost-cpu*)
           (cur (and cpu (find-cost-model cpu nil)))
           (host (getf (find-model 'build nil) :rec-host))
           (select (and (or (eq host :a64)
                            (and cur (eq (costm-isa cur) :a64)))
                        (or (null cur)
                            (eq (costm-isa cur) :generic)
                            (eq (costm-isa cur) :a64))))
           (rows (derive-cpu-cost-rows base-rows :extra-aliases extra-aliases)))
      (core::register-cost-model name :a64 :cpu unit doc props rows)
      (unless select
        (setq *cost-cpu* cpu))
      (pushnew name *a64-cost-models*)
      name)))

(defmacro def-a64-gcc-models (&body specs)
  "Register AArch64 GCC -mcpu= fallback cost models from family baselines with delta overrides."
  `(progn
     ,@(loop for (name base cpu doc extra-props extra-rows) in specs
             for b = (or (assoc base *a64-gcc-bases*)
                         (error "unknown A64 GCC baseline ~S for ~S" base name))
             for props = (a64-merge-props
                          (second b)
                          (list* :source :gcc :priority :gcc :gcc-fallback t
                                 :gcc-backend "aarch64" :gcc-tune cpu extra-props))
             for rows = (a64-merge-rows (third b) extra-rows)
             collect `(defarchcost ,name :isa :a64 :default nil
                        :doc ,doc :props ,props :rows ,rows))))

(def-a64-gcc-models
  ;; Generic & ARM Cortex-A/R in-order / little cores
  (a64-generic-gcc a64-ooo-mid "generic"
   "GCC generic AArch64 tuning model (GCC -mtune=generic) [GCC16] *(unverified)*"
   (:gcc-arch "armv8-a" :features ("a64" "neon" "fp"))
   nil)
  (a64-cortex-a34-gcc a64-ino "cortex-a34"
   "ARM Cortex-A34 in-order AArch64-only ARMv8-A core (GCC -mcpu=cortex-a34) [GCC16] *(unverified)*"
   (:gcc-arch "armv8-a" :features ("a64" "neon" "fp" "crc"))
   nil)
  (a64-cortex-a35-gcc a64-ino "cortex-a35"
   "ARM Cortex-A35 8-stage in-order ARMv8-A core (GCC -mcpu=cortex-a35) [GCC16] *(unverified)*"
   (:gcc-arch "armv8-a" :features ("a64" "neon" "fp" "crc"))
   nil)
  (a64-cortex-a53-gcc a64-ino "cortex-a53"
   "ARM Cortex-A53 GCC fallback model (GCC -mcpu=cortex-a53; Amberlith A64-A53 takes priority) [GCC16] *(unverified)*"
   (:gcc-arch "armv8-a" :features ("a64" "neon" "fp" "crc"))
   nil)
  (a64-cortex-a55-gcc a64-ino "cortex-a55"
   "ARM Cortex-A55 dual-issue in-order ARMv8.2-A core (GCC -mcpu=cortex-a55) [GCC16] *(unverified)*"
   (:gcc-arch "armv8.2-a" :features ("a64" "neon" "fp" "crc" "lse" "rdm" "dotprod" "fp16" "rcpc"))
   ((:mul 3 1.0 "MAC") (:div32 10 10.0 "DIV") (:div64 17 17.0 "DIV")))
  (a64-cortex-a510-gcc a64-ino "cortex-a510"
   "ARM Cortex-A510 3-wide in-order ARMv9-A core with SVE2 (GCC -mcpu=cortex-a510) [GCC16] *(unverified)*"
   (:gcc-arch "armv9-a" :issue-width 3 :features ("a64" "neon" "fp" "crc" "lse" "dotprod" "i8mm" "bf16" "sve" "sve2"))
   (((:alu :shift :bitmanip :bitcnt :select :setcc :carry) 1 0.33 "ALU0 ALU1 ALU2") (:mul 3 1.0 "MAC")))
  (a64-cortex-a520-gcc a64-ino "cortex-a520"
   "ARM Cortex-A520 3-wide in-order ARMv9.2-A core with SVE2 (GCC -mcpu=cortex-a520) [GCC16] *(unverified)*"
   (:gcc-arch "armv9.2-a" :issue-width 3 :features ("a64" "neon" "fp" "crc" "lse" "dotprod" "i8mm" "bf16" "sve" "sve2"))
   (((:alu :shift :bitmanip :bitcnt :select :setcc :carry) 1 0.33 "ALU0 ALU1 ALU2") (:mul 3 1.0 "MAC")))
  (a64-cortex-r82-gcc a64-ino "cortex-r82"
   "ARM Cortex-R82 8-stage in-order ARMv8-R64 real-time core (GCC -mcpu=cortex-r82) [GCC16] *(unverified)*"
   (:gcc-arch "armv8-r" :features ("a64" "neon" "fp" "crc" "lse" "dotprod"))
   ((:mul 3 1.0 "MAC")))
  ;; ARM Cortex-A big / mid OoO cores
  (a64-cortex-a57-gcc a64-ooo-mid "cortex-a57"
   "ARM Cortex-A57 3-wide OoO ARMv8-A core (GCC -mcpu=cortex-a57) [GCC16] *(unverified)*"
   (:gcc-arch "armv8-a" :features ("a64" "neon" "fp" "crc"))
   nil)
  (a64-cortex-a65-gcc a64-ooo-mid "cortex-a65"
   "ARM Cortex-A65 2-thread SMT OoO ARMv8.2-A core (GCC -mcpu=cortex-a65) [GCC16] *(unverified)*"
   (:gcc-arch "armv8.2-a" :issue-width 2 :features ("a64" "neon" "fp" "crc" "lse" "rdm" "dotprod" "rcpc"))
   nil)
  (a64-cortex-a72-gcc a64-ooo-mid "cortex-a72"
   "ARM Cortex-A72 3-wide OoO ARMv8-A core (GCC -mcpu=cortex-a72) [GCC16] *(unverified)*"
   (:gcc-arch "armv8-a" :features ("a64" "neon" "fp" "crc"))
   ((:div32 9 7.0 "DIV") (:div64 15 12.0 "DIV")))
  (a64-cortex-a73-gcc a64-ooo-mid "cortex-a73"
   "ARM Cortex-A73 GCC fallback model (GCC -mcpu=cortex-a73; Amberlith A64-A73 takes priority) [GCC16] *(unverified)*"
   (:gcc-arch "armv8-a" :issue-width 2 :features ("a64" "neon" "fp" "crc"))
   ((:load 3 1.0 "LDST")))
  (a64-cortex-a75-gcc a64-ooo-mid "cortex-a75"
   "ARM Cortex-A75 3-wide OoO ARMv8.2-A core (GCC -mcpu=cortex-a75) [GCC16] *(unverified)*"
   (:gcc-arch "armv8.2-a" :features ("a64" "neon" "fp" "crc" "lse" "rdm" "dotprod" "fp16" "rcpc"))
   ((:fma 4 0.5 "FP0 FP1")))
  (a64-cortex-a76-gcc a64-ooo-wide "cortex-a76"
   "ARM Cortex-A76 4-wide OoO ARMv8.2-A core (GCC -mcpu=cortex-a76) [GCC16] *(unverified)*"
   (:gcc-arch "armv8.2-a" :features ("a64" "neon" "fp" "crc" "lse" "rdm" "dotprod" "fp16" "rcpc"))
   nil)
  (a64-cortex-a77-gcc a64-ooo-wide "cortex-a77"
   "ARM Cortex-A77 4-wide OoO ARMv8.2-A core with MOP cache (GCC -mcpu=cortex-a77) [GCC16] *(unverified)*"
   (:gcc-arch "armv8.2-a" :features ("a64" "neon" "fp" "crc" "lse" "rdm" "dotprod" "fp16" "rcpc"))
   (((:alu :shift :bitmanip :bitcnt :select :setcc :carry) 1 0.25 "ALU0 ALU1 ALU2 ALU3")))
  (a64-cortex-a78-gcc a64-ooo-wide "cortex-a78"
   "ARM Cortex-A78 4-wide OoO ARMv8.2-A core (GCC -mcpu=cortex-a78) [GCC16] *(unverified)*"
   (:gcc-arch "armv8.2-a" :features ("a64" "neon" "fp" "crc" "lse" "rdm" "dotprod" "fp16" "rcpc"))
   (((:alu :shift :bitmanip :bitcnt :select :setcc :carry) 1 0.25 "ALU0 ALU1 ALU2 ALU3")))
  (a64-cortex-a78c-gcc a64-ooo-wide "cortex-a78c"
   "ARM Cortex-A78C 4-wide OoO ARMv8.2-A+PAuth core (GCC -mcpu=cortex-a78c) [GCC16] *(unverified)*"
   (:gcc-arch "armv8.2-a" :features ("a64" "neon" "fp" "crc" "lse" "rdm" "dotprod" "fp16" "rcpc" "flagm" "pauth"))
   (((:alu :shift :bitmanip :bitcnt :select :setcc :carry) 1 0.25 "ALU0 ALU1 ALU2 ALU3")))
  (a64-cortex-a710-gcc a64-ooo-wide "cortex-a710"
   "ARM Cortex-A710 4-wide OoO ARMv9-A core with SVE2 (GCC -mcpu=cortex-a710) [GCC16] *(unverified)*"
   (:gcc-arch "armv9-a" :features ("a64" "neon" "fp" "crc" "lse" "dotprod" "i8mm" "bf16" "sve" "sve2" "pauth" "mte"))
   (((:alu :shift :bitmanip :bitcnt :select :setcc :carry) 1 0.25 "ALU0 ALU1 ALU2 ALU3")))
  (a64-cortex-a715-gcc a64-ooo-wide "cortex-a715"
   "ARM Cortex-A715 5-wide OoO AArch64-only ARMv9-A core (GCC -mcpu=cortex-a715) [GCC16] *(unverified)*"
   (:gcc-arch "armv9-a" :issue-width 5 :features ("a64" "neon" "fp" "crc" "lse" "dotprod" "i8mm" "bf16" "sve" "sve2" "pauth" "mte"))
   (((:alu :shift :bitmanip :bitcnt :select :setcc :carry) 1 0.25 "ALU0 ALU1 ALU2 ALU3")))
  (a64-cortex-a720-gcc a64-ooo-wide "cortex-a720"
   "ARM Cortex-A720 5-wide OoO ARMv9.2-A core (GCC -mcpu=cortex-a720) [GCC16] *(unverified)*"
   (:gcc-arch "armv9.2-a" :issue-width 5 :features ("a64" "neon" "fp" "crc" "lse" "dotprod" "i8mm" "bf16" "sve" "sve2" "pauth" "mte"))
   (((:alu :shift :bitmanip :bitcnt :select :setcc :carry) 1 0.25 "ALU0 ALU1 ALU2 ALU3")))
  (a64-cortex-a725-gcc a64-ooo-wide "cortex-a725"
   "ARM Cortex-A725 5-wide OoO ARMv9.2-A core (GCC -mcpu=cortex-a725) [GCC16] *(unverified)*"
   (:gcc-arch "armv9.2-a" :issue-width 5 :features ("a64" "neon" "fp" "crc" "lse" "dotprod" "i8mm" "bf16" "sve" "sve2" "pauth" "mte"))
   (((:alu :shift :bitmanip :bitcnt :select :setcc :carry) 1 0.25 "ALU0 ALU1 ALU2 ALU3") (:load 4 0.33 "LD0 LD1 LD2")))
  ;; ARM Cortex-X prime OoO cores
  (a64-cortex-x1-gcc a64-ooo-ultra "cortex-x1"
   "ARM Cortex-X1 5-wide OoO ARMv8.2-A prime core (GCC -mcpu=cortex-x1) [GCC16] *(unverified)*"
   (:gcc-arch "armv8.2-a" :issue-width 5 :features ("a64" "neon" "fp" "crc" "lse" "rdm" "dotprod" "fp16" "rcpc"))
   (((:alu :shift :bitmanip :bitcnt :select :setcc :carry) 1 0.25 "ALU0 ALU1 ALU2 ALU3")))
  (a64-cortex-x2-gcc a64-ooo-ultra "cortex-x2"
   "ARM Cortex-X2 5-wide OoO ARMv9-A prime core with SVE2 (GCC -mcpu=cortex-x2) [GCC16] *(unverified)*"
   (:gcc-arch "armv9-a" :issue-width 5 :features ("a64" "neon" "fp" "crc" "lse" "dotprod" "i8mm" "bf16" "sve" "sve2" "pauth" "mte"))
   (((:alu :shift :bitmanip :bitcnt :select :setcc :carry) 1 0.25 "ALU0 ALU1 ALU2 ALU3")))
  (a64-cortex-x3-gcc a64-ooo-ultra "cortex-x3"
   "ARM Cortex-X3 6-wide OoO ARMv9-A prime core with SVE2 (GCC -mcpu=cortex-x3) [GCC16] *(unverified)*"
   (:gcc-arch "armv9-a" :issue-width 6 :features ("a64" "neon" "fp" "crc" "lse" "dotprod" "i8mm" "bf16" "sve" "sve2" "pauth" "mte"))
   nil)
  (a64-cortex-x4-gcc a64-ooo-ultra "cortex-x4"
   "ARM Cortex-X4 10-wide OoO ARMv9.2-A prime core with SVE2 (GCC -mcpu=cortex-x4) [GCC16] *(unverified)*"
   (:gcc-arch "armv9.2-a" :issue-width 10 :features ("a64" "neon" "fp" "crc" "lse" "dotprod" "i8mm" "bf16" "sve" "sve2" "pauth" "mte"))
   nil)
  (a64-cortex-x925-gcc a64-ooo-ultra "cortex-x925"
   "ARM Cortex-X925 10-wide OoO ARMv9.2-A flagship core with SVE2 (GCC -mcpu=cortex-x925) [GCC16] *(unverified)*"
   (:gcc-arch "armv9.2-a" :issue-width 10 :features ("a64" "neon" "fp" "crc" "lse" "dotprod" "i8mm" "bf16" "sve" "sve2" "pauth" "mte"))
   ((:load 4 0.25 "LD0 LD1 LD2 LD3")))
  ;; ARM Neoverse server cores
  (a64-neoverse-e1-gcc a64-ooo-mid "neoverse-e1"
   "ARM Neoverse E1 2-thread SMT OoO edge server core (GCC -mcpu=neoverse-e1) [GCC16] *(unverified)*"
   (:gcc-arch "armv8.2-a" :issue-width 2 :features ("a64" "neon" "fp" "crc" "lse" "rdm" "dotprod" "rcpc"))
   nil)
  (a64-neoverse-n1-gcc a64-ooo-wide "neoverse-n1"
   "ARM Neoverse N1 4-wide OoO ARMv8.2-A datacentre core (GCC -mcpu=neoverse-n1) [GCC16] *(unverified)*"
   (:gcc-arch "armv8.2-a" :features ("a64" "neon" "fp" "crc" "lse" "rdm" "dotprod" "fp16" "rcpc"))
   nil)
  (a64-neoverse-n2-gcc a64-ooo-wide "neoverse-n2"
   "ARM Neoverse N2 5-wide OoO ARMv9-A server core with 128-bit SVE2 (GCC -mcpu=neoverse-n2) [GCC16] *(unverified)*"
   (:gcc-arch "armv9-a" :issue-width 5 :features ("a64" "neon" "fp" "crc" "lse" "dotprod" "i8mm" "bf16" "sve" "sve2" "pauth"))
   (((:alu :shift :bitmanip :bitcnt :select :setcc :carry) 1 0.25 "ALU0 ALU1 ALU2 ALU3")))
  (a64-neoverse-n3-gcc a64-ooo-wide "neoverse-n3"
   "ARM Neoverse N3 5-wide OoO ARMv9.2-A server core with SVE2 (GCC -mcpu=neoverse-n3) [GCC16] *(unverified)*"
   (:gcc-arch "armv9.2-a" :issue-width 5 :features ("a64" "neon" "fp" "crc" "lse" "dotprod" "i8mm" "bf16" "sve" "sve2" "pauth"))
   (((:alu :shift :bitmanip :bitcnt :select :setcc :carry) 1 0.25 "ALU0 ALU1 ALU2 ALU3")))
  (a64-neoverse-v1-gcc a64-ooo-ultra "neoverse-v1"
   "ARM Neoverse V1 8-wide OoO ARMv8.4-A HPC core with 2x256-bit SVE (GCC -mcpu=neoverse-v1) [GCC16] *(unverified)*"
   (:gcc-arch "armv8.4-a" :sve-bits 256 :features ("a64" "neon" "fp" "crc" "lse" "dotprod" "i8mm" "bf16" "sve" "pauth"))
   nil)
  (a64-neoverse-v2-gcc a64-ooo-ultra "neoverse-v2"
   "ARM Neoverse V2 8-wide OoO ARMv9-A HPC core with 4x128-bit SVE2 (GCC -mcpu=neoverse-v2) [GCC16] *(unverified)*"
   (:gcc-arch "armv9-a" :sve-bits 128 :features ("a64" "neon" "fp" "crc" "lse" "dotprod" "i8mm" "bf16" "sve" "sve2" "pauth"))
   nil)
  (a64-neoverse-v3-gcc a64-ooo-ultra "neoverse-v3"
   "ARM Neoverse V3 8-wide OoO ARMv9.2-A datacentre core with SVE2 (GCC -mcpu=neoverse-v3) [GCC16] *(unverified)*"
   (:gcc-arch "armv9.2-a" :sve-bits 128 :features ("a64" "neon" "fp" "crc" "lse" "dotprod" "i8mm" "bf16" "sve" "sve2" "pauth"))
   ((:load 4 0.25 "LD0 LD1 LD2 LD3")))
  (a64-neoverse-v3ae-gcc a64-ooo-ultra "neoverse-v3ae"
   "ARM Neoverse V3AE automotive-enhanced ARMv9.2-A core (GCC -mcpu=neoverse-v3ae) [GCC16] *(unverified)*"
   (:gcc-arch "armv9.2-a" :sve-bits 128 :features ("a64" "neon" "fp" "crc" "lse" "dotprod" "i8mm" "bf16" "sve" "sve2" "pauth"))
   ((:load 4 0.25 "LD0 LD1 LD2 LD3")))
  ;; Apple Silicon (A12, M1, M2, M3, M4)
  (a64-apple-a12-gcc a64-ooo-ultra "apple-a12"
   "Apple A12 Vortex 7-wide OoO ARMv8.3-A core (GCC -mcpu=apple-a12) [GCC16] *(unverified)*"
   (:gcc-arch "armv8.3-a" :issue-width 7 :l1i-line 128 :l1d-line 128
    :features ("a64" "neon" "fp" "crc" "lse" "rdm" "fp16" "rcpc" "pauth"))
   ((:load 3 0.5 "LD0 LD1") (:vload 3 0.5 "LD0 LD1")))
  (a64-apple-m1-gcc a64-ooo-ultra "apple-m1"
   "Apple M1 Firestorm 8-wide OoO ARMv8.5-A core (GCC -mcpu=apple-m1) [GCC16] *(unverified)*"
   (:gcc-arch "armv8.5-a" :issue-width 8 :l1i-line 128 :l1d-line 128
    :features ("a64" "neon" "fp" "crc" "lse" "rdm" "dotprod" "fp16" "rcpc" "flagm" "pauth"))
   ((:load 3 0.33 "LD0 LD1 LD2") (:vload 3 0.33 "LD0 LD1 LD2")))
  (a64-apple-m2-gcc a64-ooo-ultra "apple-m2"
   "Apple M2 Avalanche 8-wide OoO ARMv8.6-A core (GCC -mcpu=apple-m2) [GCC16] *(unverified)*"
   (:gcc-arch "armv8.6-a" :issue-width 8 :l1i-line 128 :l1d-line 128
    :features ("a64" "neon" "fp" "crc" "lse" "rdm" "dotprod" "fp16" "bf16" "i8mm" "rcpc" "pauth"))
   ((:load 3 0.33 "LD0 LD1 LD2") (:vload 3 0.33 "LD0 LD1 LD2")))
  (a64-apple-m3-gcc a64-ooo-ultra "apple-m3"
   "Apple M3 9-wide OoO ARMv8.6-A core (GCC -mcpu=apple-m3) [GCC16] *(unverified)*"
   (:gcc-arch "armv8.6-a" :issue-width 9 :l1i-line 128 :l1d-line 128
    :features ("a64" "neon" "fp" "crc" "lse" "rdm" "dotprod" "fp16" "bf16" "i8mm" "rcpc" "pauth"))
   ((:load 3 0.33 "LD0 LD1 LD2") (:vload 3 0.33 "LD0 LD1 LD2")))
  (a64-apple-m4-gcc a64-ooo-ultra "apple-m4"
   "Apple M4 10-wide OoO ARMv9.2-A core with SME (GCC -mcpu=apple-m4) [GCC16] *(unverified)*"
   (:gcc-arch "armv9.2-a" :issue-width 10 :l1i-line 128 :l1d-line 128
    :features ("a64" "neon" "fp" "crc" "lse" "rdm" "dotprod" "fp16" "bf16" "i8mm" "rcpc" "pauth" "sme"))
   ((:load 3 0.25 "LD0 LD1 LD2 LD3") (:vload 3 0.25 "LD0 LD1 LD2 LD3")))
  ;; Ampere, NVIDIA, Qualcomm, AppliedMicro, Cavium/Marvell, Fujitsu, Samsung, Huawei, Microsoft
  (a64-ampere1-gcc a64-ooo-wide "ampere1"
   "Ampere AmpereOne 4-wide OoO ARMv8.6-A cloud core (GCC -mcpu=ampere1) [GCC16] *(unverified)*"
   (:gcc-arch "armv8.6-a" :features ("a64" "neon" "fp" "crc" "lse" "dotprod" "fp16" "bf16" "i8mm" "pauth"))
   nil)
  (a64-ampere1a-gcc a64-ooo-wide "ampere1a"
   "Ampere AmpereOne-A 4-wide OoO ARMv8.6-A+MTE cloud core (GCC -mcpu=ampere1a) [GCC16] *(unverified)*"
   (:gcc-arch "armv8.6-a" :features ("a64" "neon" "fp" "crc" "lse" "dotprod" "fp16" "bf16" "i8mm" "pauth" "mte"))
   nil)
  (a64-ampere1b-gcc a64-ooo-wide "ampere1b"
   "Ampere AmpereOne-M/1B 4-wide OoO ARMv8.7-A cloud core (GCC -mcpu=ampere1b) [GCC16] *(unverified)*"
   (:gcc-arch "armv8.7-a" :issue-width 5 :features ("a64" "neon" "fp" "crc" "lse" "dotprod" "fp16" "bf16" "i8mm" "pauth" "mte"))
   (((:alu :shift :bitmanip :bitcnt :select :setcc :carry) 1 0.25 "ALU0 ALU1 ALU2 ALU3")))
  (a64-grace-gcc a64-ooo-ultra "grace"
   "NVIDIA Grace (Neoverse V2 derived) 8-wide OoO ARMv9-A server core (GCC -mcpu=grace) [GCC16] *(unverified)*"
   (:gcc-arch "armv9-a" :sve-bits 128 :features ("a64" "neon" "fp" "crc" "lse" "dotprod" "i8mm" "bf16" "sve" "sve2" "pauth"))
   nil)
  (a64-olympus-gcc a64-ooo-ultra "olympus"
   "NVIDIA Olympus (Vera) wide OoO ARMv9.2-A server core (GCC -mcpu=olympus) [GCC16] *(unverified)*"
   (:gcc-arch "armv9.2-a" :issue-width 10 :sve-bits 128 :features ("a64" "neon" "fp" "crc" "lse" "dotprod" "i8mm" "bf16" "sve" "sve2" "pauth"))
   ((:load 4 0.25 "LD0 LD1 LD2 LD3")))
  (a64-falkor-gcc a64-ooo-mid "falkor"
   "Qualcomm Centriq 2400 Falkor 4-wide OoO ARMv8-A server core (GCC -mcpu=falkor) [GCC16] *(unverified)*"
   (:gcc-arch "armv8-a" :issue-width 4 :features ("a64" "neon" "fp" "crc" "rdm"))
   ((:load 3 0.5 "LD0 LD1")))
  (a64-saphira-gcc a64-ooo-wide "saphira"
   "Qualcomm Saphira 4-wide OoO ARMv8.4-A server core (GCC -mcpu=saphira) [GCC16] *(unverified)*"
   (:gcc-arch "armv8.4-a" :features ("a64" "neon" "fp" "crc" "lse" "rdm" "dotprod" "rcpc" "pauth"))
   nil)
  (a64-oryon-1-gcc a64-ooo-ultra "oryon-1"
   "Qualcomm Oryon-1 GCC fallback model (GCC -mcpu=oryon-1; Amberlith A64-ORYON-* take priority) [GCC16] *(unverified)*"
   (:gcc-arch "armv8.6-a" :issue-width 8 :features ("a64" "neon" "fp" "crc" "lse" "rdm" "dotprod" "fp16" "bf16" "i8mm" "pauth"))
   nil)
  (a64-xgene1-gcc a64-ooo-mid "xgene1"
   "AppliedMicro X-Gene 1 4-wide OoO ARMv8-A server core (GCC -mcpu=xgene1) [GCC16] *(unverified)*"
   (:gcc-arch "armv8-a" :issue-width 4 :features ("a64" "neon" "fp"))
   ((:mul 4 1.0 "MAC") (:div32 14 14.0 "DIV") (:div64 22 22.0 "DIV")))
  (a64-thunderx-gcc a64-ino "thunderx"
   "Cavium ThunderX CN88xx dual-issue in-order ARMv8-A server core (GCC -mcpu=thunderx) [GCC16] *(unverified)*"
   (:gcc-arch "armv8-a" :l1i-line 128 :l1d-line 128 :features ("a64" "neon" "fp" "crc" "lse"))
   ((:load 4 1.0 "LDST") (:mul 4 1.0 "MAC") (:div32 22 22.0 "DIV") (:div64 38 38.0 "DIV")))
  (a64-thunderx2t99-gcc a64-ooo-mid "thunderx2t99"
   "Cavium/Marvell ThunderX2 CN99xx 4-wide OoO ARMv8.1-A server core (GCC -mcpu=thunderx2t99) [GCC16] *(unverified)*"
   (:gcc-arch "armv8.1-a" :issue-width 4 :features ("a64" "neon" "fp" "crc" "lse" "rdm"))
   ((:load 4 0.5 "LD0 LD1")))
  (a64-thunderx3t110-gcc a64-ooo-wide "thunderx3t110"
   "Marvell ThunderX3 CN11xxx 4-wide OoO ARMv8.3-A server core (GCC -mcpu=thunderx3t110) [GCC16] *(unverified)*"
   (:gcc-arch "armv8.3-a" :features ("a64" "neon" "fp" "crc" "lse" "rdm" "rcpc" "pauth"))
   nil)
  (a64-octeontx2-gcc a64-ooo-wide "octeontx2"
   "Marvell OcteonTX2 3-wide OoO ARMv8.2-A DPU/network core (GCC -mcpu=octeontx2) [GCC16] *(unverified)*"
   (:gcc-arch "armv8.2-a" :issue-width 3 :features ("a64" "neon" "fp" "crc" "lse" "rdm" "dotprod" "rcpc"))
   nil)
  (a64-a64fx-gcc a64-ooo-mid "a64fx"
   "Fujitsu A64FX 4-wide OoO ARMv8.2-A HPC core with 2x512-bit SVE (GCC -mcpu=a64fx) [GCC16] *(unverified)*"
   (:gcc-arch "armv8.2-a" :issue-width 4 :sve-bits 512 :l1i-line 256 :l1d-line 256
    :features ("a64" "neon" "fp" "crc" "lse" "rdm" "fp16" "sve"))
   ((:load 5 0.5 "LD0 LD1") (:fma 9 0.5 "FLA FLB") (:fadd 9 0.5 "FLA FLB") (:fmul 9 0.5 "FLA FLB")
    (:vload 11 0.5 "LD0 LD1")))
  (a64-fujitsu-monaka-gcc a64-ooo-ultra "fujitsu-monaka"
   "Fujitsu MONAKA wide OoO ARMv9.3-A HPC core with 256-bit SVE2 (GCC -mcpu=fujitsu-monaka) [GCC16] *(unverified)*"
   (:gcc-arch "armv9.3-a" :sve-bits 256 :features ("a64" "neon" "fp" "crc" "lse" "dotprod" "i8mm" "bf16" "sve" "sve2" "pauth"))
   nil)
  (a64-exynos-m1-gcc a64-ooo-mid "exynos-m1"
   "Samsung Exynos M1 Mongoose 4-wide OoO ARMv8-A core (GCC -mcpu=exynos-m1) [GCC16] *(unverified)*"
   (:gcc-arch "armv8-a" :issue-width 4 :features ("a64" "neon" "fp" "crc"))
   nil)
  (a64-exynos-m3-gcc a64-ooo-wide "exynos-m3"
   "Samsung Exynos M3 Meerkat 6-wide OoO ARMv8-A core (GCC -mcpu=exynos-m3) [GCC16] *(unverified)*"
   (:gcc-arch "armv8-a" :issue-width 6 :features ("a64" "neon" "fp" "crc"))
   nil)
  (a64-exynos-m4-gcc a64-ooo-wide "exynos-m4"
   "Samsung Exynos M4 Cheetah 6-wide OoO ARMv8.2-A core (GCC -mcpu=exynos-m4) [GCC16] *(unverified)*"
   (:gcc-arch "armv8.2-a" :issue-width 6 :features ("a64" "neon" "fp" "crc" "lse" "rdm" "dotprod" "fp16"))
   nil)
  (a64-exynos-m5-gcc a64-ooo-wide "exynos-m5"
   "Samsung Exynos M5 Lion 6-wide OoO ARMv8.2-A core (GCC -mcpu=exynos-m5) [GCC16] *(unverified)*"
   (:gcc-arch "armv8.2-a" :issue-width 6 :features ("a64" "neon" "fp" "crc" "lse" "rdm" "dotprod" "fp16"))
   nil)
  (a64-tsv110-gcc a64-ooo-wide "tsv110"
   "HiSilicon TaiShan v110 4-wide OoO ARMv8.2-A server core (GCC -mcpu=tsv110) [GCC16] *(unverified)*"
   (:gcc-arch "armv8.2-a" :features ("a64" "neon" "fp" "crc" "lse" "rdm" "dotprod" "fp16"))
   nil)
  (a64-emag-gcc a64-ooo-mid "emag"
   "Ampere eMAG (X-Gene 3) 4-wide OoO ARMv8-A server core (GCC -mcpu=emag) [GCC16] *(unverified)*"
   (:gcc-arch "armv8-a" :issue-width 4 :features ("a64" "neon" "fp" "crc"))
   nil)
  (a64-cobalt-100-gcc a64-ooo-wide "cobalt-100"
   "Microsoft Azure Cobalt 100 (Neoverse N2 derived) ARMv9-A server core (GCC -mcpu=cobalt-100) [GCC16] *(unverified)*"
   (:gcc-arch "armv9-a" :issue-width 5 :features ("a64" "neon" "fp" "crc" "lse" "dotprod" "i8mm" "bf16" "sve" "sve2" "pauth"))
   nil)
  (a64-demeter-gcc a64-ooo-ultra "demeter"
   "ARM Neoverse V2 Demeter 8-wide OoO ARMv9-A server core (GCC -mcpu=demeter) [GCC16] *(unverified)*"
   (:gcc-arch "armv9-a" :sve-bits 128 :features ("a64" "neon" "fp" "crc" "lse" "dotprod" "i8mm" "bf16" "sve" "sve2" "pauth"))
   nil))

(eval-when (:compile-toplevel :load-toplevel :execute)
  ;; Cycle latencies and reciprocal throughputs below are converted directly from
  ;; Amberlith soccost median picosecond measurements at each cluster's peak clock
  ;; (cycles = ps * clock_mhz / 1e6; :amberlith marks directly measured operation kinds,
  ;; :scaled marks unmeasured kinds derived from the cluster's measured ALU/NEON/div ratios).
  ;; Registered LAST so real-silicon models stay at the head of *COST-MODELS* and take priority.

  (register-a64-cost
   'a64-a53 :cycle
   "ARM Cortex-A53 (SM6115 little cluster, 4x @ 1.805 GHz, in-order, Amberlith real-silicon calibrated)"
   '(:soc "SM6115" :platform "bengal" :cluster :little
     :cores 4 :clock-mhz 1805 :in-order t :cntfrq-hz 19200000
     :features ("a64" "neon" "fp" "crc")
     :alu-lat-ps 567 :alu-tput-ps 349 :bitfield-lat-ps 1316 :mul-lat-ps 3299
     :udiv-lat-ps 11075 :sdiv-lat-ps 9367 :branch-mispredict-ps 7623
     :neon-add-lat-ps 1259 :neon-fmla-lat-ps 2758 :neon-fmla-tput-ps 597
     :neon-tbl-lat-ps 1338 :neon-l1-bw-mbps 14177 :cas-lat-ps 12417
     :l1-hit-ps 1706 :l2-256k-ps 10265 :l2-512k-ps 139523 :llc-2m-ns 159 :ram-miss-ns 194
     :ram-read-mbps 2228 :ram-write-mbps 6847 :ram-copy-mbps 3867
     :intra-cluster-bounce-ns 357 :cross-cluster-bounce-ns 380
     :cntvct-read-ps 209175 :clock-gettime-ns 465
     :rates (((:cpu :read :lpddr) 448833) ((:cpu :write :lpddr) 146049) ((:cpu :copy :lpddr) 258598)))
   '((:alu       (:x 1.0  0.63 1 "ALU"   :amberlith))
     (:shift     (:x 2.4  0.63 1 "ALU"   :amberlith))
     (:bitmanip  (:x 2.4  0.63 1 "ALU"   :amberlith))
     (:mul       (:x 6.0  2.0  1 "MAC"   :amberlith))
     (:div32     (:x 17.0 17.0 1 "DIV"   :amberlith))
     (:div64     (:x 20.0 20.0 1 "DIV"   :amberlith))
     (:branch    (:x 1.0  1.0  1 "BR"    :amberlith))
     (:load      (:x 3.1  1.0  1 "LDST"  :amberlith))
     (:store     (:x 1.0  1.0  1 "LDST"  :amberlith))
     (:atomic    (:x 22.4 22.4 2 "LDST"  :amberlith))
     (:fence     (:x 10.0 10.0 1 "SYS"   :scaled))
     (:pause     (:x 1.0  1.0  1 "SYS"   :scaled))
     (:timestamp (:x 378  378  1 "SYS"   :amberlith))
     (:timedwait (:x 1805 1805 1 "SYS"   :scaled))
     (:fadd      (:x 4.0  1.0  1 "FP"    :scaled))
     (:fmul      (:x 4.0  1.0  1 "FP"    :scaled))
     (:fma       (:x 5.0  1.08 1 "FP"    :amberlith))
     (:fdiv32    (:x 14.0 14.0 1 "FPDIV" :scaled))
     (:fdiv64    (:x 24.0 24.0 1 "FPDIV" :scaled))
     (:cvt-i2f   (:x 5.0  1.0  1 "FP"    :scaled))
     (:mov-f2i   (:x 4.0  1.0  1 "FP"    :scaled))
     (:valu      (:x 2.3  1.0  1 "NEON"  :amberlith))
     (:vmul      (:x 5.0  1.08 1 "NEON"  :scaled))
     (:vmul64    (:x 6.0  2.0  1 "NEON"  :scaled))
     (:vshuf     (:x 2.4  1.0  1 "NEON"  :amberlith))
     (:vperm     (:x 2.4  1.0  1 "NEON"  :amberlith))
     (:vload     (:x 3.1  1.0  1 "LDST"  :amberlith))
     (:vstore    (:x 1.0  1.0  1 "LDST"  :amberlith))
     (:vhadd     (:x 3.0  1.0  1 "NEON"  :scaled))
     (:vcvt      (:x 4.0  1.0  1 "NEON"  :scaled))
     (:crc       (:x 3.0  1.0  1 "CRC"   :scaled))
     (:clmul     (:x 4.0  1.0  1 "NEON"  :scaled)))
   '((:vshuf :vshift :vwiden)))

  (register-a64-cost
   'a64-a73 :cycle
   "ARM Cortex-A73 (SM6115 big cluster, 4x @ 2.016 GHz, out-of-order, Amberlith real-silicon calibrated)"
   '(:soc "SM6115" :platform "bengal" :cluster :big
     :cores 4 :clock-mhz 2016 :in-order nil :cntfrq-hz 19200000
     :features ("a64" "neon" "fp" "crc")
     :alu-lat-ps 497 :alu-tput-ps 280 :bitfield-lat-ps 747 :mul-lat-ps 2524
     :udiv-lat-ps 8442 :sdiv-lat-ps 8442 :branch-mispredict-ps 6695
     :neon-add-lat-ps 1490 :neon-fmla-lat-ps 1490 :neon-fmla-tput-ps 591
     :neon-tbl-lat-ps 2979 :neon-l1-bw-mbps 20893 :cas-lat-ps 9945
     :l1-hit-ps 1491 :l2-256k-ps 11920 :l2-512k-ps 13125 :llc-2m-ns 103 :ram-miss-ns 176
     :ram-read-mbps 8652 :ram-write-mbps 11600 :ram-copy-mbps 10521
     :intra-cluster-bounce-ns 270 :cross-cluster-bounce-ns 380
     :cntvct-read-ps 209175 :clock-gettime-ns 465
     :storage-seq-write-mbps 141 :storage-rand-read-4k-ns 2347
     :ipc-futex-ns 16342 :ipc-pipe-ns 18445 :ipc-epoll-ns 20245 :mmap-fault-4k-ns 3304
     :rates (((:cpu :read :lpddr) 115586) ((:cpu :write :lpddr) 86206) ((:cpu :copy :lpddr) 95045)
             ((:storage :seq-write) 7082621) ((:storage :seq-read) 389517)))
   '((:alu       (:x 1.0  0.56 1 "ALU"   :amberlith))
     (:shift     (:x 1.5  0.56 1 "ALU"   :amberlith))
     (:bitmanip  (:x 1.5  0.56 1 "ALU"   :amberlith))
     (:mul       (:x 5.1  1.0  1 "MAC"   :amberlith))
     (:div32     (:x 17.0 17.0 1 "DIV"   :amberlith))
     (:div64     (:x 17.0 17.0 1 "DIV"   :amberlith))
     (:branch    (:x 1.0  1.0  1 "BR"    :amberlith))
     (:load      (:x 3.0  1.0  1 "LDST"  :amberlith))
     (:store     (:x 1.0  1.0  1 "LDST"  :amberlith))
     (:atomic    (:x 20.0 20.0 2 "LDST"  :amberlith))
     (:fence     (:x 8.0  8.0  1 "SYS"   :scaled))
     (:pause     (:x 1.0  1.0  1 "SYS"   :scaled))
     (:timestamp (:x 422  422  1 "SYS"   :amberlith))
     (:timedwait (:x 2016 2016 1 "SYS"   :scaled))
     (:fadd      (:x 3.0  0.60 1 "FP"    :scaled))
     (:fmul      (:x 3.0  0.60 1 "FP"    :scaled))
     (:fma       (:x 3.0  1.19 1 "FP"    :amberlith))
     (:fdiv32    (:x 11.0 11.0 1 "FPDIV" :scaled))
     (:fdiv64    (:x 18.0 18.0 1 "FPDIV" :scaled))
     (:cvt-i2f   (:x 4.0  1.0  1 "FP"    :scaled))
     (:mov-f2i   (:x 4.0  1.0  1 "FP"    :scaled))
     (:valu      (:x 3.0  1.0  1 "NEON"  :amberlith))
     (:vmul      (:x 3.0  1.19 1 "NEON"  :scaled))
     (:vmul64    (:x 4.0  1.5  1 "NEON"  :scaled))
     (:vshuf     (:x 6.0  2.0  1 "NEON"  :amberlith))
     (:vperm     (:x 6.0  2.0  1 "NEON"  :amberlith))
     (:vload     (:x 3.0  1.0  1 "LDST"  :amberlith))
     (:vstore    (:x 1.0  1.0  1 "LDST"  :amberlith))
     (:vextract  (:x 3.0  1.0  1 "NEON"  :scaled))
     (:vinsert   (:x 3.0  1.0  1 "NEON"  :scaled))
     (:vbitcnt   (:x 3.0  1.0  1 "NEON"  :scaled))
     (:crc       (:x 2.0  1.0  1 "CRC"   :scaled))
     (:clmul     (:x 3.0  1.0  1 "NEON"  :scaled)))
   '((:valu :vshift :vwiden :vhadd :vcvt)))

  (register-a64-cost
   'a64-oryon-perf :cycle
   "Qualcomm Oryon Performance (SM8750 perf cluster, 6x @ 3.533 GHz, wide OoO, Amberlith real-silicon calibrated)"
   '(:soc "SM8750" :platform "sun" :cluster :perf
     :cores 6 :clock-mhz 3533 :in-order nil :cntfrq-hz 19200000
     :features ("a64" "neon" "fp" "lse" "crc" "dotprod" "rdm")
     :alu-lat-ps 366 :alu-tput-ps 103 :bitfield-lat-ps 365 :mul-lat-ps 1156
     :udiv-lat-ps 3737 :sdiv-lat-ps 3717 :branch-mispredict-ps 4880
     :neon-add-lat-ps 743 :neon-fmla-lat-ps 1480 :neon-fmla-tput-ps 373
     :neon-tbl-lat-ps 755 :neon-l1-bw-mbps 57327 :cas-lat-ps 12031
     :l1-hit-ps 1119 :l2-256k-ps 7048 :l2-512k-ps 7797 :llc-2m-ns 8 :ram-miss-ns 109
     :ram-read-mbps 38861 :ram-write-mbps 28373 :ram-copy-mbps 43122
     :intra-cluster-bounce-ns 48 :cross-cluster-bounce-ns 128
     :cntvct-read-ps 1446 :clock-gettime-ns 24
     :rates (((:cpu :read :lpddr) 25733) ((:cpu :write :lpddr) 35245) ((:cpu :copy :lpddr) 23190)))
   '((:alu       (:x 1.3  0.36 1 "ALU"   :amberlith))
     (:shift     (:x 1.3  0.36 1 "ALU"   :amberlith))
     (:bitmanip  (:x 1.3  0.36 1 "ALU"   :amberlith))
     (:mul       (:x 4.1  0.50 1 "MAC"   :amberlith))
     (:div32     (:x 13.1 13.1 1 "DIV"   :amberlith))
     (:div64     (:x 13.2 13.2 1 "DIV"   :amberlith))
     (:branch    (:x 1.0  0.50 1 "BR"    :amberlith))
     (:load      (:x 4.0  0.50 1 "LDST"  :amberlith))
     (:store     (:x 1.0  0.50 1 "LDST"  :amberlith))
     (:atomic    (:x 42.5 21.0 1 "LDST"  :amberlith))
     (:fence     (:x 6.0  6.0  1 "SYS"   :scaled))
     (:pause     (:x 4.0  4.0  1 "SYS"   :scaled))
     (:timestamp (:x 5.1  5.1  1 "SYS"   :amberlith))
     (:timedwait (:x 1000 1000 1 "SYS"   :scaled))
     (:fadd      (:x 2.6  0.50 1 "FP"    :scaled))
     (:fmul      (:x 3.5  0.50 1 "FP"    :scaled))
     (:fma       (:x 5.2  1.32 1 "FP"    :amberlith))
     (:fdiv32    (:x 9.0  5.0  1 "FPDIV" :scaled))
     (:fdiv64    (:x 14.0 8.0  1 "FPDIV" :scaled))
     (:cvt-i2f   (:x 3.0  0.50 1 "FP"    :scaled))
     (:mov-f2i   (:x 2.0  0.50 1 "FP"    :scaled))
     (:valu      (:x 2.6  0.33 1 "NEON"  :amberlith))
     (:vmul      (:x 4.0  0.50 1 "NEON"  :scaled))
     (:vshuf     (:x 2.7  0.50 1 "NEON"  :amberlith))
     (:vperm     (:x 2.7  0.50 1 "NEON"  :amberlith))
     (:vload     (:x 4.0  0.50 1 "LDST"  :amberlith))
     (:vstore    (:x 1.0  0.50 1 "LDST"  :amberlith))
     (:vwiden    (:x 2.6  0.50 1 "NEON"  :scaled))
     (:vhadd     (:x 2.6  0.50 1 "NEON"  :scaled))
     (:vcvt      (:x 3.0  0.50 1 "NEON"  :scaled))
     (:vbitcnt   (:x 2.6  0.50 1 "NEON"  :scaled))
     (:crc       (:x 2.0  0.50 1 "CRC"   :scaled))
     (:clmul     (:x 3.0  0.50 1 "NEON"  :scaled)))
   '((:valu :vshift) (:vmul :vmul64)))

  (register-a64-cost
   'a64-oryon-prime :cycle
   "Qualcomm Oryon Prime (SM8750 prime cluster, 2x @ 4.320 GHz, wide OoO, 12 MiB L2, Amberlith real-silicon calibrated)"
   '(:soc "SM8750" :platform "sun" :cluster :prime
     :cores 2 :clock-mhz 4320 :in-order nil :cntfrq-hz 19200000
     :features ("a64" "neon" "fp" "lse" "crc" "dotprod" "rdm")
     :alu-lat-ps 245 :alu-tput-ps 48 :bitfield-lat-ps 245 :mul-lat-ps 733
     :udiv-lat-ps 2446 :sdiv-lat-ps 2445 :branch-mispredict-ps 3487
     :neon-add-lat-ps 489 :neon-fmla-lat-ps 978 :neon-fmla-tput-ps 244
     :neon-tbl-lat-ps 489 :neon-l1-bw-mbps 253241 :cas-lat-ps 7828
     :l1-hit-ps 734 :l2-256k-ps 785 :l2-512k-ps 786 :llc-2m-ns 5 :ram-miss-ns 85
     :ram-read-mbps 56453 :ram-write-mbps 46083 :ram-copy-mbps 68918
     :intra-cluster-bounce-ns 30 :cross-cluster-bounce-ns 128
     :cntvct-read-ps 1446 :clock-gettime-ns 24
     :storage-seq-write-mbps 1401 :storage-rand-read-4k-ns 432
     :ipc-futex-ns 12463 :ipc-pipe-ns 12923 :ipc-epoll-ns 14183 :mmap-fault-4k-ns 1617
     :rates (((:cpu :read :lpddr) 17714) ((:cpu :write :lpddr) 21700) ((:cpu :copy :lpddr) 14510)
             ((:storage :seq-write) 713917)))
   '((:alu       (:x 1.06 0.21 1 "ALU"   :amberlith))
     (:shift     (:x 1.06 0.21 1 "ALU"   :amberlith))
     (:bitmanip  (:x 1.06 0.21 1 "ALU"   :amberlith))
     (:mul       (:x 3.17 0.33 1 "MAC"   :amberlith))
     (:div32     (:x 10.6 10.6 1 "DIV"   :amberlith))
     (:div64     (:x 10.6 10.6 1 "DIV"   :amberlith))
     (:branch    (:x 1.0  0.33 1 "BR"    :amberlith))
     (:load      (:x 3.17 0.33 1 "LDST"  :amberlith))
     (:store     (:x 1.0  0.33 1 "LDST"  :amberlith))
     (:atomic    (:x 33.8 16.0 1 "LDST"  :amberlith))
     (:fence     (:x 5.0  5.0  1 "SYS"   :scaled))
     (:pause     (:x 4.0  4.0  1 "SYS"   :scaled))
     (:timestamp (:x 6.2  6.2  1 "SYS"   :amberlith))
     (:timedwait (:x 1000 1000 1 "SYS"   :scaled))
     (:fadd      (:x 2.11 0.33 1 "FP"    :scaled))
     (:fmul      (:x 3.0  0.33 1 "FP"    :scaled))
     (:fma       (:x 4.22 1.05 1 "FP"    :amberlith))
     (:fdiv32    (:x 8.0  4.0  1 "FPDIV" :scaled))
     (:fdiv64    (:x 12.0 6.0  1 "FPDIV" :scaled))
     (:cvt-i2f   (:x 2.5  0.33 1 "FP"    :scaled))
     (:mov-f2i   (:x 2.0  0.33 1 "FP"    :scaled))
     (:valu      (:x 2.11 0.25 1 "NEON"  :amberlith))
     (:vmul      (:x 3.5  0.33 1 "NEON"  :scaled))
     (:vshuf     (:x 2.11 0.25 1 "NEON"  :amberlith))
     (:vperm     (:x 2.11 0.25 1 "NEON"  :amberlith))
     (:vload     (:x 3.17 0.33 1 "LDST"  :amberlith))
     (:vstore    (:x 1.0  0.33 1 "LDST"  :amberlith))
     (:vcvt      (:x 2.5  0.33 1 "NEON"  :scaled))
     (:crc       (:x 2.0  0.33 1 "CRC"   :scaled))
     (:clmul     (:x 2.5  0.33 1 "NEON"  :scaled)))
   '((:valu :vshift :vwiden :vhadd) (:vmul :vmul64))))

;; core's kinds as A64's classes. An instruction that writes or stores a SIMD/FP register (VREG, as the bodies'
;; SET-V writes it, src/isa/arm/a64/state.lisp) runs on the NEON unit: its integer kinds are the vector classes
;; (lanes of 8 bits at the least, 128 bits a register, [ARMARM] C7); its float kinds stay the scalar classes,
;; which the models price for the FP and NEON units alike (no A64 model has a vector float class)
(defcostkinds :a64
  :widths ((:x 128 "neon"))
  :vector-files (vreg)
  :rows ((:alu :valu 8) (:setcc :vcmp 8) (:shift :vshift 8) (:mul :vmul 8) (:mulh :vmul 8)
         (:bitcnt :vbitcnt 8) (:load :vload 8) (:store :vstore 8)
         (:cvt-f2i :vcvt 32) (:cvt-i2f :vcvt 32) (:fcvt :vcvt 32)))

(defun a64-insn-cost (insn &optional (model 'generic-cpu))
  "-> the cost-entry of A64 instruction INSN (an insn-info or its name) under
   MODEL, a model of kinds (GENERIC-CPU or a calibrated A64 model such as
   A64-A53, A64-A73, A64-ORYON-PERF, or A64-ORYON-PRIME), and the kind it is
   priced as; nil when INSN has no semantics"
  (derive-insn-cost insn model :isa 'a64))

(defun a64-insn-cost-units (insn &optional (model 'generic-cpu))
  "INSN's price as the matcher sums it (COST-UNITS); nil without semantics"
  (derive-insn-cost-units insn model :isa 'a64))
