;;;; cost.lisp - AArch32 instruction cost pricing and GCC-derived ARM CPU cost models.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Full GCC ARM AArch32 -mcpu= catalog (ARM7..ARM11, XScale, Faraday, PJ4,
;;;; Cortex-M0..M85, Cortex-R4..R52+, Cortex-A5..A76, Krait) derived from GCC
;;;; gcc/config/arm/arm-cpus.in, arm.cc, arm-tables.opt, cortex-m7.md,
;;;; cortex-r4.md, cortex-a5.md, cortex-a7.md, cortex-a8.md, cortex-a9.md,
;;;; cortex-a15.md, cortex-a17.md, cortex-a53.md and cortex-a57.md
;;;; [GCC16] *(unverified)*. A32-INSN-COST keeps GENERIC-CPU as default
;;;; (derived via DERIVE-INSN-COST / DERIVE-BODY-COST) so existing A32 golden
;;;; outputs stay stable; (ARCH-COST-MODEL :a32) -> A32-GCC.
;;;; Fetch widths *(unverified)*: Cortex-A8/A9 64 bits/cycle, ARM9E 32 bits.

(in-package :isa.a32)

(defarchcost a32-gcc :isa :a32
  :doc "Generic ARMv7-A / Cortex-A superscalar AArch32 core derived from GCC gcc/config/arm/arm.cc, cortex-a7.md and cortex-a15.md [GCC16] *(unverified)*"
  :props (:source :gcc :priority :gcc :gcc-fallback t
          :gcc-backend "arm" :gcc-tune "generic-armv7-a/cortex-a15"
          :issue-width 3 :in-order nil :load-use-latency 4 :mispredict 15
          :l1i-line 64 :l1d-line 64 :gpr-regs 16 :vector-regs 16
          :features ("a32" "thumb2" "idiv" "vfpv4" "neon"))
  :rows
  (((:alu :shift :select :setcc :carry :bitcnt :bitmanip) 1 0.5 "ALU0 ALU1")
   (:bitdeposit 2 1.0 "ALU0 ALU1") (:mul 3 1.0 "MUL") (:mulh 4 1.0 "MUL")
   (:div32 12 10.0 "DIV") (:div64 24 20.0 2 "DIV")
   (:branch 1 1.0 "BR") (:load 4 1.0 "LS") (:store 1 1.0 "LS") (:atomic 16 12.0 3 "LS")
   (:fence 12 12.0 "SYS") (:pause 8 8.0 "SYS") (:timestamp 20 20.0 "SYS")
   (:crc 2 1.0 "CRC") (:libm 20 14.0 16 "VFP0")
   ((:fadd :fminmax) 4 0.5 "VFP0 VFP1") (:fmul 5 0.5 "VFP0 VFP1") (:fma 8 1.0 "VFP0 VFP1")
   ((:fdiv32 :fsqrt32) 14 8.0 "FPDIV") ((:fdiv64 :fsqrt64) 23 15.0 "FPDIV")
   ((:frcp :fround :fcmp :fcvt :mov-f2i :mov-i2f) 4 1.0 "VFP0")
   ((:cvt-i2f :cvt-f2i) 5 1.0 "VFP0")
   ;; Advanced SIMD (NEON, 128-bit Q / 64-bit D registers)
   ((:valu :vcmp :vblend :vselect) 3 0.5 "NEON0 NEON1")
   ((:vshift :vwiden :vbitcnt) 3 1.0 "NEON0") ((:vmul :vmul32 :vcvt) 5 1.0 "NEON0")
   (:vmul64 6 2.0 "NEON0") ((:vhadd :clmul :crypto) 4 1.0 "NEON0")
   (:vshuf 3 1.0 "NEON1") ((:vperm :vextract :vinsert) 4 1.0 "NEON1")
   (:vload 4 1.0 "LS") (:vstore 1 1.0 "LS")))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun a32-merge-props (base extra)
    (let ((out (copy-list base)))
      (loop for (k v) on extra by #'cddr do (setf (getf out k) v))
      out))

  (defun a32-expand-rows (rows)
    (loop for r in rows
          append (if (consp (car r))
                     (mapcar (lambda (k) (cons k (cdr r))) (car r))
                     (list r))))

  (defun a32-merge-rows (base extra)
    (let* ((eb (a32-expand-rows base))
           (ee (a32-expand-rows extra))
           (ov (mapcar #'car ee)))
      (append (remove-if (lambda (r) (member (car r) ov :test #'eq)) eb) ee)))

  (defparameter *a32-gcc-bases*
    '(;; Classic single-issue ARM (ARM7, ARM9, ARM10, ARM11, XScale, Faraday, PJ4)
      (arm-classic
       (:issue-width 1 :in-order t :load-use-latency 3 :mispredict 4 :fetch-bytes 4
        :l1i-line 32 :l1d-line 32 :gpr-regs 16 :vector-regs 0)
       (((:alu :shift :select :setcc :carry :bitcnt :bitmanip) 1 1.0 "ALU")
        (:bitdeposit 2 2.0 2 "ALU") (:mul 3 2.0 "MUL") (:mulh 4 3.0 "MUL")
        (:div32 36 36.0 "LIBGCC") (:div64 90 90.0 "LIBGCC")
        (:branch 3 3.0 "BR") (:load 3 1.0 "LS") (:store 1 1.0 "LS") (:atomic 16 16.0 2 "LS")
        (:fence 8 8.0 "SYS") (:pause 4 4.0 "SYS") (:timestamp 16 16.0 "SYS")
        (:crc 8 8.0 4 "ALU") (:libm 40 32.0 16 "VFP")
        ((:fadd :fmul :fminmax :fround :fcmp :fcvt :cvt-i2f :cvt-f2i :mov-f2i :mov-i2f :frcp) 8 2.0 "VFP")
        (:fma 12 4.0 "VFP") ((:fdiv32 :fsqrt32) 19 18.0 "VFP") ((:fdiv64 :fsqrt64) 33 32.0 "VFP")))
      ;; Cortex-M microcontrollers (Thumb-only, M0..M85)
      (arm-cortex-m
       (:issue-width 1 :in-order t :load-use-latency 2 :mispredict 3 :fetch-bytes 4
        :l1i-line 32 :l1d-line 32 :gpr-regs 16 :vector-regs 0)
       (((:alu :shift :select :setcc :carry :bitcnt :bitmanip :bitdeposit) 1 1.0 "ALU")
        (:mul 1 1.0 "MUL") (:mulh 2 2.0 "MUL")
        (:div32 7 7.0 "DIV") (:div64 48 48.0 "LIBGCC")
        (:branch 2 2.0 "BR") (:load 2 1.0 "LS") (:store 1 1.0 "LS") (:atomic 8 8.0 "LS")
        (:fence 4 4.0 "SYS") (:pause 2 2.0 "SYS") (:timestamp 4 4.0 "SYS")
        (:crc 6 6.0 4 "ALU") (:libm 36 28.0 16 "FPU")
        ((:fadd :fmul :fminmax :fround :fcmp :fcvt :cvt-i2f :cvt-f2i :mov-f2i :mov-i2f :frcp) 3 1.0 "FPU")
        (:fma 3 1.0 "FPU") ((:fdiv32 :fsqrt32) 14 14.0 "FPU") ((:fdiv64 :fsqrt64) 28 28.0 "FPU")))
      ;; Cortex-R real-time cores (R4, R5, R7, R8, R52, R52+)
      (arm-cortex-r
       (:issue-width 2 :in-order t :load-use-latency 3 :mispredict 7 :fetch-bytes 8
        :l1i-line 32 :l1d-line 32 :gpr-regs 16 :vector-regs 16)
       (((:alu :shift :select :setcc :carry :bitcnt :bitmanip) 1 0.5 "ALU0 ALU1")
        (:bitdeposit 2 1.0 "ALU0") (:mul 3 1.0 "MUL") (:mulh 4 1.0 "MUL")
        (:div32 10 10.0 "DIV") (:div64 36 36.0 2 "DIV")
        (:branch 1 1.0 "BR") (:load 3 1.0 "LS") (:store 1 1.0 "LS") (:atomic 12 10.0 2 "LS")
        (:fence 10 10.0 "SYS") (:pause 6 6.0 "SYS") (:timestamp 12 12.0 "SYS")
        (:crc 4 2.0 "ALU0") (:libm 24 18.0 16 "VFP")
        ((:fadd :fmul :fminmax :fround :fcmp :fcvt :cvt-i2f :cvt-f2i :mov-f2i :mov-i2f :frcp) 4 1.0 "VFP")
        (:fma 7 1.0 "VFP") ((:fdiv32 :fsqrt32) 14 14.0 "VFP") ((:fdiv64 :fsqrt64) 28 28.0 "VFP")))
      ;; Cortex-A in-order (A5, A7, A8, A32, A35, A53, A55)
      (arm-a-ino
       (:issue-width 2 :in-order t :load-use-latency 3 :mispredict 8 :fetch-bytes 8
        :l1i-line 64 :l1d-line 64 :gpr-regs 16 :vector-regs 16)
       (((:alu :shift :select :setcc :carry :bitcnt :bitmanip) 1 0.5 "ALU0 ALU1")
        (:bitdeposit 2 1.0 "ALU0") (:mul 4 1.0 "MUL") (:mulh 5 2.0 "MUL")
        (:div32 12 12.0 "DIV") (:div64 24 24.0 2 "DIV")
        (:branch 1 1.0 "BR") (:load 3 1.0 "LS") (:store 1 1.0 "LS") (:atomic 16 14.0 2 "LS")
        (:fence 10 10.0 "SYS") (:pause 8 8.0 "SYS") (:timestamp 20 20.0 "SYS")
        (:crc 3 1.0 "CRC") (:libm 24 18.0 16 "VFP")
        ((:fadd :fmul :fminmax :fround :fcmp :fcvt :cvt-i2f :cvt-f2i :mov-f2i :mov-i2f :frcp) 4 1.0 "VFP")
        (:fma 6 1.0 "VFP") ((:fdiv32 :fsqrt32) 16 15.0 "FPDIV") ((:fdiv64 :fsqrt64) 29 28.0 "FPDIV")
        ((:valu :vcmp :vshift :vblend :vselect :vshuf :vperm :vextract :vinsert :vwiden :vbitcnt) 3 1.0 "NEON")
        ((:vmul :vmul32 :vhadd :vcvt :clmul :crypto) 4 1.0 "NEON") (:vmul64 5 2.0 "NEON")
        (:vload 3 1.0 "LS") (:vstore 1 1.0 "LS")))
      ;; Cortex-A out-of-order (A9, A12, A15, A17, A57, A72, A73, A75, A76, Krait)
      (arm-a-ooo
       (:issue-width 3 :in-order nil :load-use-latency 4 :mispredict 14 :fetch-bytes 8
        :l1i-line 64 :l1d-line 64 :gpr-regs 16 :vector-regs 16)
       (((:alu :shift :select :setcc :carry :bitcnt :bitmanip) 1 0.5 "ALU0 ALU1")
        (:bitdeposit 2 1.0 "ALU0 ALU1") (:mul 3 1.0 "MUL") (:mulh 4 1.0 "MUL")
        (:div32 12 10.0 "DIV") (:div64 24 20.0 2 "DIV")
        (:branch 1 1.0 "BR") (:load 4 1.0 "LS") (:store 1 1.0 "LS") (:atomic 16 12.0 3 "LS")
        (:fence 12 12.0 "SYS") (:pause 8 8.0 "SYS") (:timestamp 20 20.0 "SYS")
        (:crc 2 1.0 "CRC") (:libm 20 14.0 16 "VFP0")
        ((:fadd :fminmax) 4 0.5 "VFP0 VFP1") (:fmul 5 0.5 "VFP0 VFP1") (:fma 7 0.5 "VFP0 VFP1")
        ((:fdiv32 :fsqrt32) 13 8.0 "FPDIV") ((:fdiv64 :fsqrt64) 22 14.0 "FPDIV")
        ((:frcp :fround :fcmp :fcvt :mov-f2i :mov-i2f) 4 1.0 "VFP0")
        ((:cvt-i2f :cvt-f2i) 5 1.0 "VFP0")
        ((:valu :vcmp :vblend :vselect) 3 0.5 "NEON0 NEON1")
        ((:vshift :vwiden :vbitcnt :vshuf) 3 1.0 "NEON0") ((:vmul :vmul32 :vcvt) 5 1.0 "NEON0")
        (:vmul64 6 2.0 "NEON0") ((:vhadd :clmul :crypto :vperm :vextract :vinsert) 4 1.0 "NEON0")
        (:vload 4 1.0 "LS") (:vstore 1 1.0 "LS"))))))

(defmacro def-a32-gcc-models (&body specs)
  "Register ARM AArch32 GCC -mcpu= fallback cost models from family baselines with delta overrides."
  `(progn
     ,@(loop for (name base cpu doc extra-props extra-rows) in specs
             for b = (or (assoc base *a32-gcc-bases*)
                         (error "unknown A32 GCC baseline ~S for ~S" base name))
             for props = (a32-merge-props
                          (second b)
                          (list* :source :gcc :priority :gcc :gcc-fallback t
                                 :gcc-backend "arm" :gcc-tune cpu extra-props))
             for rows = (a32-merge-rows (third b) extra-rows)
             collect `(defarchcost ,name :isa :a32 :default nil
                        :doc ,doc :props ,props :rows ,rows))))

(def-a32-gcc-models
  ;; Classic ARM7 / ARM9 / ARM10 / ARM11 / XScale / Faraday / Marvell PJ4
  (a32-arm7tdmi-gcc arm-classic "arm7tdmi"
   "ARM7TDMI 3-stage ARMv4T core (GCC -mcpu=arm7tdmi) [GCC16] *(unverified)*"
   (:gcc-arch "armv4t" :load-use-latency 3 :mispredict 3 :features ("a32" "thumb"))
   ((:mul 4 4.0 "MUL") (:mulh 5 5.0 "MUL")))
  (a32-arm9tdmi-gcc arm-classic "arm9tdmi"
   "ARM9TDMI 5-stage ARMv4T core (GCC -mcpu=arm9tdmi) [GCC16] *(unverified)*"
   (:gcc-arch "armv4t" :load-use-latency 2 :features ("a32" "thumb"))
   ((:load 2 1.0 "LS") (:mul 3 3.0 "MUL")))
  (a32-arm926ej-s-gcc arm-classic "arm926ej-s"
   "ARM926EJ-S 5-stage ARMv5TEJ core (GCC -mcpu=arm926ej-s) [GCC16] *(unverified)*"
   (:gcc-arch "armv5tej" :load-use-latency 2 :features ("a32" "thumb" "dsp"))
   ((:load 2 1.0 "LS") (:mul 2 1.0 "MUL") (:mulh 3 2.0 "MUL")))
  (a32-arm946e-s-gcc arm-classic "arm946e-s"
   "ARM946E-S 5-stage ARMv5TE core with TCM (GCC -mcpu=arm946e-s) [GCC16] *(unverified)*"
   (:gcc-arch "armv5te" :load-use-latency 2 :features ("a32" "thumb" "dsp"))
   ((:load 2 1.0 "LS") (:mul 2 1.0 "MUL") (:mulh 3 2.0 "MUL")))
  (a32-arm1020e-gcc arm-classic "arm1020e"
   "ARM1020E 6-stage ARMv5TE core with VFPv2 (GCC -mcpu=arm1020e) [GCC16] *(unverified)*"
   (:gcc-arch "armv5te" :features ("a32" "thumb" "dsp" "vfpv2"))
   ((:mul 2 1.0 "MUL") (:load 3 1.0 "LS")))
  (a32-arm1136jf-s-gcc arm-classic "arm1136jf-s"
   "ARM1136JF-S 8-stage ARMv6 core with VFPv2 (GCC -mcpu=arm1136jf-s) [GCC16] *(unverified)*"
   (:gcc-arch "armv6j" :mispredict 6 :features ("a32" "thumb" "dsp" "vfpv2"))
   ((:mul 3 1.0 "MUL") (:load 3 1.0 "LS")))
  (a32-arm1176jzf-s-gcc arm-classic "arm1176jzf-s"
   "ARM1176JZF-S 8-stage ARMv6KZ core with TrustZone and VFPv2 (GCC -mcpu=arm1176jzf-s) [GCC16] *(unverified)*"
   (:gcc-arch "armv6kz" :mispredict 6 :features ("a32" "thumb" "dsp" "vfpv2"))
   ((:mul 3 1.0 "MUL") (:load 3 1.0 "LS")))
  (a32-mpcore-gcc arm-classic "mpcore"
   "ARM11 MPCore 8-stage ARMv6K SMP core with VFPv2 (GCC -mcpu=mpcore) [GCC16] *(unverified)*"
   (:gcc-arch "armv6k" :mispredict 6 :features ("a32" "thumb" "dsp" "vfpv2"))
   ((:mul 3 1.0 "MUL") (:load 3 1.0 "LS")))
  (a32-xscale-gcc arm-classic "xscale"
   "Intel XScale 7-stage ARMv5TE superpipelined core (GCC -mcpu=xscale) [GCC16] *(unverified)*"
   (:gcc-arch "armv5te" :load-use-latency 3 :mispredict 5 :features ("a32" "thumb" "dsp"))
   ((:mul 2 1.0 "MAC") (:load 3 1.0 "LS")))
  (a32-fa526-gcc arm-classic "fa526"
   "Faraday FA526 6-stage ARMv4 core (GCC -mcpu=fa526) [GCC16] *(unverified)*"
   (:gcc-arch "armv4" :features ("a32"))
   ((:mul 3 2.0 "MUL")))
  (a32-fa626-gcc arm-classic "fa626"
   "Faraday FA626 8-stage ARMv4 core (GCC -mcpu=fa626) [GCC16] *(unverified)*"
   (:gcc-arch "armv4" :mispredict 6 :features ("a32"))
   ((:mul 3 2.0 "MUL")))
  (a32-marvell-pj4-gcc arm-a-ino "marvell-pj4"
   "Marvell PJ4 dual-issue ARMv7-A core with iWMMXt/VFPv3 (GCC -mcpu=marvell-pj4) [GCC16] *(unverified)*"
   (:gcc-arch "armv7-a" :features ("a32" "thumb2" "vfpv3"))
   ((:mul 3 1.0 "MUL") (:load 3 1.0 "LS")))
  ;; Cortex-M microcontroller family (M0..M85)
  (a32-cortex-m0-gcc arm-cortex-m "cortex-m0"
   "ARM Cortex-M0 3-stage ARMv6-M microcontroller (GCC -mcpu=cortex-m0) [GCC16] *(unverified)*"
   (:gcc-arch "armv6-m" :features ("thumb"))
   ((:mul 1 1.0 "MUL") (:div32 36 36.0 "LIBGCC")))
  (a32-cortex-m0plus-gcc arm-cortex-m "cortex-m0plus"
   "ARM Cortex-M0+ 2-stage ARMv6-M microcontroller (GCC -mcpu=cortex-m0plus) [GCC16] *(unverified)*"
   (:gcc-arch "armv6-m" :mispredict 2 :features ("thumb"))
   ((:mul 1 1.0 "MUL") (:div32 36 36.0 "LIBGCC")))
  (a32-cortex-m1-gcc arm-cortex-m "cortex-m1"
   "ARM Cortex-M1 FPGA ARMv6-M microcontroller (GCC -mcpu=cortex-m1) [GCC16] *(unverified)*"
   (:gcc-arch "armv6-m" :features ("thumb"))
   ((:mul 3 3.0 "MUL") (:div32 36 36.0 "LIBGCC")))
  (a32-cortex-m3-gcc arm-cortex-m "cortex-m3"
   "ARM Cortex-M3 3-stage ARMv7-M microcontroller with HW divide (GCC -mcpu=cortex-m3) [GCC16] *(unverified)*"
   (:gcc-arch "armv7-m" :features ("thumb2" "idiv"))
   nil)
  (a32-cortex-m4-gcc arm-cortex-m "cortex-m4"
   "ARM Cortex-M4 ARMv7E-M DSP+FPv4-SP microcontroller (GCC -mcpu=cortex-m4) [GCC16] *(unverified)*"
   (:gcc-arch "armv7e-m" :features ("thumb2" "idiv" "dsp" "fpv4-sp"))
   nil)
  (a32-cortex-m7-gcc arm-cortex-m "cortex-m7"
   "ARM Cortex-M7 6-stage dual-issue ARMv7E-M microcontroller with FPv5 (GCC -mcpu=cortex-m7) [GCC16] *(unverified)*"
   (:gcc-arch "armv7e-m" :issue-width 2 :mispredict 5 :features ("thumb2" "idiv" "dsp" "fpv5"))
   (((:alu :shift :select :setcc :carry :bitcnt :bitmanip) 1 0.5 "ALU0 ALU1")
    (:mul 2 1.0 "MAC") (:div32 6 6.0 "DIV") (:fdiv64 26 26.0 "FPU")))
  (a32-cortex-m23-gcc arm-cortex-m "cortex-m23"
   "ARM Cortex-M23 2-stage ARMv8-M Baseline microcontroller (GCC -mcpu=cortex-m23) [GCC16] *(unverified)*"
   (:gcc-arch "armv8-m.base" :mispredict 2 :features ("thumb" "idiv"))
   ((:div32 17 17.0 "DIV")))
  (a32-cortex-m33-gcc arm-cortex-m "cortex-m33"
   "ARM Cortex-M33 3-stage ARMv8-M Mainline DSP+FP microcontroller (GCC -mcpu=cortex-m33) [GCC16] *(unverified)*"
   (:gcc-arch "armv8-m.main" :features ("thumb2" "idiv" "dsp" "fpv5"))
   ((:div32 7 7.0 "DIV")))
  (a32-cortex-m55-gcc arm-cortex-m "cortex-m55"
   "ARM Cortex-M55 4-stage ARMv8.1-M Helium MVE microcontroller (GCC -mcpu=cortex-m55) [GCC16] *(unverified)*"
   (:gcc-arch "armv8.1-m.main" :issue-width 2 :vector-regs 8 :features ("thumb2" "idiv" "dsp" "fpv5" "mve"))
   (((:alu :shift :select :setcc :carry :bitcnt :bitmanip) 1 0.5 "ALU0 ALU1")
    ((:valu :vcmp :vshift :vblend :vselect) 2 1.0 "MVE") ((:vmul :vmul32) 3 1.0 "MVE")
    (:vload 2 1.0 "LS") (:vstore 1 1.0 "LS")))
  (a32-cortex-m85-gcc arm-cortex-m "cortex-m85"
   "ARM Cortex-M85 7-stage dual-issue ARMv8.1-M Helium MVE+PACBTI core (GCC -mcpu=cortex-m85) [GCC16] *(unverified)*"
   (:gcc-arch "armv8.1-m.main" :issue-width 2 :mispredict 5 :vector-regs 8
    :features ("thumb2" "idiv" "dsp" "fpv5" "mve" "pacbti"))
   (((:alu :shift :select :setcc :carry :bitcnt :bitmanip) 1 0.5 "ALU0 ALU1")
    ((:valu :vcmp :vshift :vblend :vselect) 2 1.0 "MVE") ((:vmul :vmul32) 3 1.0 "MVE")
    (:vload 2 1.0 "LS") (:vstore 1 1.0 "LS")))
  ;; Cortex-R real-time family (R4, R5, R7, R8, R52, R52+)
  (a32-cortex-r4-gcc arm-cortex-r "cortex-r4"
   "ARM Cortex-R4 8-stage dual-issue ARMv7-R core (GCC -mcpu=cortex-r4) [GCC16] *(unverified)*"
   (:gcc-arch "armv7-r" :features ("a32" "thumb2" "idiv" "vfpv3-d16"))
   nil)
  (a32-cortex-r5-gcc arm-cortex-r "cortex-r5"
   "ARM Cortex-R5 8-stage dual-issue ARMv7-R core with lock-step/VFPv3 (GCC -mcpu=cortex-r5) [GCC16] *(unverified)*"
   (:gcc-arch "armv7-r" :features ("a32" "thumb2" "idiv" "vfpv3-d16"))
   nil)
  (a32-cortex-r7-gcc arm-cortex-r "cortex-r7"
   "ARM Cortex-R7 11-stage OoO ARMv7-R core with VFPv3 (GCC -mcpu=cortex-r7) [GCC16] *(unverified)*"
   (:gcc-arch "armv7-r" :in-order nil :mispredict 10 :features ("a32" "thumb2" "idiv" "vfpv3-d16"))
   ((:div32 9 9.0 "DIV")))
  (a32-cortex-r8-gcc arm-cortex-r "cortex-r8"
   "ARM Cortex-R8 11-stage OoO ARMv7-R core (GCC -mcpu=cortex-r8) [GCC16] *(unverified)*"
   (:gcc-arch "armv7-r" :in-order nil :mispredict 10 :features ("a32" "thumb2" "idiv" "vfpv3-d16"))
   ((:div32 9 9.0 "DIV")))
  (a32-cortex-r52-gcc arm-cortex-r "cortex-r52"
   "ARM Cortex-R52 8-stage dual-issue ARMv8-R real-time core (GCC -mcpu=cortex-r52) [GCC16] *(unverified)*"
   (:gcc-arch "armv8-r" :features ("a32" "thumb2" "idiv" "vfpv4" "neon" "crc"))
   ((:crc 2 1.0 "CRC")))
  (a32-cortex-r52plus-gcc arm-cortex-r "cortex-r52plus"
   "ARM Cortex-R52+ 8-stage dual-issue ARMv8-R real-time core (GCC -mcpu=cortex-r52plus) [GCC16] *(unverified)*"
   (:gcc-arch "armv8-r" :features ("a32" "thumb2" "idiv" "vfpv4" "neon" "crc"))
   ((:crc 2 1.0 "CRC")))
  ;; Cortex-A & Qualcomm Krait (32-bit / AArch32 execution state)
  (a32-cortex-a5-gcc arm-a-ino "cortex-a5"
   "ARM Cortex-A5 8-stage single-issue ARMv7-A core (GCC -mcpu=cortex-a5) [GCC16] *(unverified)*"
   (:gcc-arch "armv7-a" :issue-width 1 :fetch-bytes 4 :features ("a32" "thumb2" "vfpv4" "neon"))
   (((:alu :shift :select :setcc :carry :bitcnt :bitmanip) 1 1.0 "ALU") (:div32 36 36.0 "LIBGCC")))
  (a32-cortex-a7-gcc arm-a-ino "cortex-a7"
   "ARM Cortex-A7 8-stage dual-issue in-order ARMv7-A core (GCC -mcpu=cortex-a7) [GCC16] *(unverified)*"
   (:gcc-arch "armv7-a" :features ("a32" "thumb2" "idiv" "vfpv4" "neon"))
   nil)
  (a32-cortex-a8-gcc arm-a-ino "cortex-a8"
   "ARM Cortex-A8 13-stage dual-issue in-order ARMv7-A core (GCC -mcpu=cortex-a8) [GCC16] *(unverified)*"
   (:gcc-arch "armv7-a" :mispredict 13 :features ("a32" "thumb2" "vfpv3" "neon"))
   ((:div32 36 36.0 "LIBGCC") (:fadd 9 9.0 "VFPLite") (:fmul 9 9.0 "VFPLite")))
  (a32-cortex-a9-gcc arm-a-ooo "cortex-a9"
   "ARM Cortex-A9 dual-issue OoO ARMv7-A core (GCC -mcpu=cortex-a9) [GCC16] *(unverified)*"
   (:gcc-arch "armv7-a" :issue-width 2 :load-use-latency 3 :mispredict 10 :features ("a32" "thumb2" "vfpv3" "neon"))
   ((:load 3 1.0 "LS") (:div32 36 36.0 "LIBGCC") (:fadd 4 1.0 "VFP") (:fmul 5 1.0 "VFP")))
  (a32-cortex-a12-gcc arm-a-ooo "cortex-a12"
   "ARM Cortex-A12 dual-issue OoO ARMv7-A core (GCC -mcpu=cortex-a12) [GCC16] *(unverified)*"
   (:gcc-arch "armv7-a" :issue-width 2 :mispredict 12 :features ("a32" "thumb2" "idiv" "vfpv4" "neon"))
   nil)
  (a32-cortex-a15-gcc arm-a-ooo "cortex-a15"
   "ARM Cortex-A15 3-wide OoO ARMv7-A core (GCC -mcpu=cortex-a15) [GCC16] *(unverified)*"
   (:gcc-arch "armv7-a" :issue-width 3 :mispredict 15 :features ("a32" "thumb2" "idiv" "vfpv4" "neon"))
   nil)
  (a32-cortex-a17-gcc arm-a-ooo "cortex-a17"
   "ARM Cortex-A17 dual-issue OoO ARMv7-A core (GCC -mcpu=cortex-a17) [GCC16] *(unverified)*"
   (:gcc-arch "armv7-a" :issue-width 2 :mispredict 12 :features ("a32" "thumb2" "idiv" "vfpv4" "neon"))
   nil)
  (a32-cortex-a32-gcc arm-a-ino "cortex-a32"
   "ARM Cortex-A32 8-stage dual-issue AArch32-only ARMv8-A core (GCC -mcpu=cortex-a32) [GCC16] *(unverified)*"
   (:gcc-arch "armv8-a" :features ("a32" "thumb2" "idiv" "vfpv4" "neon" "crc" "crypto"))
   nil)
  (a32-cortex-a35-gcc arm-a-ino "cortex-a35"
   "ARM Cortex-A35 8-stage in-order ARMv8-A AArch32 mode (GCC -mcpu=cortex-a35) [GCC16] *(unverified)*"
   (:gcc-arch "armv8-a" :features ("a32" "thumb2" "idiv" "vfpv4" "neon" "crc" "crypto"))
   nil)
  (a32-cortex-a53-gcc arm-a-ino "cortex-a53"
   "ARM Cortex-A53 8-stage dual-issue ARMv8-A AArch32 mode (GCC -mcpu=cortex-a53) [GCC16] *(unverified)*"
   (:gcc-arch "armv8-a" :features ("a32" "thumb2" "idiv" "vfpv4" "neon" "crc" "crypto"))
   nil)
  (a32-cortex-a55-gcc arm-a-ino "cortex-a55"
   "ARM Cortex-A55 8-stage dual-issue ARMv8.2-A AArch32 mode (GCC -mcpu=cortex-a55) [GCC16] *(unverified)*"
   (:gcc-arch "armv8.2-a" :features ("a32" "thumb2" "idiv" "vfpv4" "neon" "crc" "crypto" "dotprod"))
   ((:load 3 1.0 "LS") (:mul 3 1.0 "MUL") (:div32 10 10.0 "DIV")))
  (a32-cortex-a57-gcc arm-a-ooo "cortex-a57"
   "ARM Cortex-A57 3-wide OoO ARMv8-A AArch32 mode (GCC -mcpu=cortex-a57) [GCC16] *(unverified)*"
   (:gcc-arch "armv8-a" :issue-width 3 :mispredict 15 :features ("a32" "thumb2" "idiv" "vfpv4" "neon" "crc" "crypto"))
   nil)
  (a32-cortex-a72-gcc arm-a-ooo "cortex-a72"
   "ARM Cortex-A72 3-wide OoO ARMv8-A AArch32 mode (GCC -mcpu=cortex-a72) [GCC16] *(unverified)*"
   (:gcc-arch "armv8-a" :issue-width 3 :mispredict 15 :features ("a32" "thumb2" "idiv" "vfpv4" "neon" "crc" "crypto"))
   ((:div32 10 8.0 "DIV") (:fma 6 0.5 "VFP0 VFP1")))
  (a32-cortex-a73-gcc arm-a-ooo "cortex-a73"
   "ARM Cortex-A73 dual-issue OoO ARMv8-A AArch32 mode (GCC -mcpu=cortex-a73) [GCC16] *(unverified)*"
   (:gcc-arch "armv8-a" :issue-width 2 :mispredict 13 :features ("a32" "thumb2" "idiv" "vfpv4" "neon" "crc" "crypto"))
   ((:load 3 1.0 "LS") (:div32 11 9.0 "DIV")))
  (a32-cortex-a75-gcc arm-a-ooo "cortex-a75"
   "ARM Cortex-A75 3-wide OoO ARMv8.2-A AArch32 mode (GCC -mcpu=cortex-a75) [GCC16] *(unverified)*"
   (:gcc-arch "armv8.2-a" :issue-width 3 :mispredict 12 :features ("a32" "thumb2" "idiv" "vfpv4" "neon" "crc" "crypto" "dotprod"))
   ((:div32 9 7.0 "DIV") (:fma 4 0.5 "VFP0 VFP1")))
  (a32-cortex-a76-gcc arm-a-ooo "cortex-a76"
   "ARM Cortex-A76 4-wide OoO ARMv8.2-A AArch32 mode (GCC -mcpu=cortex-a76) [GCC16] *(unverified)*"
   (:gcc-arch "armv8.2-a" :issue-width 4 :mispredict 11 :features ("a32" "thumb2" "idiv" "vfpv4" "neon" "crc" "crypto" "dotprod"))
   (((:alu :shift :select :setcc :carry :bitcnt :bitmanip) 1 0.33 "ALU0 ALU1 ALU2")
    (:div32 8 6.0 "DIV") (:fadd 2 0.5 "VFP0 VFP1") (:fmul 3 0.5 "VFP0 VFP1") (:fma 4 0.5 "VFP0 VFP1")))
  (a32-krait-gcc arm-a-ooo "krait"
   "Qualcomm Krait 3-wide OoO ARMv7-A core (GCC -mcpu=krait) [GCC16] *(unverified)*"
   (:gcc-arch "armv7-a" :issue-width 3 :mispredict 11 :features ("a32" "thumb2" "idiv" "vfpv4" "neon"))
   ((:load 3 1.0 "LS") (:div32 10 9.0 "DIV"))))

(defun a32-insn-cost (insn &optional (model 'generic-cpu))
  "-> the cost-entry of AArch32 instruction INSN (an insn-info or its name) under MODEL, a model of kinds,
   and the kind it is priced as; nil when INSN has no semantics"
  (derive-insn-cost insn model :isa 'a32))

(defun a32-insn-cost-units (insn &optional (model 'generic-cpu))
  "INSN's price as the matcher sums it (COST-UNITS); nil without semantics"
  (derive-insn-cost-units insn model :isa 'a32))

(defun a32-fetch-units (bytes host-model)
  "the price of fetching BYTES of code on HOST-MODEL (a model name): BYTES / its :fetch-bytes a cycle"
  (let ((fb (or (getf (find-model host-model) :fetch-bytes) 8)))
    (round (* 1000 bytes) fb)))

(defun a32-form-units (body bytes host-model &optional (model 'generic-cpu))
  "the price of a host form of BYTES whose value is BODY (a tile's) on HOST-MODEL: its operations' under
   MODEL, or its fetch when that is dearer"
  (max (cost-units (derive-body-cost body model :isa 'a32)) (a32-fetch-units bytes host-model)))

(defun a32-const-units (host-model set)
  "the price of a 32-bit value loaded into a register on HOST-MODEL in SET (:arm or :thumb): MOVW and MOVT
   (two forms of 4 bytes) on a model with :thumb2, else a literal's LDR (a load and its 4 bytes of pool)
   *(WIP: not yet checked against a plan)*"
  (declare (ignore set))
  (if (member :thumb2 (model-features host-model))
      (* 2 (a32-fetch-units 4 host-model))
      (+ (cost-units (cost-class-entry 'generic-cpu :load)) (a32-fetch-units 8 host-model))))
