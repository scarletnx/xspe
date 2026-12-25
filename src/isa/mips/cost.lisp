;;;; cost.lisp - MIPS instruction cost pricing and GCC-derived MIPS CPU cost models.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Full GCC MIPS -march/-mtune catalog derived from GCC gcc/config/mips/mips-cpus.def,
;;;; mips.cc, generic.md, r3000.md, r4000.md, 4k.md, 24k.md, 74k.md, 5900.md,
;;;; octeon.md, loongson2ef.md, loongson3a.md, sb1.md, 10000.md, p5600.md,
;;;; p6600.md and i6400.md [GCC16] *(unverified)*:
;;;; MIPS-R4000, MIPS-R5900 (+MMI), MIPS-GCC (default) plus all GCC MIPS families.

(in-package :isa.mips)

(defarchcost mips-r4000 :isa :mips :default nil
  :doc "MIPS R4000 / VR4300 superpipelined in-order MIPS III core derived from GCC gcc/config/mips/mips.cc and r4000.md [GCC16] *(unverified)*"
  :props (:source :gcc :priority :gcc :gcc-fallback t
          :gcc-backend "mips" :gcc-tune "r4000"
          :issue-width 1 :in-order t :load-use-latency 3 :mispredict 3
          :l1i-line 32 :l1d-line 16 :gpr-regs 32 :vector-regs 0
          :features ("mips3" "fpu64"))
  :rows
  (((:alu :shift :setcc) 1 1.0 "ALU") ((:select :carry :bitmanip) 2 2.0 2 "ALU")
   (:bitdeposit 3 3.0 3 "ALU") (:bitcnt 4 4.0 4 "ALU") (:crc 8 8.0 4 "ALU")
   (:mul 10 10.0 "IMUL") (:mulh 20 20.0 "IMUL") (:div32 69 69.0 "IDIV") (:div64 133 133.0 "IDIV")
   (:branch 1 1.0 "BR") (:load 3 1.0 "LSU") (:store 1 1.0 "LSU")
   (:atomic 16 16.0 2 "LSU") (:fence 8 8.0 "LSU")
   (:pause 4 4.0 "SYS") (:timestamp 4 4.0 "COP0") (:libm 30 24.0 16 "FPU")
   ((:fadd :fround :fminmax) 4 3.0 "FPU") (:fmul 8 4.0 "FPU") (:fma 12 7.0 2 "FPU")
   ((:fdiv32 :frcp) 23 23.0 "FPDIV") (:fdiv64 36 36.0 "FPDIV")
   (:fsqrt32 54 54.0 "FPDIV") (:fsqrt64 112 112.0 "FPDIV")
   ((:fcmp :mov-f2i :mov-i2f) 3 1.0 "FPU") ((:fcvt :cvt-i2f) 4 2.0 "FPU") (:cvt-f2i 5 2.0 "FPU")))

(defarchcost mips-r5900 :isa :mips :default nil
  :doc "Sony/Toshiba R5900 Emotion Engine dual-issue MIPS III + 128-bit MMI core derived from GCC gcc/config/mips/mips.cc and 5900.md [GCC16] *(unverified)*"
  :props (:source :gcc :priority :gcc :gcc-fallback t
          :gcc-backend "mips" :gcc-tune "r5900"
          :issue-width 2 :in-order t :load-use-latency 2 :mispredict 5
          :l1i-line 64 :l1d-line 64 :gpr-regs 32 :vector-regs 32
          :features ("mips3" "r5900" "mmi" "fpu-single"))
  :rows
  (((:alu :shift :select :setcc) 1 0.5 "ALU0 ALU1") ((:carry :bitdeposit) 2 1.0 2 "ALU0 ALU1")
   ((:bitcnt :bitmanip) 1 1.0 "ALU0") ((:mul :mulh) 4 1.0 "MAC0 MAC1")
   (:div32 37 37.0 "DIV") (:div64 72 72.0 2 "DIV") (:branch 1 1.0 "BR")
   (:load 2 1.0 "LSU") (:store 1 1.0 "LSU") (:atomic 14 12.0 2 "LSU") (:fence 6 6.0 "LSU")
   (:pause 4 4.0 "SYS") (:timestamp 4 2.0 "COP0") (:crc 6 4.0 4 "ALU0 ALU1") (:libm 22 16.0 16 "FPU")
   ((:fadd :fmul :fma :fround :fminmax :fcvt :cvt-i2f :cvt-f2i) 4 1.0 "FPU")
   ((:fcmp :mov-f2i :mov-i2f) 3 1.0 "FPU")
   ((:fdiv32 :fsqrt32 :frcp) 7 6.0 "FPDIV") (:fdiv64 36 36.0 4 "FPDIV") (:fsqrt64 48 48.0 4 "FPDIV")
   ;; 128-bit MMI multimedia unit on ALU0/ALU1/MAC
   ((:valu :vcmp :vshift) 1 1.0 "MMI") ((:vshuf :vperm) 2 1.0 "MMI")
   ((:vmul :vmul32) 4 2.0 "MAC0 MAC1") (:vload 2 1.0 "LSU") (:vstore 1 1.0 "LSU")))

(defarchcost mips-gcc :isa :mips :default t
  :doc "Generic superscalar MIPS32/MIPS64 (74K-class OoO) core derived from GCC gcc/config/mips/mips.cc, generic.md and 74k.md [GCC16] *(unverified)*"
  :props (:source :gcc :priority :gcc :gcc-fallback t
          :gcc-backend "mips" :gcc-tune "generic/74kc"
          :issue-width 2 :in-order nil :load-use-latency 3 :mispredict 12
          :l1i-line 32 :l1d-line 32 :gpr-regs 32 :vector-regs 0
          :features ("mips32r2" "mips64r2" "fpu64"))
  :rows
  (((:alu :shift :select :setcc :carry :bitcnt :bitmanip :bitdeposit) 1 0.5 "ALU0 ALU1")
   ((:mul :mulh) 5 1.0 "MDU") (:div32 34 32.0 "MDU") (:div64 66 64.0 "MDU")
   (:branch 1 1.0 "BR") (:load 3 1.0 "LSU") (:store 1 1.0 "LSU")
   (:atomic 16 12.0 2 "LSU") (:fence 10 10.0 "LSU")
   (:pause 8 8.0 "SYS") (:timestamp 4 2.0 "COP0") (:crc 3 1.0 "ALU0") (:libm 20 14.0 16 "FPU")
   ((:fadd :fmul :frcp :fround :fminmax :fcmp :fcvt) 4 1.0 "FPU") (:fma 7 1.0 "FPU")
   ((:cvt-i2f :cvt-f2i) 5 1.0 "FPU") ((:mov-f2i :mov-i2f) 3 1.0 "FPU")
   ((:fdiv32 :fsqrt32) 17 14.0 "FPDIV") ((:fdiv64 :fsqrt64) 32 29.0 "FPDIV")))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun mips-merge-props (base extra)
    (let ((out (copy-list base)))
      (loop for (k v) on extra by #'cddr do (setf (getf out k) v))
      out))

  (defun mips-expand-rows (rows)
    (loop for r in rows
          append (if (consp (car r))
                     (mapcar (lambda (k) (cons k (cdr r))) (car r))
                     (list r))))

  (defun mips-merge-rows (base extra)
    (let* ((eb (mips-expand-rows base))
           (ee (mips-expand-rows extra))
           (ov (mapcar #'car ee)))
      (append (remove-if (lambda (r) (member (car r) ov :test #'eq)) eb) ee)))

  (defparameter *mips-gcc-bases*
    '(;; Classic single-issue in-order (R3000, R4300, 4Kc, 5Kc, 24Kc, M4K, M5100)
      (mips-ino1
       (:issue-width 1 :in-order t :load-use-latency 2 :mispredict 3
        :l1i-line 32 :l1d-line 32 :gpr-regs 32 :vector-regs 0)
       (((:alu :shift :setcc) 1 1.0 "ALU") ((:select :carry :bitmanip) 2 2.0 2 "ALU")
        (:bitdeposit 2 2.0 2 "ALU") (:bitcnt 2 1.0 "ALU") (:crc 6 4.0 4 "ALU")
        (:mul 5 4.0 "MDU") (:mulh 8 6.0 "MDU") (:div32 35 35.0 "MDU") (:div64 68 68.0 "MDU")
        (:branch 1 1.0 "BR") (:load 2 1.0 "LSU") (:store 1 1.0 "LSU")
        (:atomic 16 14.0 2 "LSU") (:fence 8 8.0 "LSU")
        (:pause 4 4.0 "SYS") (:timestamp 4 4.0 "COP0") (:libm 26 20.0 16 "FPU")
        ((:fadd :fmul :fround :fminmax :fcvt :cvt-i2f :cvt-f2i) 4 1.0 "FPU")
        (:fma 8 2.0 "FPU") ((:fcmp :mov-f2i :mov-i2f) 3 1.0 "FPU")
        ((:fdiv32 :frcp :fsqrt32) 17 17.0 "FPDIV") ((:fdiv64 :fsqrt64) 32 32.0 "FPDIV")))
      ;; Dual-issue in-order (20Kc, 34Kc, Octeon/Octeon2, SB1, XLR, InterAptiv, I6400/I6500)
      (mips-ino2
       (:issue-width 2 :in-order t :load-use-latency 3 :mispredict 7
        :l1i-line 64 :l1d-line 64 :gpr-regs 32 :vector-regs 0)
       (((:alu :shift :select :setcc :carry :bitcnt :bitmanip :bitdeposit) 1 0.5 "ALU0 ALU1")
        (:crc 2 1.0 "ALU0") ((:mul :mulh) 5 1.0 "MUL")
        (:div32 32 30.0 "DIV") (:div64 64 60.0 "DIV")
        (:branch 1 1.0 "BR") (:load 3 1.0 "LSU") (:store 1 1.0 "LSU")
        (:atomic 14 10.0 2 "LSU") (:fence 10 10.0 "LSU")
        (:pause 8 8.0 "SYS") (:timestamp 4 2.0 "COP0") (:libm 20 14.0 16 "FPU")
        ((:fadd :fmul :frcp :fround :fminmax :fcvt :cvt-i2f :cvt-f2i) 4 1.0 "FPU")
        (:fma 6 1.0 "FPU") ((:fcmp :mov-f2i :mov-i2f) 3 1.0 "FPU")
        ((:fdiv32 :fsqrt32) 16 14.0 "FPDIV") ((:fdiv64 :fsqrt64) 30 28.0 "FPDIV")))
      ;; Superscalar OoO (R10000, 74Kc, Loongson 2E/2F/3A, P5600, P6600, XLP) + optional 128-bit MSA
      (mips-ooo
       (:issue-width 3 :in-order nil :load-use-latency 4 :mispredict 13
        :l1i-line 64 :l1d-line 64 :gpr-regs 32 :vector-regs 32)
       (((:alu :shift :select :setcc :carry :bitcnt :bitmanip :bitdeposit) 1 0.5 "ALU0 ALU1")
        (:crc 2 1.0 "ALU0") ((:mul :mulh) 4 1.0 "MUL")
        (:div32 18 16.0 "DIV") (:div64 34 30.0 "DIV")
        (:branch 1 1.0 "BR") (:load 4 0.5 "LSU0 LSU1") (:store 1 0.5 "LSU0 LSU1")
        (:atomic 16 12.0 2 "LSU0") (:fence 10 10.0 "LSU0")
        (:pause 8 8.0 "SYS") (:timestamp 4 2.0 "COP0") (:libm 18 12.0 16 "FPU")
        ((:fadd :fmul :frcp :fround :fminmax :fcvt :cvt-i2f :cvt-f2i) 4 0.5 "FPU0 FPU1")
        (:fma 5 0.5 "FPU0 FPU1") ((:fcmp :mov-f2i :mov-i2f) 2 0.5 "FPU0 FPU1")
        ((:fdiv32 :fsqrt32) 14 10.0 "FPDIV") ((:fdiv64 :fsqrt64) 24 18.0 "FPDIV")
        ;; 128-bit MSA SIMD (Warrior P5600/P6600/I6400/I6500, MIPS32/64r5-r6)
        ((:valu :vcmp :vshift :vblend :vselect) 1 0.5 "MSA0 MSA1")
        ((:vshuf :vextract :vinsert :vwiden :vbitcnt) 2 0.5 "MSA0 MSA1")
        ((:vmul :vmul32 :vperm :vcvt) 4 0.5 "MSA0 MSA1") (:vhadd 3 1.0 "MSA0") (:vmul64 5 1.0 "MSA0")
        (:vload 4 0.5 "LSU0 LSU1") (:vstore 1 0.5 "LSU0 LSU1"))))))

(defmacro def-mips-gcc-models (&body specs)
  "Register MIPS GCC -march/-mtune fallback cost models from family baselines with delta overrides."
  `(progn
     ,@(loop for (name base tune doc extra-props extra-rows) in specs
             for b = (or (assoc base *mips-gcc-bases*)
                         (error "unknown MIPS GCC baseline ~S for ~S" base name))
             for props = (mips-merge-props
                          (second b)
                          (list* :source :gcc :priority :gcc :gcc-fallback t
                                 :gcc-backend "mips" :gcc-tune tune extra-props))
             for rows = (mips-merge-rows (third b) extra-rows)
             collect `(defarchcost ,name :isa :mips :default nil
                        :doc ,doc :props ,props :rows ,rows))))

(def-mips-gcc-models
  ;; Generic MIPS ISA level profiles
  (mips-mips1-gcc mips-ino1 "mips1"
   "Generic MIPS I architecture profile (GCC -march=mips1) [GCC16] *(unverified)*"
   (:gcc-arch "mips1" :xlen 32 :features ("mips1"))
   ((:mul 12 12.0 "MDU") (:div32 35 35.0 "MDU")))
  (mips-mips2-gcc mips-ino1 "mips2"
   "Generic MIPS II architecture profile (GCC -march=mips2) [GCC16] *(unverified)*"
   (:gcc-arch "mips2" :xlen 32 :features ("mips2" "fpu64"))
   ((:mul 10 10.0 "MDU")))
  (mips-mips3-gcc mips-ino1 "mips3"
   "Generic MIPS III 64-bit architecture profile (GCC -march=mips3) [GCC16] *(unverified)*"
   (:gcc-arch "mips3" :xlen 64 :features ("mips3" "fpu64"))
   ((:mul 10 10.0 "MDU") (:mulh 20 20.0 "MDU")))
  (mips-mips4-gcc mips-ino2 "mips4"
   "Generic MIPS IV 64-bit architecture profile (GCC -march=mips4) [GCC16] *(unverified)*"
   (:gcc-arch "mips4" :xlen 64 :features ("mips4" "fpu64"))
   nil)
  (mips-mips32-gcc mips-ino1 "mips32"
   "Generic MIPS32 Release 1 profile (GCC -march=mips32) [GCC16] *(unverified)*"
   (:gcc-arch "mips32" :xlen 32 :features ("mips32" "fpu64"))
   nil)
  (mips-mips32r2-gcc mips-ino1 "mips32r2"
   "Generic MIPS32 Release 2 profile (GCC -march=mips32r2) [GCC16] *(unverified)*"
   (:gcc-arch "mips32r2" :xlen 32 :features ("mips32r2" "fpu64"))
   (((:bitcnt :bitmanip :bitdeposit) 1 1.0 "ALU")))
  (mips-mips32r5-gcc mips-ino2 "mips32r5"
   "Generic MIPS32 Release 5 profile with MSA (GCC -march=mips32r5) [GCC16] *(unverified)*"
   (:gcc-arch "mips32r5" :xlen 32 :features ("mips32r5" "fpu64" "msa"))
   nil)
  (mips-mips32r6-gcc mips-ooo "mips32r6"
   "Generic MIPS32 Release 6 profile (GCC -march=mips32r6) [GCC16] *(unverified)*"
   (:gcc-arch "mips32r6" :xlen 32 :features ("mips32r6" "fpu64" "msa"))
   nil)
  (mips-mips64-gcc mips-ino2 "mips64"
   "Generic MIPS64 Release 1 profile (GCC -march=mips64) [GCC16] *(unverified)*"
   (:gcc-arch "mips64" :xlen 64 :features ("mips64" "fpu64"))
   nil)
  (mips-mips64r2-gcc mips-ino2 "mips64r2"
   "Generic MIPS64 Release 2 profile (GCC -march=mips64r2) [GCC16] *(unverified)*"
   (:gcc-arch "mips64r2" :xlen 64 :features ("mips64r2" "fpu64"))
   nil)
  (mips-mips64r5-gcc mips-ino2 "mips64r5"
   "Generic MIPS64 Release 5 profile with MSA (GCC -march=mips64r5) [GCC16] *(unverified)*"
   (:gcc-arch "mips64r5" :xlen 64 :features ("mips64r5" "fpu64" "msa"))
   nil)
  (mips-mips64r6-gcc mips-ooo "mips64r6"
   "Generic MIPS64 Release 6 profile (GCC -march=mips64r6) [GCC16] *(unverified)*"
   (:gcc-arch "mips64r6" :xlen 64 :features ("mips64r6" "fpu64" "msa"))
   nil)
  ;; Classic R-series & console MIPS CPUs
  (mips-r3000-gcc mips-ino1 "r3000"
   "MIPS R3000 / R3000A 5-stage scalar MIPS I core (GCC -march=r3000) [GCC16] *(unverified)*"
   (:gcc-arch "r3000" :xlen 32 :load-use-latency 2 :l1i-line 4 :l1d-line 4 :features ("mips1"))
   ((:mul 12 12.0 "MDU") (:div32 35 35.0 "MDU")))
  (mips-r4300-gcc mips-ino1 "r4300"
   "NEC VR4300 / R4300 5-stage 64-bit MIPS III core (GCC -march=r4300) [GCC16] *(unverified)*"
   (:gcc-arch "r4300" :xlen 64 :l1i-line 32 :l1d-line 16 :features ("mips3" "fpu64"))
   ((:mul 5 5.0 "MDU") (:mulh 8 8.0 "MDU") (:div32 37 37.0 "MDU") (:div64 69 69.0 "MDU")
    ((:fdiv32 :frcp) 29 29.0 "FPDIV") (:fdiv64 58 58.0 "FPDIV")))
  (mips-r4600-gcc mips-ino1 "r4600"
   "QED R4600 Orion 5-stage 64-bit MIPS III core (GCC -march=r4600) [GCC16] *(unverified)*"
   (:gcc-arch "r4600" :xlen 64 :features ("mips3" "fpu64"))
   ((:mul 10 10.0 "MDU") (:mulh 12 12.0 "MDU") (:div32 42 42.0 "MDU") (:div64 74 74.0 "MDU")))
  (mips-r5000-gcc mips-ino2 "r5000"
   "QED/MIPS R5000 dual-issue (int+FP) MIPS IV core (GCC -march=r5000) [GCC16] *(unverified)*"
   (:gcc-arch "r5000" :xlen 64 :features ("mips4" "fpu64"))
   ((:mul 5 5.0 "MDU") (:div32 36 36.0 "MDU") (:div64 68 68.0 "MDU")))
  (mips-r8000-gcc mips-ino2 "r8000"
   "MIPS R8000 4-issue VLIW-like scientific MIPS IV core (GCC -march=r8000) [GCC16] *(unverified)*"
   (:gcc-arch "r8000" :xlen 64 :issue-width 4 :features ("mips4" "fpu64"))
   (((:fadd :fmul :fma) 4 0.5 "FPU0 FPU1") (:fdiv32 14 14.0 "FPDIV") (:fdiv64 20 20.0 "FPDIV")))
  (mips-r10000-gcc mips-ooo "r10000"
   "MIPS R10000 / R12000 4-way OoO superscalar MIPS IV core (GCC -march=r10000) [GCC16] *(unverified)*"
   (:gcc-arch "r10000" :xlen 64 :issue-width 4 :vector-regs 0 :features ("mips4" "fpu64"))
   ((:mul 6 6.0 "ALU1") (:mulh 10 10.0 "ALU1") (:div32 35 35.0 "ALU1") (:div64 67 67.0 "ALU1")
    ((:fadd :fmul) 2 1.0 "FPU") (:fma 4 1.0 "FPU") (:fdiv32 12 12.0 "FPDIV") (:fdiv64 19 19.0 "FPDIV")))
  (mips-allegrex-gcc mips-ino1 "allegrex"
   "Sony PSP Allegrex MIPS II + single-precision FPU + VFPU core (GCC -march=allegrex) [GCC16] *(unverified)*"
   (:gcc-arch "allegrex" :xlen 32 :features ("mips2" "allegrex" "fpu-single" "vfpu"))
   (((:bitcnt :bitmanip) 1 1.0 "ALU") (:mul 4 1.0 "MDU") (:div32 36 36.0 "MDU")))
  ;; Embedded MIPS32 / MIPS64 cores (4K..1004K, M-class)
  (mips-4kc-gcc mips-ino1 "4kc"
   "MIPS 4Kc 5-stage embedded MIPS32 core (GCC -march=4kc) [GCC16] *(unverified)*"
   (:gcc-arch "4kc" :xlen 32 :features ("mips32"))
   ((:mul 2 1.0 "MDU") (:div32 34 34.0 "MDU")))
  (mips-4kp-gcc mips-ino1 "4kp"
   "MIPS 4Kp area-optimized MIPS32 core with iterative MDU (GCC -march=4kp) [GCC16] *(unverified)*"
   (:gcc-arch "4kp" :xlen 32 :features ("mips32"))
   ((:mul 32 32.0 "MDU") (:div32 34 34.0 "MDU")))
  (mips-5kc-gcc mips-ino1 "5kc"
   "MIPS 5Kc 6-stage embedded MIPS64 core (GCC -march=5kc) [GCC16] *(unverified)*"
   (:gcc-arch "5kc" :xlen 64 :features ("mips64"))
   ((:mul 4 2.0 "MDU") (:mulh 6 4.0 "MDU")))
  (mips-20kc-gcc mips-ino2 "20kc"
   "MIPS 20Kc dual-issue 7-stage MIPS64 core (GCC -march=20kc) [GCC16] *(unverified)*"
   (:gcc-arch "20kc" :xlen 64 :features ("mips64" "fpu64"))
   ((:mul 4 1.0 "MDU")))
  (mips-24kc-gcc mips-ino1 "24kc"
   "MIPS 24Kc 8-stage MIPS32r2 integer core (GCC -march=24kc) [GCC16] *(unverified)*"
   (:gcc-arch "24kc" :xlen 32 :load-use-latency 3 :mispredict 5 :features ("mips32r2"))
   (((:bitcnt :bitmanip :bitdeposit) 1 1.0 "ALU") (:mul 5 2.0 "MDU") (:div32 34 34.0 "MDU")))
  (mips-24kf-gcc mips-ino1 "24kf2_1"
   "MIPS 24Kf 8-stage MIPS32r2 core with FPU (GCC -march=24kf2_1) [GCC16] *(unverified)*"
   (:gcc-arch "24kf2_1" :xlen 32 :load-use-latency 3 :mispredict 5 :features ("mips32r2" "fpu64"))
   (((:bitcnt :bitmanip :bitdeposit) 1 1.0 "ALU") (:mul 5 2.0 "MDU") (:div32 34 34.0 "MDU")))
  (mips-34kc-gcc mips-ino2 "34kc"
   "MIPS 34Kc multithreaded 9-stage MIPS32r2 core (GCC -march=34kc) [GCC16] *(unverified)*"
   (:gcc-arch "34kc" :xlen 32 :features ("mips32r2" "mt" "dsp"))
   ((:mul 5 2.0 "MDU")))
  (mips-74kc-gcc mips-ooo "74kc"
   "MIPS 74Kc 15-stage dual-issue OoO MIPS32r2 core (GCC -march=74kc) [GCC16] *(unverified)*"
   (:gcc-arch "74kc" :xlen 32 :issue-width 2 :load-use-latency 3 :mispredict 12 :vector-regs 0
    :features ("mips32r2" "dsp" "dspr2"))
   ((:mul 5 1.0 "MDU") (:div32 34 32.0 "MDU")))
  (mips-1004kc-gcc mips-ino1 "1004kc"
   "MIPS 1004Kc coherent multi-core MIPS32r2 (GCC -march=1004kc) [GCC16] *(unverified)*"
   (:gcc-arch "1004kc" :xlen 32 :features ("mips32r2" "mt"))
   ((:mul 5 2.0 "MDU")))
  (mips-m4k-gcc mips-ino1 "m4k"
   "MIPS M4K 5-stage microcontroller MIPS32r2 core (GCC -march=m4k) [GCC16] *(unverified)*"
   (:gcc-arch "m4k" :xlen 32 :features ("mips32r2"))
   ((:mul 2 1.0 "MDU")))
  (mips-m5100-gcc mips-ino1 "m5100"
   "MIPS Warrior M5100 microcontroller MIPS32r5 core (GCC -march=m5100) [GCC16] *(unverified)*"
   (:gcc-arch "m5100" :xlen 32 :features ("mips32r5" "micromips"))
   ((:mul 2 1.0 "MDU")))
  (mips-interaptiv-gcc mips-ino2 "interaptiv"
   "MIPS interAptiv multithreaded MIPS32r2 core (GCC -march=interaptiv) [GCC16] *(unverified)*"
   (:gcc-arch "interaptiv" :xlen 32 :features ("mips32r2" "mt" "dsp" "dspr2"))
   ((:mul 5 2.0 "MDU")))
  ;; Cavium Octeon, Broadcom SB1/XLR/XLP, Loongson 2/3, MIPS Warrior P/I-class
  (mips-octeon-gcc mips-ino2 "octeon"
   "Cavium Octeon CN3xxx/CN5xxx dual-issue MIPS64r2 network core (GCC -march=octeon) [GCC16] *(unverified)*"
   (:gcc-arch "octeon" :xlen 64 :load-use-latency 3 :mispredict 6 :features ("mips64r2" "octeon"))
   ((:mul 5 1.0 "MUL") (:mulh 5 1.0 "MUL") (:div32 72 72.0 "DIV") (:div64 72 72.0 "DIV")))
  (mips-octeon2-gcc mips-ino2 "octeon2"
   "Cavium Octeon2 CN6xxx dual-issue MIPS64r2 core with faster divider (GCC -march=octeon2) [GCC16] *(unverified)*"
   (:gcc-arch "octeon2" :xlen 64 :load-use-latency 3 :mispredict 7 :features ("mips64r2" "octeon" "octeon2"))
   ((:mul 4 1.0 "MUL") (:mulh 4 1.0 "MUL") (:div32 36 36.0 "DIV") (:div64 36 36.0 "DIV")))
  (mips-octeon3-gcc mips-ooo "octeon3"
   "Cavium Octeon3 CN7xxx 4-issue OoO MIPS64r2 core with FPU (GCC -march=octeon3) [GCC16] *(unverified)*"
   (:gcc-arch "octeon3" :xlen 64 :issue-width 4 :vector-regs 0
    :features ("mips64r2" "octeon" "octeon2" "octeon3" "fpu64"))
   (((:alu :shift :select :setcc :carry :bitcnt :bitmanip :bitdeposit) 1 0.5 "ALU0 ALU1")
    (:mul 4 1.0 "MUL") (:div32 24 22.0 "DIV") (:div64 36 34.0 "DIV")))
  (mips-sb1-gcc mips-ino2 "sb1"
   "Broadcom SiByte SB-1 4-issue in-order MIPS64 core (GCC -march=sb1) [GCC16] *(unverified)*"
   (:gcc-arch "sb1" :xlen 64 :issue-width 4 :features ("mips64" "fpu64" "mips3d" "mdmx"))
   (((:alu :shift :select :setcc) 1 0.5 "ALU0 ALU1") (:mul 3 1.0 "MUL")))
  (mips-xlr-gcc mips-ino2 "xlr"
   "RMI/NetLogic XLR 4-thread MIPS64 network core (GCC -march=xlr) [GCC16] *(unverified)*"
   (:gcc-arch "xlr" :xlen 64 :features ("mips64"))
   ((:mul 5 1.0 "MUL") (:div32 38 38.0 "DIV") (:div64 70 70.0 "DIV")))
  (mips-xlp-gcc mips-ooo "xlp"
   "Broadcom/NetLogic XLP quad-issue OoO MIPS64r2 core (GCC -march=xlp) [GCC16] *(unverified)*"
   (:gcc-arch "xlp" :xlen 64 :issue-width 4 :vector-regs 0 :features ("mips64r2" "fpu64"))
   ((:mul 4 1.0 "MUL") (:div32 22 20.0 "DIV") (:div64 38 36.0 "DIV")))
  (mips-loongson2e-gcc mips-ooo "loongson2e"
   "Loongson 2E 4-issue OoO MIPS III + Loongson SIMD core (GCC -march=loongson2e) [GCC16] *(unverified)*"
   (:gcc-arch "loongson2e" :xlen 64 :issue-width 4 :vector-regs 32 :features ("mips3" "fpu64" "loongson-mmi"))
   ((:mul 4 1.0 "ALU0") (:div32 16 14.0 "ALU0") (:div64 30 28.0 "ALU0")))
  (mips-loongson2f-gcc mips-ooo "loongson2f"
   "Loongson 2F 4-issue OoO MIPS III + Loongson SIMD core (GCC -march=loongson2f) [GCC16] *(unverified)*"
   (:gcc-arch "loongson2f" :xlen 64 :issue-width 4 :vector-regs 32 :features ("mips3" "fpu64" "loongson-mmi"))
   ((:mul 4 1.0 "ALU0") (:div32 14 12.0 "ALU0") (:div64 26 24.0 "ALU0")))
  (mips-loongson3a-gcc mips-ooo "loongson3a"
   "Loongson 3A (GS464) 4-issue OoO MIPS64r2 core (GCC -march=loongson3a) [GCC16] *(unverified)*"
   (:gcc-arch "loongson3a" :xlen 64 :issue-width 4 :vector-regs 32 :features ("mips64r2" "fpu64" "loongson-mmi"))
   (((:alu :shift :select :setcc :carry :bitcnt :bitmanip :bitdeposit) 1 0.5 "ALU0 ALU1")
    (:mul 3 1.0 "ALU0") (:div32 12 10.0 "DIV") (:div64 22 20.0 "DIV")))
  (mips-p5600-gcc mips-ooo "p5600"
   "MIPS Warrior P5600 3-wide OoO MIPS32r5 + 128-bit MSA core (GCC -march=p5600) [GCC16] *(unverified)*"
   (:gcc-arch "p5600" :xlen 32 :issue-width 3 :features ("mips32r5" "fpu64" "msa"))
   nil)
  (mips-p6600-gcc mips-ooo "p6600"
   "MIPS Warrior P6600 3-wide OoO MIPS64r6 + 128-bit MSA core (GCC -march=p6600) [GCC16] *(unverified)*"
   (:gcc-arch "p6600" :xlen 64 :issue-width 3 :features ("mips64r6" "fpu64" "msa"))
   nil)
  (mips-i6400-gcc mips-ino2 "i6400"
   "MIPS Warrior I6400 dual-issue SMT MIPS64r6 + 128-bit MSA core (GCC -march=i6400) [GCC16] *(unverified)*"
   (:gcc-arch "i6400" :xlen 64 :vector-regs 32 :features ("mips64r6" "fpu64" "msa"))
   (((:valu :vcmp :vshift :vblend :vselect) 2 1.0 "MSA")
    ((:vmul :vmul32 :vperm :vcvt) 4 1.0 "MSA") (:vload 4 1.0 "LSU") (:vstore 1 1.0 "LSU")))
  (mips-i6500-gcc mips-ino2 "i6500"
   "MIPS Warrior I6500 dual-issue heterogeneous-coherent MIPS64r6 + MSA core (GCC -march=i6500) [GCC16] *(unverified)*"
   (:gcc-arch "i6500" :xlen 64 :vector-regs 32 :features ("mips64r6" "fpu64" "msa"))
   (((:valu :vcmp :vshift :vblend :vselect) 2 1.0 "MSA")
    ((:vmul :vmul32 :vperm :vcvt) 4 1.0 "MSA") (:vload 4 1.0 "LSU") (:vstore 1 1.0 "LSU"))))

(def-isa-cost-accessors mips :models-fn mips-models :model-isa-fn mips-model-isa
  :default-model mips-gcc)
