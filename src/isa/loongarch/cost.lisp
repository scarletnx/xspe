;;;; cost.lisp - LoongArch instruction cost pricing and GCC-derived CPU cost models.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Full GCC LoongArch -march/-mtune catalog (loongarch64, la64v1.0, la64v1.1,
;;;; la32v1.0, la32rv1.0, la264, la364, la464, la664) derived from GCC
;;;; gcc/config/loongarch/loongarch-def.cc, loongarch-tune.h, generic.md,
;;;; la464.md and la664.md [GCC16] *(unverified)*, with 128-bit LSX (:x) and
;;;; 256-bit LASX (:y) vector classes.

(in-package :isa.loongarch)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun la-merge-props (base extra)
    (let ((out (copy-list base)))
      (loop for (k v) on extra by #'cddr do (setf (getf out k) v))
      out))

  (defun la-expand-rows (rows)
    (loop for r in rows
          append (if (consp (car r))
                     (mapcar (lambda (k) (cons k (cdr r))) (car r))
                     (list r))))

  (defun la-merge-rows (base extra)
    (let* ((eb (la-expand-rows base))
           (ee (la-expand-rows extra))
           (ov (mapcar #'car ee)))
      (append (remove-if (lambda (r) (member (car r) ov :test #'eq)) eb) ee)))

  (defparameter *la-gcc-bases*
    '(;; 32-bit scalar / embedded LoongArch (LA32R / LA32S / LA264-class)
      (la-ino2
       (:issue-width 2 :in-order t :load-use-latency 3 :mispredict 8
        :l1i-line 64 :l1d-line 64 :gpr-regs 32 :vector-regs 0)
       (((:alu :shift :setcc :carry :select :bitcnt :bitmanip :bitdeposit) 1 0.5 "ALU0 ALU1")
        ((:mul :mulh) 4 1.0 "ALU0") (:crc 3 1.0 "ALU0")
        (:div32 18 16.0 "DIV") (:div64 34 32.0 "DIV")
        (:branch 1 1.0 "BR") (:load 3 1.0 "LSU") (:store 1 1.0 "LSU")
        (:atomic 16 14.0 2 "LSU") (:fence 10 10.0 "LSU")
        (:pause 8 8.0 "SYS") (:timestamp 4 2.0 "SYS") (:libm 22 16.0 16 "FPU")
        ((:fadd :fmul :frcp :fround :fcvt :cvt-i2f :cvt-f2i) 5 1.0 "FPU")
        (:fma 6 1.0 "FPU") ((:fminmax :fcmp :mov-f2i :mov-i2f) 3 1.0 "FPU")
        ((:fdiv32 :fsqrt32) 16 14.0 "FPU") ((:fdiv64 :fsqrt64) 28 24.0 "FPU")))
      ;; LA464 (3A5000, 4-wide OoO, 128-bit LSX :x and 256-bit LASX :y)
      (la-464
       (:issue-width 4 :in-order nil :load-use-latency 4 :mispredict 15
        :l1i-line 64 :l1d-line 64 :gpr-regs 32 :vector-regs 32)
       (((:alu :shift :setcc :carry) 1 0.25 "ALU0 ALU1 ALU2 ALU3")
        ((:select :bitcnt :bitmanip :bitdeposit) 1 0.5 "ALU0 ALU1")
        ((:mul :mulh) 4 1.0 "ALU0") (:crc 2 1.0 "ALU0")
        (:div32 12 10.0 "DIV") (:div64 22 20.0 "DIV")
        (:branch 1 0.5 "BR0 BR1") (:load 4 0.5 "MEM0 MEM1") (:store 1 0.5 "MEM0 MEM1")
        (:atomic 16 12.0 2 "MEM0") (:fence 10 10.0 "MEM0")
        (:pause 8 8.0 "SYS") (:timestamp 4 2.0 "SYS") (:libm 18 12.0 16 "FPU0")
        ((:cvt-i2f :cvt-f2i) 4 0.5 "FPU0 FPU1") ((:mov-f2i :mov-i2f) 4 1.0 "FPU0")
        ((:fadd :fmul :frcp :fround :fcvt :vmul :vmul32 :vcvt)
         (:x 4 0.5 1 "FPU0 FPU1" :gcc) (:y 4 0.5 1 "FPU0 FPU1" :gcc))
        (:fma (:x 5 0.5 1 "FPU0 FPU1" :gcc) (:y 5 0.5 1 "FPU0 FPU1" :gcc))
        ((:fdiv32 :fsqrt32) (:x 12 6.0 1 "FPU0 FPU1" :gcc) (:y 14 8.0 1 "FPU0 FPU1" :gcc))
        ((:fdiv64 :fsqrt64) (:x 20 10.0 1 "FPU0 FPU1" :gcc) (:y 22 14.0 1 "FPU0 FPU1" :gcc))
        ((:fminmax :vshuf :vselect :vwiden :vbitcnt)
         (:x 2 0.5 1 "FPU0 FPU1" :gcc) (:y 2 0.5 1 "FPU0 FPU1" :gcc))
        (:fcmp (:x 3 0.5 1 "FPU0 FPU1" :gcc) (:y 3 0.5 1 "FPU0 FPU1" :gcc))
        ((:valu :vcmp :vshift :vblend) (:x 1 0.5 1 "FPU0 FPU1" :gcc) (:y 1 0.5 1 "FPU0 FPU1" :gcc))
        (:vmul64 (:x 5 1.0 1 "FPU0 FPU1" :gcc) (:y 5 1.0 1 "FPU0 FPU1" :gcc))
        (:vperm (:x 3 1.0 1 "FPU0" :gcc) (:y 4 1.0 1 "FPU0" :gcc))
        ((:vextract :vinsert) (:x 4 1.0 1 "FPU0" :gcc) (:y 4 1.0 1 "FPU0" :gcc))
        (:vhadd (:x 3 1.0 1 "FPU0 FPU1" :gcc) (:y 3 1.0 1 "FPU0 FPU1" :gcc))
        (:vload (:x 5 0.5 1 "MEM0 MEM1" :gcc) (:y 5 0.5 1 "MEM0 MEM1" :gcc))
        (:vstore (:x 1 0.5 1 "MEM0 MEM1" :gcc) (:y 1 1.0 1 "MEM0 MEM1" :gcc))))
      ;; LA664 (3A6000, 6-wide OoO, 128-bit LSX :x and 256-bit LASX :y)
      (la-664
       (:issue-width 6 :in-order nil :load-use-latency 4 :mispredict 14
        :l1i-line 64 :l1d-line 64 :gpr-regs 32 :vector-regs 32)
       (((:alu :shift :select :setcc :carry :bitmanip) 1 0.25 "ALU0 ALU1 ALU2 ALU3")
        ((:bitcnt :bitdeposit) 1 0.5 "ALU0 ALU1") ((:mul :mulh) 3 0.5 "ALU0 ALU1")
        (:crc 2 0.5 "ALU0 ALU1") (:div32 10 7.0 "DIV") (:div64 16 12.0 "DIV")
        (:branch 1 0.5 "BR0 BR1") (:load 4 0.5 "LD0 LD1") (:store 1 0.5 "ST0 ST1")
        (:atomic 14 10.0 2 "LD0") (:fence 9 9.0 "LD0")
        (:pause 8 8.0 "SYS") (:timestamp 4 2.0 "SYS") (:libm 16 10.0 16 "FPU0")
        ((:cvt-i2f :cvt-f2i) 4 0.5 "FPU0 FPU1") ((:mov-f2i :mov-i2f) 3 0.5 "FPU0 FPU1")
        ((:fadd :frcp :fround :fcvt :vextract :vinsert :vhadd :vcvt)
         (:x 3 0.5 1 "FPU0 FPU1" :gcc) (:y 3 0.5 1 "FPU0 FPU1" :gcc))
        ((:fmul :fma :vmul :vmul32 :vmul64)
         (:x 4 0.5 1 "FPU0 FPU1" :gcc) (:y 4 0.5 1 "FPU0 FPU1" :gcc))
        ((:fdiv32 :fsqrt32) (:x 10 5.0 1 "FPU0 FPU1" :gcc) (:y 12 6.0 1 "FPU0 FPU1" :gcc))
        ((:fdiv64 :fsqrt64) (:x 16 8.0 1 "FPU0 FPU1" :gcc) (:y 18 10.0 1 "FPU0 FPU1" :gcc))
        ((:fminmax :fcmp :vshuf :vselect :vwiden :vbitcnt)
         (:x 2 0.5 1 "FPU0 FPU1" :gcc) (:y 2 0.5 1 "FPU0 FPU1" :gcc))
        ((:valu :vcmp :vshift :vblend) (:x 1 0.5 1 "FPU0 FPU1" :gcc) (:y 1 0.5 1 "FPU0 FPU1" :gcc))
        (:vperm (:x 3 0.5 1 "FPU0 FPU1" :gcc) (:y 3 1.0 1 "FPU0 FPU1" :gcc))
        (:vload (:x 5 0.5 1 "LD0 LD1" :gcc) (:y 5 0.5 1 "LD0 LD1" :gcc))
        (:vstore (:x 1 0.5 1 "ST0 ST1" :gcc) (:y 1 0.5 1 "ST0 ST1" :gcc)))))))

(defmacro def-loongarch-gcc-models (&body specs)
  "Register LoongArch GCC -march/-mtune cost models from family baselines with delta overrides."
  `(progn
     ,@(loop for (name base tune defaultp doc extra-props extra-rows) in specs
             for b = (or (assoc base *la-gcc-bases*)
                         (error "unknown LoongArch GCC baseline ~S for ~S" base name))
             for props = (la-merge-props
                          (second b)
                          (list* :source :gcc :priority :gcc :gcc-fallback t
                                 :gcc-backend "loongarch" :gcc-tune tune extra-props))
             for rows = (la-merge-rows (third b) extra-rows)
             collect `(defarchcost ,name :isa :loongarch :default ,defaultp
                        :doc ,doc :props ,props :rows ,rows))))

(def-loongarch-gcc-models
  (loongarch-la32rv1-0-gcc la-ino2 "la32rv1.0" nil
   "LoongArch32 Reduced v1.0 profile (GCC -march=la32rv1.0) [GCC16] *(unverified)*"
   (:gcc-arch "la32rv1.0" :issue-width 1 :features ("la32r"))
   (((:alu :shift :setcc :carry :select :bitcnt :bitmanip :bitdeposit) 1 1.0 "ALU")))
  (loongarch-la32v1-0-gcc la-ino2 "la32v1.0" nil
   "LoongArch32 Standard v1.0 profile (GCC -march=la32v1.0) [GCC16] *(unverified)*"
   (:gcc-arch "la32v1.0" :features ("la32" "fp"))
   nil)
  (loongarch-la264-gcc la-ino2 "la264" nil
   "Loongson LA264 (2K0500/2K1000LA, dual-issue in-order 64-bit) derived from GCC [GCC16] *(unverified)*"
   (:gcc-arch "loongarch64" :features ("la64" "fp" "crc"))
   nil)
  (loongarch-la364-gcc la-464 "la364" nil
   "Loongson LA364 (2K2000, 3-wide OoO, LSX) derived from GCC [GCC16] *(unverified)*"
   (:gcc-arch "la64v1.0" :issue-width 3 :mispredict 12 :features ("la64" "fp" "lsx" "crc"))
   (((:alu :shift :setcc :carry) 1 0.33 "ALU0 ALU1 ALU2")
    (:div32 14 12.0 "DIV") (:div64 26 24.0 "DIV")))
  (loongarch-loongarch64-gcc la-464 "loongarch64" nil
   "Generic LoongArch64 baseline profile (GCC -march=loongarch64) [GCC16] *(unverified)*"
   (:gcc-arch "loongarch64" :features ("la64" "fp"))
   nil)
  (loongarch-la64v1-0-gcc la-464 "la64v1.0" nil
   "LoongArch64 v1.0 architecture profile with mandatory 128-bit LSX (GCC -march=la64v1.0) [GCC16] *(unverified)*"
   (:gcc-arch "la64v1.0" :features ("la64" "fp" "lsx" "crc"))
   nil)
  (loongarch-la64v1-1-gcc la-664 "la64v1.1" nil
   "LoongArch64 v1.1 architecture profile with LSX, frecipe, lamcas, div32 and ld-seq-sa (GCC -march=la64v1.1) [GCC16] *(unverified)*"
   (:gcc-arch "la64v1.1" :features ("la64" "fp" "lsx" "crc" "lamcas" "frecipe" "div32" "ld-seq-sa"))
   nil)
  (loongarch-la464-gcc la-464 "la464" nil
   "Loongson LA464 (3A5000, 4-wide OoO, LSX/LASX) derived from GCC gcc/config/loongarch/loongarch-tune.h and la464.md [GCC16] *(unverified)*"
   (:gcc-arch "la464" :features ("la64" "fp" "lsx" "lasx" "crc"))
   nil)
  (loongarch-la664-gcc la-664 "la664" t
   "Loongson LA664 (3A6000, 6-wide OoO, LSX/LASX) derived from GCC gcc/config/loongarch/loongarch-tune.h and la664.md [GCC16] *(unverified)*"
   (:gcc-arch "la664" :features ("la64" "fp" "lsx" "lasx" "crc" "lamcas" "frecipe"))
   nil))

;; core's kinds as LoongArch's classes: an instruction that writes a vector register (bodies write VR, and XRH
;; for LASX) runs its integer kinds in the vector classes; the float classes are one for scalars and vectors
(defcostkinds :loongarch
  :widths ((:x 128 "lsx") (:y 256 "lasx"))
  :vector-files (vr xrh)
  :rows ((:alu :valu 8) (:setcc :vcmp 8) (:shift :vshift 8) (:mul :vmul 8) (:mulh :vmul 8)
         (:bitcnt :vbitcnt 8) (:load :vload 8) (:store :vstore 8)
         (:cvt-f2i :vcvt 32) (:cvt-i2f :vcvt 32) (:fcvt :vcvt 32)))

(def-isa-cost-accessors loongarch :isas loongarch :default-model loongarch-la664-gcc)
(def-isa-cost-accessors loongarch :isas loongarch :fn-prefix la :default-model loongarch-la664-gcc)
