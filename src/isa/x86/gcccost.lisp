;;;; gcccost.lisp - GCC -march/-mtune CPU and cost models for x86-64 and IA-32.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Full GCC x86-64 and IA-32 -march/-mtune fallback catalog derived from GCC
;;;; gcc/config/i386/i386-options.cc, x86-tune-costs.h, x86-tune-sched.cc and
;;;; i386.opt [GCC16] *(unverified)*.
;;;;
;;;; All models here register via CORE:DEFARCHCOST with :default nil,
;;;; :priority :gcc and :gcc-fallback t, and load BEFORE src/isa/x86/cost/*.lisp
;;;; (ucas / hardware-measured x86-64 models) and src/isa/x86/ia32/cost/*.lisp
;;;; (Agner Fog IA-32 models), so measured/ucas models always keep priority and
;;;; *COST-CPU* is never clobbered.

(in-package :isa.x86)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun x86-gcc-merge-props (base extra)
    (let ((out (copy-list base)))
      (loop for (k v) on extra by #'cddr do (setf (getf out k) v))
      out))

  (defun x86-gcc-expand-group (rows)
    (loop for r in rows
          append (if (consp (car r))
                     (mapcar (lambda (k) (cons k (cdr r))) (car r))
                     (list r))))

  (defun x86-gcc-merge-rows (base extra)
    (let* ((eb (x86-gcc-expand-group base))
           (ee (x86-gcc-expand-group extra))
           (ov (mapcar #'car ee)))
      (append (remove-if (lambda (r) (member (car r) ov :test #'eq)) eb) ee)))

  (defparameter *x86-gcc-vec-classes*
    '(:valu :valu01 :vshift :vshiftx :vshuf :vperm :vblend :vblendv
      :vmul :vmulld :vmullq :vsad :vpcmpq :vmovmsk :vtest :vextr :vinsr
      :vpmovx :vpmovn :vhadd :vcmpk :vfadd :vfmul :vfma :vfdivs :vfdivd
      :vfsqrts :vfsqrtd :vrcp :vround :vfminmax :vfcmp :vcvt :vcvtw
      :vgatherd :vgatherq :vternlog :vpopcnt :vlzcnt :vgf2p8 :pclmul :aes
      :vcompress :kop :kmov :vmpsad :vload :vstore :vmaskld :vmaskst :vbcastg))

  (defparameter *x86-gcc-wide-double-rtp*
    '(:vfdivs :vfdivd :vfsqrts :vfsqrtd :vgatherd :vgatherq :vmaskst)
    "Vector classes whose reciprocal throughput scales with vector width even on native wide pipes.")

  (defun x86-gcc-scale-vec-row (row vec-mode)
    "Expand a single shorthand vector row (:cls lat rtp uops ports) to (:x [:y] [:z]) per VEC-MODE."
    (let ((cls (car row)) (tail (cdr row)))
      (if (or (not (member cls *x86-gcc-vec-classes* :test #'eq))
              (and (consp tail) (consp (car tail))))
          row
          (destructuring-bind (lat rtp &optional (uops 1) (ports "")) tail
            (let* ((dbl (member cls *x86-gcc-wide-double-rtp* :test #'eq))
                   (perm (eq cls :vperm))
                   (x (list :x lat rtp uops ports :gcc))
                   (y (case vec-mode
                        (:sse nil)
                        (:avx-split
                         (list :y (if perm (+ lat 1) lat) (* 2.0 rtp) (* 2 uops) ports :gcc))
                        ((:avx-native :avx512-split :avx512-native)
                         (list :y (if perm (+ lat 1) lat) (if dbl (* 1.6 rtp) rtp) uops ports :gcc))))
                   (z (case vec-mode
                        (:avx512-split
                         (list :z (if perm (+ lat 3) lat) (* 2.0 (if dbl (* 1.6 rtp) rtp)) uops ports :gcc))
                        (:avx512-native
                         (list :z (if perm (+ lat 2) lat) (if dbl (* 3.0 rtp) rtp) uops ports :gcc))
                        (t nil))))
              (cons cls (append (list x) (when y (list y)) (when z (list z)))))))))

  ;; Composable x86 CPUID feature sets (using ucas's *X86-CPUID-FEATURES* strings).
  (defparameter *x86-gcc-feats*
    (let* ((v1 '("sse2"))
           (sse3 (append v1 '("sse3")))
           (ssse3 (append sse3 '("ssse3")))
           (v2 (append ssse3 '("sse4.1" "sse4.2" "popcnt")))
           (wsm (append v2 '("aes" "pclmul")))
           (snb (append wsm '("avx")))
           (ivb (append snb '("f16c")))
           (v3 (append v2 '("avx" "avx2" "fma" "f16c" "bmi" "bmi2" "lzcnt" "movbe")))
           (hsw (append v3 '("aes" "pclmul")))
           (bdw (append hsw '("adx")))
           (skx-only '("avx512f" "avx512cd" "avx512bw" "avx512dq" "avx512vl"))
           (v4 (append v3 skx-only))
           (skx (append bdw skx-only))
           (icl-extra '("avx512vbmi" "avx512vnni" "avx512vpopcntdq" "avx512bitalg"
                        "gfni" "vaes" "vpclmulqdq"))
           (icl (append skx icl-extra))
           (zen1 (append bdw '("sse4a")))
           (zen4 (append icl '("sse4a"))))
      (list (cons :v1 v1)
            (cons :sse3 sse3)
            (cons :ssse3 ssse3)
            (cons :v2 v2)
            (cons :amdfam10 (append sse3 '("popcnt" "lzcnt" "sse4a")))
            (cons :wsm wsm)
            (cons :slm (append v2 '("movbe" "aes" "pclmul")))
            (cons :glm (append v2 '("movbe" "aes" "pclmul" "sha")))
            (cons :trm (append v2 '("movbe" "aes" "pclmul" "gfni" "sha")))
            (cons :grm (append bdw '("gfni" "avxvnni")))
            (cons :srf (append bdw '("gfni" "avxvnni" "avxifma" "avxneconvert")))
            (cons :btver1 (append ssse3 '("sse4a" "popcnt" "lzcnt")))
            (cons :btver2 (append wsm '("avx" "f16c" "bmi" "lzcnt" "movbe" "sse4a")))
            (cons :snb snb)
            (cons :ivb ivb)
            (cons :v3 v3)
            (cons :hsw hsw)
            (cons :bdw bdw)
            (cons :adl (append bdw '("gfni" "vaes" "vpclmulqdq" "avxvnni")))
            (cons :arl (append bdw '("gfni" "vaes" "vpclmulqdq" "avxvnni" "avxifma" "avxneconvert")))
            (cons :bdver1 (append wsm '("avx" "sse4a" "xop" "fma4" "lzcnt")))
            (cons :bdver2 (append wsm '("avx" "fma" "f16c" "bmi" "sse4a" "xop" "fma4" "tbm" "lzcnt")))
            (cons :bdver4 (append hsw '("sse4a" "xop" "fma4" "tbm")))
            (cons :zen1 zen1)
            (cons :zen2 (append zen1 '("rdpid")))
            (cons :zen3 (append zen1 '("vaes" "vpclmulqdq")))
            (cons :v4 v4)
            (cons :knl (append bdw '("avx512f" "avx512cd" "avx512er" "avx512pf")))
            (cons :skx skx)
            (cons :clx (append skx '("avx512vnni")))
            (cons :cnl (append skx '("avx512vbmi" "avx512ifma")))
            (cons :icl icl)
            (cons :spr (append icl '("avx512bf16" "avx512fp16" "avxvnni" "amx")))
            (cons :gnr (append icl '("avx512bf16" "avx512fp16" "avxvnni" "amx" "avx10.1")))
            (cons :dmr (append icl '("avx512bf16" "avx512fp16" "avxvnni" "amx" "avx10.2" "apx_f")))
            (cons :zen4 zen4)
            (cons :zen5 (append zen4 '("avx512bf16" "avxvnni")))
            (cons :zen6 (append zen4 '("avx512bf16" "avx512fp16" "avxvnni" "avx10.2"))))))

  (defun x86-gcc-feat-list (key)
    (or (cdr (assoc key *x86-gcc-feats*))
        (error "unknown x86 GCC feature preset ~S" key)))

  ;; IA-32 baselines (:isa :i386, matching src/isa/x86/ia32/cost.lisp classes)
  (defparameter *i386-gcc-bases*
    '(;; 80386 / 80486 / Lakemont classic single-issue in-order
      (i386-in-order
       (:issue-width 1 :in-order t :dispatch 1 :rob 1 :sched 1 :mispredict 3
        :l1i-line 16 :l1d-line 16 :gpr-regs 8 :vector-regs 0 :ports ("u"))
       (((:alu :lea :shift :setcc :adc) 1 1.0 1 "u")
        (:shiftcl 3 3.0 1 "u") (:imul 13 13.0 1 "u") (:mulx 13 13.0 1 "u")
        (:div32 40 40.0 1 "u") (:bitcnt 8 8.0 1 "u") (:cmov 2 2.0 2 "u")
        (:br 3 3.0 1 "u") (:load 1 1.0 1 "u") (:store 1 1.0 1 "u")
        (:lock 15 15.0 1 "u") (:libm 120 120.0 1 "u")
        (:fadd 10 10.0 1 "u") (:fmul 16 16.0 1 "u") (:fdiv 73 73.0 1 "u") (:fsqrt 85 85.0 1 "u")
        (:fld 3 3.0 1 "u") (:fst 7 7.0 1 "u") (:fldcw 4 4.0 1 "u") (:fnstcw 3 3.0 1 "u")
        (:fxch 4 4.0 1 "u") (:fscale 31 31.0 1 "u")))
      ;; Pentium / WinChip / C3 / Geode dual-issue in-order (with optional MMX)
      (i586-in-order
       (:issue-width 2 :in-order t :dispatch 2 :rob 2 :sched 2 :mispredict 5
        :l1i-line 32 :l1d-line 32 :gpr-regs 8 :vector-regs 8 :ports ("u" "v"))
       (((:alu :lea :shift :setcc) 1 0.5 1 "u v")
        (:adc 1 1.0 1 "u") (:shiftcl 4 4.0 1 "u") (:imul 10 10.0 1 "u") (:mulx 10 10.0 1 "u")
        (:div32 41 41.0 1 "u") (:bitcnt 6 6.0 1 "u") (:cmov 2 1.0 2 "u v")
        (:br 1 1.0 1 "v") (:load 1 0.5 1 "u v") (:store 1 0.5 1 "u v")
        (:lock 15 15.0 2 "u v") (:libm 100 100.0 1 "u")
        (:fadd 3 1.0 1 "u") (:fmul 3 1.0 1 "u") (:fdiv 39 39.0 1 "u") (:fsqrt 70 70.0 1 "u")
        (:fld 1 1.0 1 "u") (:fst 2 2.0 1 "u") (:fldcw 7 7.0 1 "u") (:fnstcw 2 2.0 1 "u")
        (:fxch 0 1.0 1 "v") (:fscale 20 20.0 1 "u")
        (:mmx 1 0.5 1 "u v") (:mmxmul 3 1.0 1 "u") (:mmxshift 1 1.0 1 "u")
        (:mmxsad 5 2.0 2 "u") (:emms 10 10.0 1 "u")))
      ;; P6 / K6 / Athlon / Pentium M / NetBurst 32-bit OoO
      (i686-ooo
       (:issue-width 3 :in-order nil :dispatch 3 :rob 40 :sched 20 :mispredict 14
        :l1i-line 32 :l1d-line 32 :gpr-regs 8 :vector-regs 8 :ports ("p0" "p1" "p2" "p3" "p4"))
       (((:alu :setcc) 1 0.5 1 "p0 p1")
        ((:lea :shift :shiftcl) 1 1.0 1 "p0")
        (:imul 4 1.0 1 "p0") (:mulx 4 1.0 3 "p0 p1") (:div32 39 37.0 3 "p0 p1")
        ((:adc :cmov) 2 1.0 2 "p0 p1") (:bitcnt 1 1.0 2 "p0 p1")
        (:br 1 1.0 1 "p1") (:load 3 1.0 1 "p2") (:store 1 1.0 2 "p3 p4")
        (:lock 20 20.0 4 "p0 p1 p2 p3 p4") (:libm 80 60.0 1 "p0 p1")
        (:fadd 3 1.0 1 "p0") (:fmul 5 2.0 1 "p0") (:fdiv 38 37.0 1 "p0") (:fsqrt 69 69.0 1 "p0")
        (:fld 1 1.0 1 "p2") (:fst 1 1.0 2 "p3 p4") (:fldcw 10 10.0 3 "p0 p1 p2")
        (:fnstcw 1 1.0 3 "p0 p3 p4") (:fxch 0 0.33 1 "p0 p1") (:fscale 56 56.0 56 "p0 p1")
        (:mmx 1 0.5 1 "p0 p1") (:mmxmul 3 1.0 1 "p0") (:mmxshift 1 1.0 1 "p1")
        (:mmxsad 5 2.0 3 "p0 p1") (:emms 6 6.0 11 "p0")))))

  ;; x86-64 baselines (:isa :x86, complete ucas xclass.lisp coverage)
  (defparameter *x86-gcc-bases*
    '(;; Early x86-64 (K8, Fam10, Nocona, Core2, Nehalem, Westmere, x86-64 v1/v2)
      (x86-early
       (:issue-width 3 :in-order nil :dispatch 3 :rob 96 :sched 36 :mispredict 15
        :l1i-line 64 :l1d-line 64 :gpr-regs 16 :vector-regs 16
        :ports ("p0" "p1" "p2" "p3" "p4" "p5"))
       (((:alu :setcc :cmov :adc) 1 0.33 1 "p0 p1 p5")
        (:lea 1 0.5 1 "p0 p1") ((:shift :shiftx) 1 0.5 1 "p0 p5") (:shiftcl 2 1.0 2 "p0 p5")
        (:imul 3 1.0 1 "p1") (:mulx 4 1.0 2 "p1") (:div32 22 14.0 4 "p0") (:div64 38 24.0 4 "p0")
        ((:bitcnt :bmi) 3 1.0 1 "p1") (:pdep 3 1.0 1 "p1") (:br 1 1.0 1 "p5")
        (:load 4 1.0 1 "p2") (:store 1 1.0 1 "p3 p4") (:crc32 3 1.0 1 "p1")
        (:lock 20 18.0 8 "p0 p1 p2 p3 p4 p5") (:libm 24 16.0 16 "p0 p1 p5")
        (:cvti2f 6 1.0 2 "p0 p1") (:cvtf2i 6 1.0 2 "p0 p1")
        ((:movx2g :movg2x) 2 1.0 1 "p0 p5") (:pause 10 10.0 4 "p0 p1 p5")
        (:rdtsc 30 30.0 20 "p0 p1 p5") (:rdtscp 38 38.0 24 "p0 p1 p5")
        (:lfence 12 12.0 2 "p0 p1 p5") (:ldmxcsr 10 4.0 2 "p0 p5") (:stmxcsr 10 8.0 2 "p0 p5")
        ((:valu :valu01 :vblend :vpcmpq) 1 0.5 1 "p0 p1 p5")
        ((:vshift :vshuf) 1 1.0 1 "p0 p5") (:vshiftx 2 1.0 2 "p0 p5")
        (:vperm 3 1.0 1 "p5") (:vblendv 2 1.0 2 "p0 p5")
        ((:vmul :vsad) 3 1.0 1 "p0") (:vmulld 6 2.0 2 "p0") (:vmullq 10 3.0 3 "p0")
        ((:vmovmsk :vtest) 3 1.0 1 "p0") ((:vextr :vinsr) 3 1.0 2 "p0 p5")
        (:vpmovx 1 1.0 1 "p5") (:vpmovn 4 2.0 2 "p5") (:vhadd 3 2.0 3 "p0 p1 p5")
        (:vcmpk 3 1.0 1 "p0") (:vfadd 3 1.0 1 "p1") (:vfmul 5 1.0 1 "p0") (:vfma 5 1.0 1 "p0")
        (:vfdivs 14 14.0 1 "p0") (:vfdivd 22 22.0 1 "p0")
        (:vfsqrts 18 18.0 1 "p0") (:vfsqrtd 32 32.0 1 "p0")
        ((:vrcp :vround :vfminmax :vfcmp :vcvt) 3 1.0 1 "p1") (:vcvtw 4 1.0 2 "p1 p5")
        (:vgatherd 20 8.0 8 "p2") (:vgatherq 20 6.0 6 "p2")
        (:vternlog 1 0.5 1 "p0 p1") ((:vpopcnt :vlzcnt) 3 1.0 1 "p0")
        (:vgf2p8 3 1.0 1 "p0") (:pclmul 12 8.0 3 "p0") (:aes 6 2.0 1 "p0")
        (:vcompress 4 2.0 2 "p5") (:kop 1 1.0 1 "p0") (:kmov 3 1.0 1 "p0")
        (:vmpsad 6 2.0 3 "p0 p1") (:vload 5 1.0 1 "p2") (:vstore 1 1.0 1 "p3 p4")
        (:vmaskld 6 2.0 2 "p2") (:vmaskst 4 6.0 4 "p3 p4") (:vbcastg 3 1.0 2 "p5")))
      ;; Low-power Atom / E-core & AMD Bobcat/Jaguar
      (x86-atom
       (:issue-width 2 :in-order nil :dispatch 2 :rob 64 :sched 24 :mispredict 12
        :l1i-line 64 :l1d-line 64 :gpr-regs 16 :vector-regs 16
        :ports ("p0" "p1" "p2" "p3"))
       (((:alu :setcc :cmov :adc :lea) 1 0.5 1 "p0 p1")
        ((:shift :shiftx) 1 1.0 1 "p0") (:shiftcl 2 1.0 2 "p0")
        (:imul 3 1.0 1 "p1") (:mulx 5 2.0 2 "p1") (:div32 24 20.0 4 "p0") (:div64 42 36.0 4 "p0")
        ((:bitcnt :bmi) 3 1.0 1 "p1") (:pdep 4 2.0 2 "p1") (:br 1 1.0 1 "p1")
        (:load 3 1.0 1 "p2") (:store 1 1.0 1 "p3") (:crc32 3 1.0 1 "p1")
        (:lock 24 22.0 8 "p0 p1 p2 p3") (:libm 24 18.0 16 "p0 p1")
        ((:cvti2f :cvtf2i) 5 1.0 2 "p0 p1") ((:movx2g :movg2x) 3 1.0 1 "p0")
        (:pause 12 12.0 4 "p0 p1") (:rdtsc 32 32.0 20 "p0 p1") (:rdtscp 40 40.0 24 "p0 p1")
        (:lfence 12 12.0 2 "p0 p1") (:ldmxcsr 10 4.0 2 "p0") (:stmxcsr 10 8.0 2 "p0")
        ((:valu :valu01 :vblend :vpcmpq) 1 0.5 1 "p0 p1")
        ((:vshift :vshuf) 1 1.0 1 "p0") (:vshiftx 2 1.0 2 "p0")
        (:vperm 3 1.0 1 "p0") (:vblendv 2 1.0 2 "p0 p1")
        ((:vmul :vsad) 4 1.0 1 "p0") (:vmulld 6 2.0 2 "p0") (:vmullq 10 3.0 3 "p0")
        ((:vmovmsk :vtest) 3 1.0 1 "p0") ((:vextr :vinsr) 3 1.0 2 "p0")
        (:vpmovx 2 1.0 1 "p0") (:vpmovn 4 2.0 2 "p0") (:vhadd 4 2.0 3 "p0 p1")
        (:vcmpk 3 1.0 1 "p0") (:vfadd 3 1.0 1 "p1") (:vfmul 4 1.0 1 "p0") (:vfma 5 1.0 1 "p0")
        (:vfdivs 16 14.0 1 "p0") (:vfdivd 26 24.0 1 "p0")
        (:vfsqrts 18 16.0 1 "p0") (:vfsqrtd 32 30.0 1 "p0")
        ((:vrcp :vround :vfminmax :vfcmp :vcvt) 3 1.0 1 "p1") (:vcvtw 4 1.0 2 "p0 p1")
        (:vgatherd 20 8.0 8 "p2") (:vgatherq 20 6.0 6 "p2")
        (:vternlog 1 0.5 1 "p0 p1") ((:vpopcnt :vlzcnt) 3 1.0 1 "p0")
        (:vgf2p8 3 1.0 1 "p0") (:pclmul 8 4.0 2 "p0") (:aes 5 1.0 1 "p0")
        (:vcompress 4 2.0 2 "p0") (:kop 1 1.0 1 "p0") (:kmov 3 1.0 1 "p0")
        (:vmpsad 6 2.0 3 "p0 p1") (:vload 4 1.0 1 "p2") (:vstore 1 1.0 1 "p3")
        (:vmaskld 6 2.0 2 "p2") (:vmaskst 4 6.0 4 "p3") (:vbcastg 3 1.0 2 "p0")))
      ;; Intel Core AVX/AVX2/AVX-512 mainstream & server (SNB..DMR, x86-64 v3/v4)
      (x86-intel-core
       (:issue-width 4 :in-order nil :dispatch 4 :rob 224 :sched 97 :mispredict 16
        :l1i-line 64 :l1d-line 64 :gpr-regs 16 :vector-regs 16
        :ports ("p0" "p1" "p2" "p3" "p4" "p5" "p6"))
       (((:alu :setcc) 1 0.25 1 "p0 p1 p5 p6")
        ((:lea :cmov :adc :shift :shiftx :bmi) 1 0.5 1 "p0 p6")
        (:shiftcl 3 1.0 3 "p0 p6") (:imul 3 1.0 1 "p1") (:mulx 4 1.0 2 "p1 p5")
        (:div32 18 8.0 4 "p0") (:div64 26 14.0 4 "p0")
        ((:bitcnt :pdep :crc32) 3 1.0 1 "p1") (:br 1 0.5 1 "p0 p6")
        (:load 4 0.5 1 "p2 p3") (:store 1 1.0 1 "p4")
        (:lock 18 16.0 8 "p0 p1 p2 p3 p4 p5 p6") (:libm 18 12.0 16 "p0 p1 p5 p6")
        (:cvti2f 5 1.0 2 "p1 p5") (:cvtf2i 6 1.0 2 "p0 p1")
        (:movx2g 2 1.0 1 "p0") (:movg2x 2 1.0 1 "p5")
        (:pause 100 100.0 4 "p0 p1 p5 p6") (:rdtsc 24 24.0 20 "p0 p1 p5 p6")
        (:rdtscp 32 32.0 24 "p0 p1 p5 p6") (:lfence 12 12.0 2 "p0 p1 p5 p6")
        (:ldmxcsr 12 2.0 2 "p0 p5") (:stmxcsr 12 8.0 2 "p0 p5")
        ((:valu :vblend :vternlog) 1 0.33 1 "p0 p1 p5")
        ((:valu01 :vpcmpq) 1 0.5 1 "p0 p1")
        (:vshift 1 0.5 1 "p0 p1") (:vshiftx 2 1.0 2 "p0 p5")
        (:vshuf 1 1.0 1 "p5") (:vperm 3 1.0 1 "p5") (:vblendv 2 0.67 2 "p0 p1 p5")
        (:vmul 5 0.5 1 "p0 p1") (:vmulld 10 1.0 2 "p0 p1") (:vmullq 15 1.5 3 "p0 p1")
        (:vsad 3 1.0 1 "p5") (:vmovmsk 2 1.0 1 "p0") (:vtest 2 1.0 2 "p0 p5")
        ((:vextr :vinsr) 3 1.0 2 "p0 p5") (:vpmovx 1 1.0 1 "p5") (:vpmovn 4 1.0 2 "p5")
        (:vhadd 3 2.0 3 "p0 p1 p5") (:vcmpk 3 0.5 1 "p0 p1")
        ((:vfadd :vfmul :vfma) 4 0.5 1 "p0 p1")
        (:vfdivs 11 3.0 1 "p0") (:vfdivd 14 4.0 1 "p0")
        (:vfsqrts 12 3.0 1 "p0") (:vfsqrtd 18 6.0 1 "p0")
        (:vrcp 4 1.0 1 "p0") (:vround 8 1.0 2 "p0 p1")
        ((:vfminmax :vfcmp :vcvt) 4 0.5 1 "p0 p1") (:vcvtw 5 1.0 2 "p0 p5")
        (:vgatherd 18 4.0 5 "p2 p3") (:vgatherq 18 3.0 4 "p2 p3")
        ((:vpopcnt :vlzcnt) 3 1.0 1 "p5") (:vgf2p8 5 0.5 1 "p0 p1")
        (:pclmul 6 1.0 1 "p5") (:aes 4 1.0 1 "p0")
        (:vcompress 3 1.0 1 "p5") (:kop 1 0.5 1 "p0 p5") (:kmov 3 1.0 1 "p0 p5")
        (:vmpsad 4 2.0 2 "p5") (:vload 6 0.5 1 "p2 p3") (:vstore 1 1.0 1 "p4")
        (:vmaskld 7 0.5 2 "p2 p3") (:vmaskst 4 6.0 4 "p4") (:vbcastg 3 1.0 1 "p5")))
      ;; AMD Bulldozer..Zen 6
      (x86-amd-zen
       (:issue-width 6 :in-order nil :dispatch 6 :rob 256 :sched 96 :mispredict 14
        :l1i-line 64 :l1d-line 64 :gpr-regs 16 :vector-regs 16
        :ports ("ALU0" "ALU1" "ALU2" "ALU3" "AGU0" "AGU1" "AGU2" "FP0" "FP1" "FP2" "FP3"))
       (((:alu :bitcnt :bmi) 1 0.25 1 "ALU0 ALU1 ALU2 ALU3")
        ((:lea :shift :shiftx :shiftcl :cmov :setcc :adc :br) 1 0.5 1 "ALU0 ALU1 ALU2 ALU3")
        (:imul 3 1.0 1 "ALU1") (:mulx 4 1.0 2 "ALU1 ALU2")
        (:div32 12 6.0 2 "ALU1") (:div64 15 9.0 2 "ALU1")
        (:pdep 3 1.0 1 "ALU1") (:crc32 3 1.0 1 "ALU1")
        (:load 4 0.33 1 "AGU0 AGU1 AGU2") (:store 1 0.5 1 "AGU1 AGU2")
        (:lock 10 8.0 8 "ALU0 ALU1 ALU2 ALU3") (:libm 18 12.0 16 "ALU0 ALU1 ALU2 ALU3")
        (:cvti2f 4 1.0 2 "FP2 FP3") (:cvtf2i 5 1.0 2 "FP2 FP3")
        ((:movx2g :movg2x) 3 1.0 1 "FP2") (:pause 65 65.0 8 "ALU0 ALU1 ALU2 ALU3")
        (:rdtsc 35 35.0 46 "ALU0 ALU1 ALU2 ALU3") (:rdtscp 65 65.0 46 "ALU0 ALU1 ALU2 ALU3")
        (:lfence 17 17.0 1 "ALU0 ALU1 ALU2 ALU3") (:ldmxcsr 13 2.0 1 "FP0 FP1") (:stmxcsr 13 15.0 2 "FP0 FP1")
        ((:valu :valu01 :vblend :vpcmpq :vternlog) 1 0.25 1 "FP0 FP1 FP2 FP3")
        ((:vshift :vshiftx :vshuf) 1 0.5 1 "FP1 FP2") (:vperm 3 1.0 1 "FP1 FP2")
        (:vblendv 1 0.5 1 "FP0 FP1") ((:vmul :vmulld :vmullq :vsad) 3 0.5 1 "FP0 FP3")
        (:vmovmsk 5 1.0 1 "FP2") (:vtest 4 1.0 2 "FP0 FP2") ((:vextr :vinsr) 4 1.0 2 "FP1 FP2")
        (:vpmovx 1 0.5 1 "FP1 FP2") (:vpmovn 4 2.0 2 "FP1 FP2") (:vhadd 2 1.0 3 "FP0 FP1 FP2 FP3")
        (:vcmpk 3 0.5 1 "FP0 FP3") (:vfadd 3 0.5 1 "FP2 FP3") (:vfmul 3 0.5 1 "FP0 FP1")
        (:vfma 4 0.5 1 "FP0 FP1") (:vfdivs 10 3.0 1 "FP1") (:vfdivd 13 5.0 1 "FP1")
        (:vfsqrts 15 5.0 1 "FP1") (:vfsqrtd 21 9.0 1 "FP1")
        ((:vrcp :vround :vcvt) 3 0.5 1 "FP0 FP1") (:vfminmax 2 0.5 1 "FP0 FP1")
        (:vfcmp 1 0.5 1 "FP0 FP1") (:vcvtw 4 1.0 2 "FP1 FP2")
        (:vgatherd 20 4.0 9 "AGU0 AGU1 AGU2") (:vgatherq 20 3.0 6 "AGU0 AGU1 AGU2")
        ((:vpopcnt :vlzcnt) 2 0.5 1 "FP0 FP1") (:vgf2p8 3 0.5 1 "FP0 FP1")
        (:pclmul 4 1.0 1 "FP0 FP1") (:aes 4 0.5 1 "FP0 FP1")
        (:vcompress 4 2.0 2 "FP1 FP2") (:kop 1 0.5 1 "FP0 FP1") (:kmov 3 1.0 1 "FP2")
        (:vmpsad 4 2.0 3 "FP0 FP1 FP2 FP3") (:vload 7 0.5 1 "AGU0 AGU1 AGU2")
        (:vstore 1 0.5 1 "AGU1 AGU2") (:vmaskld 8 0.5 1 "AGU0 AGU1 AGU2")
        (:vmaskst 1 6.0 4 "AGU1 AGU2") (:vbcastg 4 1.0 2 "FP1 FP2"))))))

(defmacro def-i386-gcc-models (&body specs)
  "Register IA-32 GCC -march/-mtune fallback cost models (:isa :i386, :default nil)."
  `(progn
     ,@(loop for (name base march doc extra-props extra-rows) in specs
             for b = (or (assoc base *i386-gcc-bases*)
                         (error "unknown IA-32 GCC baseline ~S for ~S" base name))
             for props = (x86-gcc-merge-props
                          (second b)
                          (list* :source :gcc :priority :gcc :gcc-fallback t
                                 :gcc-backend "i386" :gcc-arch march :gcc-tune march extra-props))
             for rows = (x86-gcc-merge-rows (third b) extra-rows)
             collect `(defarchcost ,name :isa :i386 :default nil
                        :doc ,doc :props ,props :rows ,rows))))

(defmacro def-x86-gcc-models (&body specs)
  "Register x86-64 GCC -march/-mtune fallback cost models (:isa :x86, :default nil)."
  `(progn
     ,@(loop for (name base march feat-key vec-mode doc extra-props extra-rows) in specs
             for b = (or (assoc base *x86-gcc-bases*)
                         (error "unknown x86-64 GCC baseline ~S for ~S" base name))
             for props = (x86-gcc-merge-props
                          (second b)
                          (list* :source :gcc :priority :gcc :gcc-fallback t
                                 :gcc-backend "i386" :gcc-arch march :gcc-tune march
                                 :features (x86-gcc-feat-list feat-key)
                                 extra-props))
             for base-scaled = (mapcar (lambda (r) (x86-gcc-scale-vec-row r vec-mode))
                                       (x86-gcc-expand-group (third b)))
             for extra-scaled = (mapcar (lambda (r) (x86-gcc-scale-vec-row r vec-mode))
                                        (x86-gcc-expand-group extra-rows))
             for rows = (x86-gcc-merge-rows base-scaled extra-scaled)
             collect `(defarchcost ,name :isa :x86 :default nil
                        :doc ,doc :props ,props :rows ,rows))))

;; ---- IA-32 (32-bit x86) GCC -march= models (22 models; Agner Fog ia32/cost/*.lisp keep priority) ----
(def-i386-gcc-models
  (i386-i386-gcc i386-in-order "i386"
   "Intel 80386 original 32-bit IA-32 core (GCC -march=i386) [GCC16] *(unverified)*"
   (:features ("i386"))
   ((:alu 2 2.0 1 "u") (:load 4 4.0 1 "u") (:store 2 2.0 1 "u") (:imul 22 22.0 1 "u")))
  (i386-i486-gcc i386-in-order "i486"
   "Intel 80486 pipelined IA-32 core (GCC -march=i486; ia32/cost/i486.lisp takes priority) [GCC16] *(unverified)*"
   (:features ("i486"))
   nil)
  (i386-lakemont-gcc i386-in-order "lakemont"
   "Intel Lakemont (Quark) Pentium-ISA 5-stage MCU core without x87 (GCC -march=lakemont) [GCC16] *(unverified)*"
   (:features ("i586"))
   nil)
  (i386-pentium-gcc i586-in-order "pentium"
   "Intel Pentium (P5) dual-issue in-order core (GCC -march=pentium; p5.lisp takes priority) [GCC16] *(unverified)*"
   (:vector-regs 0 :features ("i586"))
   nil)
  (i386-pentium-mmx-gcc i586-in-order "pentium-mmx"
   "Intel Pentium MMX (P55C) dual-issue core with MMX (GCC -march=pentium-mmx) [GCC16] *(unverified)*"
   (:features ("i586" "mmx"))
   nil)
  (i386-winchip-c6-gcc i586-in-order "winchip-c6"
   "IDT WinChip C6 single-issue MMX IA-32 core (GCC -march=winchip-c6) [GCC16] *(unverified)*"
   (:issue-width 1 :features ("i586" "mmx"))
   ((:alu 1 1.0 1 "u")))
  (i386-winchip2-gcc i586-in-order "winchip2"
   "IDT WinChip 2 IA-32 core with MMX and 3DNow! (GCC -march=winchip2) [GCC16] *(unverified)*"
   (:issue-width 1 :features ("i586" "mmx" "3dnow"))
   ((:alu 1 1.0 1 "u")))
  (i386-c3-gcc i586-in-order "c3"
   "VIA C3 (Samuel/Ezra) in-order IA-32 core with MMX/3DNow! (GCC -march=c3) [GCC16] *(unverified)*"
   (:issue-width 1 :features ("i586" "mmx" "3dnow"))
   ((:alu 1 1.0 1 "u")))
  (i386-c3-2-gcc i586-in-order "c3-2"
   "VIA C3-2 (Nehemiah) IA-32 core with CMOV/MMX/SSE (GCC -march=c3-2) [GCC16] *(unverified)*"
   (:features ("i686" "mmx" "sse"))
   nil)
  (i386-geode-gcc i586-in-order "geode"
   "AMD Geode LX low-power embedded IA-32 core with MMX/3DNow! (GCC -march=geode) [GCC16] *(unverified)*"
   (:features ("i586" "mmx" "3dnow"))
   ((:imul 5 2.0 1 "u")))
  (i386-pentiumpro-gcc i686-ooo "pentiumpro"
   "Intel Pentium Pro (P6) 3-wide OoO IA-32 core (GCC -march=pentiumpro; p6.lisp takes priority) [GCC16] *(unverified)*"
   (:vector-regs 0 :features ("i686"))
   nil)
  (i386-pentium2-gcc i686-ooo "pentium2"
   "Intel Pentium II (P6 + MMX) 3-wide OoO IA-32 core (GCC -march=pentium2) [GCC16] *(unverified)*"
   (:features ("i686" "mmx"))
   nil)
  (i386-pentium3-gcc i686-ooo "pentium3"
   "Intel Pentium III (Katmai/Coppermine, P6 + SSE) core (GCC -march=pentium3) [GCC16] *(unverified)*"
   (:features ("i686" "mmx" "sse"))
   nil)
  (i386-pentium-m-gcc i686-ooo "pentium-m"
   "Intel Pentium M (Banias/Dothan, P6 + SSE2) core (GCC -march=pentium-m; pentm.lisp takes priority) [GCC16] *(unverified)*"
   (:features ("i686" "mmx" "sse" "sse2"))
   ((:imul 3 1.0 1 "p0") (:div32 32 30.0 3 "p0 p1")))
  (i386-pentium4-gcc i686-ooo "pentium4"
   "Intel Pentium 4 (Willamette/Northwood NetBurst) core (GCC -march=pentium4; netburst.lisp takes priority) [GCC16] *(unverified)*"
   (:mispredict 20 :rob 126 :features ("i686" "mmx" "sse" "sse2"))
   ((:shift 4 1.0 1 "p0") (:imul 14 4.0 1 "p0") (:div32 66 60.0 3 "p0 p1") (:load 4 1.0 1 "p2")))
  (i386-prescott-gcc i686-ooo "prescott"
   "Intel Pentium 4 Prescott (NetBurst + SSE3) core (GCC -march=prescott; prescott.lisp takes priority) [GCC16] *(unverified)*"
   (:mispredict 31 :rob 126 :features ("i686" "mmx" "sse" "sse2" "sse3"))
   ((:shift 1 0.5 1 "p0 p1") (:imul 10 1.0 1 "p0") (:div32 66 60.0 3 "p0 p1") (:load 4 1.0 1 "p2")))
  (i386-yonah-gcc i686-ooo "yonah"
   "Intel Core Solo/Duo (Yonah, 32-bit + SSE3) core (GCC -march=yonah) [GCC16] *(unverified)*"
   (:features ("i686" "mmx" "sse" "sse2" "sse3"))
   ((:imul 3 1.0 1 "p0") (:div32 30 28.0 3 "p0 p1")))
  (i386-k6-gcc i686-ooo "k6"
   "AMD K6 RISC86 OoO IA-32 core with MMX (GCC -march=k6) [GCC16] *(unverified)*"
   (:issue-width 2 :rob 24 :features ("i586" "mmx"))
   ((:imul 3 2.0 1 "p0") (:fadd 2 2.0 1 "p0") (:fmul 2 2.0 1 "p0")))
  (i386-k6-2-gcc i686-ooo "k6-2"
   "AMD K6-2 RISC86 IA-32 core with MMX/3DNow! (GCC -march=k6-2) [GCC16] *(unverified)*"
   (:issue-width 2 :rob 24 :features ("i586" "mmx" "3dnow"))
   ((:imul 3 2.0 1 "p0") (:fadd 2 2.0 1 "p0") (:fmul 2 2.0 1 "p0")))
  (i386-k6-3-gcc i686-ooo "k6-3"
   "AMD K6-3 RISC86 IA-32 core with on-die L2 (GCC -march=k6-3) [GCC16] *(unverified)*"
   (:issue-width 2 :rob 24 :features ("i586" "mmx" "3dnow"))
   ((:imul 3 2.0 1 "p0") (:fadd 2 2.0 1 "p0") (:fmul 2 2.0 1 "p0")))
  (i386-athlon-gcc i686-ooo "athlon"
   "AMD Athlon (K7) 3-wide OoO IA-32 core with MMX/3DNow! (GCC -march=athlon) [GCC16] *(unverified)*"
   (:rob 72 :features ("i686" "mmx" "3dnow"))
   ((:alu 1 0.33 1 "p0 p1") (:imul 3 1.0 1 "p0") (:fadd 4 1.0 1 "p0") (:fmul 4 1.0 1 "p0")))
  (i386-athlon-xp-gcc i686-ooo "athlon-xp"
   "AMD Athlon XP (K7 + SSE) 3-wide OoO IA-32 core (GCC -march=athlon-xp) [GCC16] *(unverified)*"
   (:rob 72 :features ("i686" "mmx" "3dnow" "sse"))
   ((:alu 1 0.33 1 "p0 p1") (:imul 3 1.0 1 "p0") (:fadd 4 1.0 1 "p0") (:fmul 4 1.0 1 "p0"))))

;; ---- x86-64 GCC -march= models (61 models; ucas src/isa/x86/cost/*.lisp keep priority) ----
(def-x86-gcc-models
  ;; Early x86-64 & psABI levels v1..v4
  (x86-x86-64-gcc x86-early "x86-64" :v1 :sse
   "Generic x86-64-v1 baseline (SSE2, GCC -march=x86-64) [GCC16] *(unverified)*"
   nil nil)
  (x86-x86-64-v2-gcc x86-early "x86-64-v2" :v2 :sse
   "x86-64-v2 psABI level (SSE4.2+POPCNT, GCC -march=x86-64-v2; ucas x86v2 takes priority) [GCC16] *(unverified)*"
   nil nil)
  (x86-x86-64-v3-gcc x86-intel-core "x86-64-v3" :v3 :avx-native
   "x86-64-v3 psABI level (AVX2+FMA+BMI2, GCC -march=x86-64-v3; ucas x86v3 takes priority) [GCC16] *(unverified)*"
   nil nil)
  (x86-x86-64-v4-gcc x86-intel-core "x86-64-v4" :v4 :avx512-native
   "x86-64-v4 psABI level (AVX-512F/BW/DQ/VL/CD, GCC -march=x86-64-v4; ucas x86v4 takes priority) [GCC16] *(unverified)*"
   (:vector-regs 32) nil)
  (x86-k8-gcc x86-early "k8" :v1 :sse
   "AMD K8 (Opteron/Athlon 64) 3-wide OoO x86-64 core (GCC -march=k8) [GCC16] *(unverified)*"
   (:rob 72 :mispredict 12)
   ((:load 3 0.5 1 "p2") (:imul 3 1.0 1 "p1") (:div32 38 38.0 4 "p0") (:div64 70 70.0 4 "p0")))
  (x86-k8-sse3-gcc x86-early "k8-sse3" :sse3 :sse
   "AMD K8 rev E/F (Opteron/Athlon 64 + SSE3) core (GCC -march=k8-sse3) [GCC16] *(unverified)*"
   (:rob 72 :mispredict 12)
   ((:load 3 0.5 1 "p2") (:imul 3 1.0 1 "p1") (:div32 38 38.0 4 "p0") (:div64 70 70.0 4 "p0")))
  (x86-amdfam10-gcc x86-early "amdfam10" :amdfam10 :sse
   "AMD Family 10h (Barcelona/Phenom, 128-bit SSE4a) core (GCC -march=amdfam10) [GCC16] *(unverified)*"
   (:rob 72 :mispredict 12)
   ((:load 3 0.5 1 "p2") (:valu 2 0.33 1 "p0 p1 p5") (:vfadd 4 1.0 1 "p1") (:vfmul 4 1.0 1 "p0")))
  (x86-nocona-gcc x86-early "nocona" :sse3 :sse
   "Intel NetBurst Nocona/Prescott-64 core (GCC -march=nocona; ucas nocona takes priority) [GCC16] *(unverified)*"
   (:rob 126 :mispredict 31)
   ((:imul 10 2.0 1 "p1") (:div32 66 60.0 4 "p0") (:div64 100 90.0 4 "p0")))
  (x86-core2-gcc x86-early "core2" :ssse3 :sse
   "Intel Core 2 (Merom/Penryn) 4-wide OoO core (GCC -march=core2; ucas core2 takes priority) [GCC16] *(unverified)*"
   (:issue-width 4 :dispatch 4 :rob 96)
   ((:load 3 1.0 1 "p2") (:imul 3 1.0 1 "p1")))
  (x86-nehalem-gcc x86-early "nehalem" :v2 :sse
   "Intel Nehalem (Core i7 1st gen, SSE4.2) 4-wide OoO core (GCC -march=nehalem) [GCC16] *(unverified)*"
   (:issue-width 4 :dispatch 4 :rob 128)
   ((:load 4 1.0 1 "p2") (:imul 3 1.0 1 "p1") (:div32 20 12.0 4 "p0") (:div64 34 20.0 4 "p0")))
  (x86-westmere-gcc x86-early "westmere" :wsm :sse
   "Intel Westmere (32nm Nehalem + AES-NI/PCLMUL) core (GCC -march=westmere) [GCC16] *(unverified)*"
   (:issue-width 4 :dispatch 4 :rob 128)
   ((:load 4 1.0 1 "p2") (:aes 6 2.0 1 "p0") (:pclmul 12 8.0 3 "p0")))
  ;; Intel Atom / E-cores & AMD Bobcat/Jaguar
  (x86-bonnell-gcc x86-atom "bonnell" :ssse3 :sse
   "Intel Atom Bonnell dual-issue in-order x86-64 core (GCC -march=bonnell) [GCC16] *(unverified)*"
   (:in-order t :rob 2 :sched 2 :mispredict 13)
   ((:imul 5 1.0 1 "p1") (:div32 50 50.0 4 "p0") (:div64 100 100.0 4 "p0")))
  (x86-silvermont-gcc x86-atom "silvermont" :slm :sse
   "Intel Atom Silvermont 2-wide OoO core (GCC -march=silvermont) [GCC16] *(unverified)*"
   (:rob 32) nil)
  (x86-goldmont-gcc x86-atom "goldmont" :glm :sse
   "Intel Atom Goldmont 3-wide OoO core (GCC -march=goldmont) [GCC16] *(unverified)*"
   (:issue-width 3 :dispatch 3 :rob 64) nil)
  (x86-goldmont-plus-gcc x86-atom "goldmont-plus" :glm :sse
   "Intel Atom Goldmont Plus 4-wide OoO core (GCC -march=goldmont-plus) [GCC16] *(unverified)*"
   (:issue-width 4 :dispatch 4 :rob 102) nil)
  (x86-tremont-gcc x86-atom "tremont" :trm :sse
   "Intel Atom Tremont 6-wide decode OoO core with GFNI (GCC -march=tremont) [GCC16] *(unverified)*"
   (:issue-width 4 :dispatch 4 :rob 208)
   ((:load 3 0.5 1 "p2") (:div32 16 10.0 4 "p0") (:div64 26 16.0 4 "p0")))
  (x86-gracemont-gcc x86-atom "gracemont" :grm :avx-native
   "Intel Gracemont (Alder/Raptor Lake E-core, AVX2+AVX-VNNI) (GCC -march=gracemont) [GCC16] *(unverified)*"
   (:issue-width 5 :dispatch 5 :rob 256)
   ((:alu 1 0.25 1 "p0 p1") (:load 3 0.5 1 "p2") (:vfadd 3 0.5 1 "p1") (:vfmul 4 0.5 1 "p0") (:vfma 4 0.5 1 "p0")))
  (x86-sierraforest-gcc x86-atom "sierraforest" :srf :avx-native
   "Intel Sierra Forest (Crestmont E-core Xeon, AVX2+AVX-IFMA/VNNI) (GCC -march=sierraforest) [GCC16] *(unverified)*"
   (:issue-width 5 :dispatch 5 :rob 256)
   ((:alu 1 0.25 1 "p0 p1") (:load 3 0.5 1 "p2") (:vfadd 3 0.5 1 "p1") (:vfmul 4 0.5 1 "p0") (:vfma 4 0.5 1 "p0")))
  (x86-grandridge-gcc x86-atom "grandridge" :srf :avx-native
   "Intel Grand Ridge (Crestmont E-core network SoC) (GCC -march=grandridge) [GCC16] *(unverified)*"
   (:issue-width 5 :dispatch 5 :rob 256)
   ((:alu 1 0.25 1 "p0 p1") (:load 3 0.5 1 "p2")))
  (x86-clearwaterforest-gcc x86-atom "clearwaterforest" :srf :avx-native
   "Intel Clearwater Forest (Darkmont E-core Xeon) (GCC -march=clearwaterforest) [GCC16] *(unverified)*"
   (:issue-width 6 :dispatch 6 :rob 416)
   ((:alu 1 0.25 1 "p0 p1") (:load 3 0.33 1 "p2") (:vfadd 3 0.5 1 "p1") (:vfmul 4 0.5 1 "p0") (:vfma 4 0.5 1 "p0")))
  (x86-btver1-gcc x86-atom "btver1" :btver1 :sse
   "AMD Bobcat (Family 14h) 2-wide OoO low-power core (GCC -march=btver1) [GCC16] *(unverified)*"
   (:rob 56)
   ((:imul 3 1.0 1 "p1") (:div32 22 18.0 2 "p0") (:div64 38 34.0 2 "p0")))
  (x86-btver2-gcc x86-atom "btver2" :btver2 :avx-split
   "AMD Jaguar (Family 16h, PS4/Xbox One) 2-wide OoO core with 128-bit AVX (GCC -march=btver2) [GCC16] *(unverified)*"
   (:rob 64)
   ((:imul 3 1.0 1 "p1") (:div32 18 14.0 2 "p0") (:div64 34 28.0 2 "p0") (:aes 3 1.0 1 "p0")))
  ;; Intel Core Sandy Bridge..Panther Lake (256-bit AVX/AVX2)
  (x86-sandybridge-gcc x86-intel-core "sandybridge" :snb :avx-split
   "Intel Sandy Bridge 4-wide OoO core with AVX (GCC -march=sandybridge) [GCC16] *(unverified)*"
   (:rob 168 :sched 54)
   ((:vfadd 3 1.0 1 "p1") (:vfmul 5 1.0 1 "p0") (:aes 7 1.0 1 "p0")))
  (x86-ivybridge-gcc x86-intel-core "ivybridge" :ivb :avx-split
   "Intel Ivy Bridge 4-wide OoO core with AVX+F16C (GCC -march=ivybridge) [GCC16] *(unverified)*"
   (:rob 168 :sched 54)
   ((:vfadd 3 1.0 1 "p1") (:vfmul 5 1.0 1 "p0") (:aes 7 1.0 1 "p0")))
  (x86-haswell-gcc x86-intel-core "haswell" :hsw :avx-native
   "Intel Haswell 4-wide OoO core with AVX2+FMA+BMI2 (GCC -march=haswell) [GCC16] *(unverified)*"
   (:rob 192 :sched 60)
   ((:vfadd 3 1.0 1 "p1") (:vfmul 5 0.5 1 "p0 p1") (:vfma 5 0.5 1 "p0 p1") (:aes 7 1.0 1 "p0")))
  (x86-broadwell-gcc x86-intel-core "broadwell" :bdw :avx-native
   "Intel Broadwell 4-wide OoO core with ADX+faster FMA/MUL (GCC -march=broadwell) [GCC16] *(unverified)*"
   (:rob 192 :sched 60)
   ((:vfadd 3 1.0 1 "p1") (:vfmul 3 0.5 1 "p0 p1") (:vfma 5 0.5 1 "p0 p1") (:aes 7 1.0 1 "p0")))
  (x86-skylake-gcc x86-intel-core "skylake" :bdw :avx-native
   "Intel Skylake client core (GCC -march=skylake; ucas skl takes priority) [GCC16] *(unverified)*"
   (:rob 224 :sched 97) nil)
  (x86-alderlake-gcc x86-intel-core "alderlake" :adl :avx-native
   "Intel Alder Lake Golden Cove P-core (GCC -march=alderlake; ucas glc takes priority) [GCC16] *(unverified)*"
   (:issue-width 6 :dispatch 6 :rob 512 :sched 160)
   ((:alu 1 0.2 1 "p0 p1 p5 p6") (:load 5 0.33 1 "p2 p3") (:store 1 0.5 1 "p4")
    (:div32 14 4.0 2 "p0") (:div64 16 5.0 2 "p0") (:aes 3 0.5 1 "p0 p1")))
  (x86-raptorlake-gcc x86-intel-core "raptorlake" :adl :avx-native
   "Intel Raptor Lake Raptor Cove P-core (GCC -march=raptorlake; ucas rpl takes priority) [GCC16] *(unverified)*"
   (:issue-width 6 :dispatch 6 :rob 512 :sched 160)
   ((:alu 1 0.2 1 "p0 p1 p5 p6") (:load 5 0.33 1 "p2 p3") (:store 1 0.5 1 "p4")
    (:div32 14 4.0 2 "p0") (:div64 16 5.0 2 "p0") (:aes 3 0.5 1 "p0 p1")))
  (x86-meteorlake-gcc x86-intel-core "meteorlake" :adl :avx-native
   "Intel Meteor Lake Redwood Cove P-core (GCC -march=meteorlake) [GCC16] *(unverified)*"
   (:issue-width 6 :dispatch 6 :rob 512 :sched 160)
   ((:alu 1 0.2 1 "p0 p1 p5 p6") (:load 5 0.33 1 "p2 p3") (:store 1 0.5 1 "p4")
    (:div32 14 4.0 2 "p0") (:div64 16 5.0 2 "p0")))
  (x86-arrowlake-gcc x86-intel-core "arrowlake" :arl :avx-native
   "Intel Arrow Lake Lion Cove P-core (GCC -march=arrowlake) [GCC16] *(unverified)*"
   (:issue-width 8 :dispatch 8 :rob 576 :sched 200)
   ((:alu 1 0.17 1 "p0 p1 p5 p6") (:load 4 0.33 1 "p2 p3") (:store 1 0.5 1 "p4")
    (:div32 12 4.0 2 "p0") (:div64 15 5.0 2 "p0") (:vfadd 2 0.33 1 "p0 p1 p5")))
  (x86-arrowlake-s-gcc x86-intel-core "arrowlake-s" :arl :avx-native
   "Intel Arrow Lake-S desktop Lion Cove P-core (GCC -march=arrowlake-s) [GCC16] *(unverified)*"
   (:issue-width 8 :dispatch 8 :rob 576 :sched 200)
   ((:alu 1 0.17 1 "p0 p1 p5 p6") (:load 4 0.33 1 "p2 p3") (:store 1 0.5 1 "p4")
    (:div32 12 4.0 2 "p0") (:div64 15 5.0 2 "p0") (:vfadd 2 0.33 1 "p0 p1 p5")))
  (x86-lunarlake-gcc x86-intel-core "lunarlake" :arl :avx-native
   "Intel Lunar Lake Lion Cove mobile P-core (GCC -march=lunarlake) [GCC16] *(unverified)*"
   (:issue-width 8 :dispatch 8 :rob 576 :sched 200)
   ((:alu 1 0.17 1 "p0 p1 p5 p6") (:load 4 0.33 1 "p2 p3") (:store 1 0.5 1 "p4")
    (:div32 12 4.0 2 "p0") (:div64 15 5.0 2 "p0") (:vfadd 2 0.33 1 "p0 p1 p5")))
  (x86-pantherlake-gcc x86-intel-core "pantherlake" :arl :avx-native
   "Intel Panther Lake Cougar Cove P-core (GCC -march=pantherlake) [GCC16] *(unverified)*"
   (:issue-width 8 :dispatch 8 :rob 576 :sched 200)
   ((:alu 1 0.17 1 "p0 p1 p5 p6") (:load 4 0.33 1 "p2 p3") (:store 1 0.5 1 "p4")
    (:div32 12 4.0 2 "p0") (:div64 15 5.0 2 "p0") (:vfadd 2 0.33 1 "p0 p1 p5")))
  ;; Intel Xeon / Core AVX-512 (KNL..Diamond Rapids)
  (x86-knl-gcc x86-atom "knl" :knl :avx512-native
   "Intel Knights Landing (Xeon Phi, 2-wide Silvermont+512-bit AVX-512) (GCC -march=knl) [GCC16] *(unverified)*"
   (:vector-regs 32 :rob 72)
   ((:vfma 6 0.5 1 "p0 p1") (:vfadd 6 0.5 1 "p0 p1") (:vfmul 6 0.5 1 "p0 p1")))
  (x86-knm-gcc x86-atom "knm" :knl :avx512-native
   "Intel Knights Mill (Xeon Phi, AVX-512+4FMAPS/4VNNIW) (GCC -march=knm) [GCC16] *(unverified)*"
   (:vector-regs 32 :rob 72)
   ((:vfma 6 0.5 1 "p0 p1") (:vfadd 6 0.5 1 "p0 p1") (:vfmul 6 0.5 1 "p0 p1")))
  (x86-skylake-avx512-gcc x86-intel-core "skylake-avx512" :skx :avx512-native
   "Intel Skylake-SP Xeon AVX-512 core (GCC -march=skylake-avx512; ucas skx takes priority) [GCC16] *(unverified)*"
   (:vector-regs 32) nil)
  (x86-cascadelake-gcc x86-intel-core "cascadelake" :clx :avx512-native
   "Intel Cascade Lake Xeon AVX-512+VNNI core (GCC -march=cascadelake) [GCC16] *(unverified)*"
   (:vector-regs 32) nil)
  (x86-cooperlake-gcc x86-intel-core "cooperlake" :clx :avx512-native
   "Intel Cooper Lake Xeon AVX-512+BF16 core (GCC -march=cooperlake) [GCC16] *(unverified)*"
   (:vector-regs 32) nil)
  (x86-cannonlake-gcc x86-intel-core "cannonlake" :cnl :avx512-split
   "Intel Cannon Lake Palm Cove AVX-512+VBMI core (GCC -march=cannonlake) [GCC16] *(unverified)*"
   (:vector-regs 32) nil)
  (x86-icelake-client-gcc x86-intel-core "icelake-client" :icl :avx512-native
   "Intel Ice Lake Client Sunny Cove 5-wide OoO AVX-512 core (GCC -march=icelake-client) [GCC16] *(unverified)*"
   (:issue-width 5 :dispatch 5 :rob 352 :vector-regs 32)
   ((:load 5 0.5 1 "p2 p3") (:store 1 0.5 1 "p4") (:div32 14 5.0 2 "p0") (:div64 16 6.0 2 "p0")))
  (x86-icelake-server-gcc x86-intel-core "icelake-server" :icl :avx512-native
   "Intel Ice Lake Server Sunny Cove Xeon AVX-512 core (GCC -march=icelake-server) [GCC16] *(unverified)*"
   (:issue-width 5 :dispatch 5 :rob 352 :vector-regs 32)
   ((:load 5 0.5 1 "p2 p3") (:store 1 0.5 1 "p4") (:div32 14 5.0 2 "p0") (:div64 16 6.0 2 "p0")))
  (x86-tigerlake-gcc x86-intel-core "tigerlake" :icl :avx512-native
   "Intel Tiger Lake Willow Cove 5-wide OoO AVX-512 core (GCC -march=tigerlake) [GCC16] *(unverified)*"
   (:issue-width 5 :dispatch 5 :rob 352 :vector-regs 32)
   ((:load 5 0.5 1 "p2 p3") (:store 1 0.5 1 "p4") (:div32 14 5.0 2 "p0") (:div64 16 6.0 2 "p0")))
  (x86-rocketlake-gcc x86-intel-core "rocketlake" :icl :avx512-native
   "Intel Rocket Lake Cypress Cove 5-wide OoO AVX-512 core (GCC -march=rocketlake) [GCC16] *(unverified)*"
   (:issue-width 5 :dispatch 5 :rob 352 :vector-regs 32)
   ((:load 5 0.5 1 "p2 p3") (:store 1 0.5 1 "p4") (:div32 14 5.0 2 "p0") (:div64 16 6.0 2 "p0")))
  (x86-sapphirerapids-gcc x86-intel-core "sapphirerapids" :spr :avx512-native
   "Intel Sapphire Rapids Golden Cove Xeon AVX-512+AMX core (GCC -march=sapphirerapids) [GCC16] *(unverified)*"
   (:issue-width 6 :dispatch 6 :rob 512 :vector-regs 32)
   ((:alu 1 0.2 1 "p0 p1 p5 p6") (:load 5 0.33 1 "p2 p3") (:store 1 0.5 1 "p4")
    (:div32 14 4.0 2 "p0") (:div64 16 5.0 2 "p0") (:aes 3 0.5 1 "p0 p1")))
  (x86-emeraldrapids-gcc x86-intel-core "emeraldrapids" :spr :avx512-native
   "Intel Emerald Rapids Raptor Cove Xeon AVX-512+AMX core (GCC -march=emeraldrapids) [GCC16] *(unverified)*"
   (:issue-width 6 :dispatch 6 :rob 512 :vector-regs 32)
   ((:alu 1 0.2 1 "p0 p1 p5 p6") (:load 5 0.33 1 "p2 p3") (:store 1 0.5 1 "p4")
    (:div32 14 4.0 2 "p0") (:div64 16 5.0 2 "p0") (:aes 3 0.5 1 "p0 p1")))
  (x86-graniterapids-gcc x86-intel-core "graniterapids" :gnr :avx512-native
   "Intel Granite Rapids Redwood Cove Xeon AVX-512+AMX-FP16 core (GCC -march=graniterapids) [GCC16] *(unverified)*"
   (:issue-width 6 :dispatch 6 :rob 512 :vector-regs 32)
   ((:alu 1 0.2 1 "p0 p1 p5 p6") (:load 5 0.33 1 "p2 p3") (:store 1 0.5 1 "p4")
    (:div32 13 4.0 2 "p0") (:div64 15 5.0 2 "p0") (:aes 3 0.5 1 "p0 p1")))
  (x86-graniterapids-d-gcc x86-intel-core "graniterapids-d" :gnr :avx512-native
   "Intel Granite Rapids-D edge Xeon AVX-512+AMX-COMPLEX core (GCC -march=graniterapids-d) [GCC16] *(unverified)*"
   (:issue-width 6 :dispatch 6 :rob 512 :vector-regs 32)
   ((:alu 1 0.2 1 "p0 p1 p5 p6") (:load 5 0.33 1 "p2 p3") (:store 1 0.5 1 "p4")
    (:div32 13 4.0 2 "p0") (:div64 15 5.0 2 "p0")))
  (x86-diamondrapids-gcc x86-intel-core "diamondrapids" :dmr :avx512-native
   "Intel Diamond Rapids Panther Cove Xeon APX+AVX10.2 core (GCC -march=diamondrapids) [GCC16] *(unverified)*"
   (:issue-width 8 :dispatch 8 :rob 576 :gpr-regs 32 :vector-regs 32)
   ((:alu 1 0.17 1 "p0 p1 p5 p6") (:load 4 0.33 1 "p2 p3") (:store 1 0.5 1 "p4")
    (:div32 12 4.0 2 "p0") (:div64 15 5.0 2 "p0")))
  ;; AMD Bulldozer..Zen 6 & Zhaoxin
  (x86-bdver1-gcc x86-amd-zen "bdver1" :bdver1 :avx-split
   "AMD Bulldozer (Family 15h) CMT module with AVX/XOP/FMA4 (GCC -march=bdver1) [GCC16] *(unverified)*"
   (:issue-width 4 :dispatch 4 :rob 128 :mispredict 20)
   ((:alu 1 0.5 1 "ALU0 ALU1") (:imul 4 2.0 1 "ALU1") (:div32 28 24.0 2 "ALU1")
    (:div64 44 40.0 2 "ALU1") (:vfadd 5 1.0 1 "FP0") (:vfmul 5 1.0 1 "FP0") (:vfma 6 1.0 1 "FP0")))
  (x86-bdver2-gcc x86-amd-zen "bdver2" :bdver2 :avx-split
   "AMD Piledriver (Family 15h) CMT module with FMA3+BMI+TBM (GCC -march=bdver2) [GCC16] *(unverified)*"
   (:issue-width 4 :dispatch 4 :rob 128 :mispredict 20)
   ((:alu 1 0.5 1 "ALU0 ALU1") (:imul 4 2.0 1 "ALU1") (:div32 24 20.0 2 "ALU1")
    (:div64 40 36.0 2 "ALU1") (:vfadd 5 1.0 1 "FP0") (:vfmul 5 1.0 1 "FP0") (:vfma 6 1.0 1 "FP0")))
  (x86-bdver3-gcc x86-amd-zen "bdver3" :bdver2 :avx-split
   "AMD Steamroller (Family 15h) dual-decode CMT module (GCC -march=bdver3) [GCC16] *(unverified)*"
   (:issue-width 4 :dispatch 4 :rob 128 :mispredict 18)
   ((:alu 1 0.5 1 "ALU0 ALU1") (:div32 22 18.0 2 "ALU1") (:div64 38 34.0 2 "ALU1")))
  (x86-bdver4-gcc x86-amd-zen "bdver4" :bdver4 :avx-split
   "AMD Excavator (Family 15h) CMT module with AVX2+BMI2 (GCC -march=bdver4) [GCC16] *(unverified)*"
   (:issue-width 4 :dispatch 4 :rob 128 :mispredict 18)
   ((:alu 1 0.5 1 "ALU0 ALU1") (:div32 20 16.0 2 "ALU1") (:div64 36 32.0 2 "ALU1")))
  (x86-znver1-gcc x86-amd-zen "znver1" :zen1 :avx-split
   "AMD Zen 1 (Family 17h) core (GCC -march=znver1; ucas znver1 takes priority) [GCC16] *(unverified)*"
   (:rob 192 :mispredict 19)
   ((:pdep 18 18.0 8 "ALU1") (:vfma 5 0.5 1 "FP0 FP1")))
  (x86-znver2-gcc x86-amd-zen "znver2" :zen2 :avx-native
   "AMD Zen 2 (Family 17h, 256-bit AVX2) core (GCC -march=znver2; ucas znver2 takes priority) [GCC16] *(unverified)*"
   (:rob 224 :mispredict 16)
   ((:pdep 18 18.0 8 "ALU1") (:vfma 5 0.5 1 "FP0 FP1")))
  (x86-znver3-gcc x86-amd-zen "znver3" :zen3 :avx-native
   "AMD Zen 3 (Family 19h, fast PDEP/PEXT) core (GCC -march=znver3; ucas znver3 takes priority) [GCC16] *(unverified)*"
   (:rob 256 :mispredict 14) nil)
  (x86-znver4-gcc x86-amd-zen "znver4" :zen4 :avx512-split
   "AMD Zen 4 (Family 19h, double-pumped AVX-512) core (GCC -march=znver4; ucas znver4 takes priority) [GCC16] *(unverified)*"
   (:rob 320 :mispredict 13 :vector-regs 32) nil)
  (x86-znver5-gcc x86-amd-zen "znver5" :zen5 :avx512-native
   "AMD Zen 5 (Family 1Ah, native 512-bit AVX-512) core (GCC -march=znver5; ucas znver5 takes priority) [GCC16] *(unverified)*"
   (:issue-width 8 :dispatch 8 :rob 448 :mispredict 12 :vector-regs 32)
   ((:alu 1 0.19 1 "ALU0 ALU1 ALU2 ALU3") (:imul 3 0.5 1 "ALU0 ALU1")))
  (x86-znver6-gcc x86-amd-zen "znver6" :zen6 :avx512-native
   "AMD Zen 6 (Family 1Ah+, AVX10.2/FP16) wide OoO core (GCC -march=znver6) [GCC16] *(unverified)*"
   (:issue-width 8 :dispatch 8 :rob 512 :mispredict 12 :vector-regs 32)
   ((:alu 1 0.17 1 "ALU0 ALU1 ALU2 ALU3") (:imul 3 0.5 1 "ALU0 ALU1") (:div32 10 5.0 2 "ALU1") (:div64 12 7.0 2 "ALU1")))
  (x86-lujiazui-gcc x86-early "lujiazui" :wsm :sse
   "Zhaoxin Lujiazui (KX-6000) 4-wide OoO x86-64 core (GCC -march=lujiazui) [GCC16] *(unverified)*"
   (:issue-width 4 :dispatch 4) nil)
  (x86-yongfeng-gcc x86-intel-core "yongfeng" :bdw :avx-native
   "Zhaoxin Yongfeng (KH-40000) 4-wide OoO AVX2 server core (GCC -march=yongfeng) [GCC16] *(unverified)*"
   (:rob 192) nil)
  (x86-shijidadao-gcc x86-intel-core "shijidadao" :bdw :avx-native
   "Zhaoxin Shijidadao (KX-7000) wide OoO AVX2 core (GCC -march=shijidadao) [GCC16] *(unverified)*"
   (:rob 256) nil))
