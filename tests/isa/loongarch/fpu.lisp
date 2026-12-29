;;;; fpu.lisp - LoongArch single- and double-precision FPU semantics tests.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.loongarch)

(let ((ok t))
  (flet ((check (label got want)
           (unless (eql got want)
             (setq ok nil)
             (format t "FAIL ~A: got ~X want ~X~%" label got want)))
         (run1 (cpu word)
           (setf (loongarch-npc cpu) (+ (loongarch-pc cpu) 4))
           (la-exec cpu word)
           (setf (loongarch-pc cpu) (loongarch-npc cpu))))

    (let ((cpu (make-loongarch)))
      ;; Single-precision arithmetic: 3.5 + 1.25 = 4.75, fmadd(2.0, 3.0, 4.0) = 10.0
      (setf (aref (loongarch-f cpu) 1) (f32-bits 3.5)
            (aref (loongarch-f cpu) 2) (f32-bits 1.25))
      (run1 cpu (la-asm "fadd.s $f0, $f1, $f2"))
      (check "fadd.s" (wrap 32 (aref (loongarch-f cpu) 0)) (f32-bits 4.75))
      (run1 cpu (la-asm "fsub.s $f0, $f1, $f2"))
      (check "fsub.s" (wrap 32 (aref (loongarch-f cpu) 0)) (f32-bits 2.25))
      (setf (aref (loongarch-f cpu) 1) (f32-bits 2.0)
            (aref (loongarch-f cpu) 2) (f32-bits 3.0)
            (aref (loongarch-f cpu) 3) (f32-bits 4.0))
      (run1 cpu (la-asm "fmadd.s $f0, $f1, $f2, $f3"))
      (check "fmadd.s" (wrap 32 (aref (loongarch-f cpu) 0)) (f32-bits 10.0))
      (run1 cpu (la-asm "fnmadd.s $f0, $f1, $f2, $f3"))
      (check "fnmadd.s" (wrap 32 (aref (loongarch-f cpu) 0)) (f32-bits -10.0))
      (run1 cpu (la-asm "fnmsub.s $f0, $f1, $f2, $f3"))
      (check "fnmsub.s" (wrap 32 (aref (loongarch-f cpu) 0)) (f32-bits -2.0))

      ;; Double-precision sqrt, recip, rsqrt, fscaleb, flogb
      (setf (aref (loongarch-f cpu) 1) (f64-bits 16.0d0))
      (run1 cpu (la-asm "fsqrt.d $f0, $f1"))
      (check "fsqrt.d" (aref (loongarch-f cpu) 0) (f64-bits 4.0d0))
      (run1 cpu (la-asm "frsqrt.d $f0, $f1"))
      (check "frsqrt.d" (aref (loongarch-f cpu) 0) (f64-bits 0.25d0))
      (run1 cpu (la-asm "frecip.d $f0, $f1"))
      (check "frecip.d" (aref (loongarch-f cpu) 0) (f64-bits 0.0625d0))
      (run1 cpu (la-asm "flogb.d $f0, $f1"))
      (check "flogb.d" (aref (loongarch-f cpu) 0) (f64-bits 4.0d0))
      (setf (aref (loongarch-f cpu) 2) 3) ; scale by 2^3 -> 16 * 8 = 128
      (run1 cpu (la-asm "fscaleb.d $f0, $f1, $f2"))
      (check "fscaleb.d" (aref (loongarch-f cpu) 0) (f64-bits 128.0d0))

      ;; fmaxa / fmina: |-5.0| > |3.0|
      (setf (aref (loongarch-f cpu) 1) (f32-bits -5.0)
            (aref (loongarch-f cpu) 2) (f32-bits 3.0))
      (run1 cpu (la-asm "fmaxa.s $f0, $f1, $f2"))
      (check "fmaxa.s" (wrap 32 (aref (loongarch-f cpu) 0)) (f32-bits -5.0))
      (run1 cpu (la-asm "fmina.s $f0, $f1, $f2"))
      (check "fmina.s" (wrap 32 (aref (loongarch-f cpu) 0)) (f32-bits 3.0))

      ;; fclass.s ([LAREF] 3.2.1.6 bit positions)
      (setf (aref (loongarch-f cpu) 1) #x7F800001) ; sNaN
      (run1 cpu (la-asm "fclass.s $f0, $f1"))
      (check "fclass-snan" (wrap 32 (aref (loongarch-f cpu) 0)) #x001)
      (setf (aref (loongarch-f cpu) 1) #x7FC00000) ; qNaN
      (run1 cpu (la-asm "fclass.s $f0, $f1"))
      (check "fclass-qnan" (wrap 32 (aref (loongarch-f cpu) 0)) #x002)
      (setf (aref (loongarch-f cpu) 1) #x80000000) ; -0.0
      (run1 cpu (la-asm "fclass.s $f0, $f1"))
      (check "fclass-neg0" (wrap 32 (aref (loongarch-f cpu) 0)) #x020)
      (setf (aref (loongarch-f cpu) 1) (f32-bits 1.0)) ; +normal
      (run1 cpu (la-asm "fclass.s $f0, $f1"))
      (check "fclass-pnorm" (wrap 32 (aref (loongarch-f cpu) 0)) #x080)

      ;; fcmp.cond.d + fsel + bceqz/bcnez
      ;; fcond: 2=clt, 4=ceq, 8=cun
      (setf (aref (loongarch-f cpu) 1) (f64-bits 1.5d0)
            (aref (loongarch-f cpu) 2) (f64-bits 2.5d0))
      (run1 cpu (la-asm "fcmp.cond.d $fcc3, $f1, $f2, 2"))
      (check "fcmp-clt" (aref (loongarch-fcc cpu) 3) 1)
      (run1 cpu (la-asm "fsel $f4, $f1, $f2, $fcc3"))
      (check "fsel-true" (aref (loongarch-f cpu) 4) (f64-bits 2.5d0))
      (setf (loongarch-pc cpu) #x1000)
      (run1 cpu (la-asm "bcnez $fcc3, 16"))
      (check "bcnez-taken" (loongarch-pc cpu) #x1010)

      ;; Conversions: fcvt, ffint, ftintrm/rp/rz/rne, frint
      (setf (aref (loongarch-f cpu) 1) (f64-bits -2.7d0))
      (run1 cpu (la-asm "ftintrm.w.d $f0, $f1"))
      (check "ftintrm" (wrap 32 (aref (loongarch-f cpu) 0)) #xFFFFFFFD) ; -3
      (run1 cpu (la-asm "ftintrp.w.d $f0, $f1"))
      (check "ftintrp" (wrap 32 (aref (loongarch-f cpu) 0)) #xFFFFFFFE) ; -2
      (run1 cpu (la-asm "ftintrz.w.d $f0, $f1"))
      (check "ftintrz" (wrap 32 (aref (loongarch-f cpu) 0)) #xFFFFFFFE) ; -2
      (run1 cpu (la-asm "ftintrne.w.d $f0, $f1"))
      (check "ftintrne" (wrap 32 (aref (loongarch-f cpu) 0)) #xFFFFFFFD) ; -3
      (run1 cpu (la-asm "frint.d $f0, $f1"))
      (check "frint.d" (aref (loongarch-f cpu) 0) (f64-bits -3.0d0))
      (setf (aref (loongarch-f cpu) 1) #xFFFFFFFFFFFFFFF6) ; -10
      (run1 cpu (la-asm "ffint.d.l $f0, $f1"))
      (check "ffint.d.l" (aref (loongarch-f cpu) 0) (f64-bits -10.0d0))

      ;; fnmadd negates the rounded sum: -(1 * 1 + -1) is -0, not (-1 * 1) - -1 = +0 ([LAREF] 3.2.1.2)
      (setf (aref (loongarch-f cpu) 1) (f64-bits 1d0) (aref (loongarch-f cpu) 2) (f64-bits -1d0))
      (run1 cpu (la-asm "fnmadd.d $f3, $f1, $f1, $f2"))
      (check "fnmadd-zero" (aref (loongarch-f cpu) 3) #x8000000000000000)
      ;; movgr2fr.w + movgr2frh.w assemble a 64-bit double from two 32-bit GPRs
      (setf (aref (loongarch-r cpu) 4) #x00000000
            (aref (loongarch-r cpu) 5) #x400921FB)
      (run1 cpu (la-asm "movgr2fr.w $f6, $r4"))
      (run1 cpu (la-asm "movgr2frh.w $f6, $r5"))
      (check "movgr2fr-pair" (aref (loongarch-f cpu) 6) #x400921FB00000000)
      (run1 cpu (la-asm "movfrh2gr.s $r7, $f6"))
      (check "movfrh2gr.s" (aref (loongarch-r cpu) 7) #x400921FB)

      ;; FCSR0..FCSR3 views (RM=1=RZ -> #x100)
      (setf (aref (loongarch-r cpu) 4) #x00000100)
      (run1 cpu (la-asm "movgr2fcsr $fcsr3, $r4"))
      (run1 cpu (la-asm "movfcsr2gr $r5, $fcsr3"))
      (check "fcsr3-rm" (aref (loongarch-r cpu) 5) #x00000100)
      (setf (aref (loongarch-f cpu) 1) (f64-bits 2.9d0))
      (run1 cpu (la-asm "ftint.w.d $f0, $f1"))
      (check "ftint-rz" (wrap 32 (aref (loongarch-f cpu) 0)) 2)))

  (format t "~A (LoongArch FPU semantics verified)~%" (if ok "PASS" "FAIL"))
  (unless ok (error "loongarch_fpu failed")))
