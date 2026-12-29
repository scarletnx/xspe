;;;; fpnan.lisp - LoongArch scalar FP special cases: NaN operands, zeros, FCSR0 and its traps.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Worked by hand from the rules of [QEMU] target/loongarch/tcg/fpu_helper.c
;;;; (float_2nan_prop_s_ab, float_3nan_prop_s_cab, float_infzeronan_dnan_never,
;;;; update_fcsr0_mask) and fpu/softfloat-parts.c.inc, not from the description.
;;;; FCSR0: Cause 28:24, Flags 20:16, RM 9:8, Enables 4:0, each V Z O U I.

(in-package :isa.loongarch)

;; (instruction bits f1 f2 f3 fcsr0-before result fcsr0-after): $f0 is the destination
(defparameter *la-fpnan-cases*
  '(;; the first signalling operand comes before an earlier quiet one, and becomes quiet
    ("fadd.s $f0, $f1, $f2" 32 #x7FC01234 #x7F800001 0 0 #x7FC00001 #x10100000)
    ("fadd.s $f0, $f1, $f2" 32 #xFFC01234 #x3F800000 0 0 #xFFC01234 0)
    ("fsub.s $f0, $f1, $f2" 32 #x3F800000 #x7FC00005 0 0 #x7FC00005 0)
    ("fmul.d $f0, $f1, $f2" 64 #x7FF8000000000001 #x7FF8000000000002 0 0 #x7FF8000000000001 0)
    ("fdiv.d $f0, $f1, $f2" 64 #xFFF0000000000001 #x7FF0000000000002 0 0 #xFFF8000000000001 #x10100000)
    ;; inf - inf: the positive quiet NaN; Cause is of this operation, Flags stay
    ("fsub.s $f0, $f1, $f2" 32 #x7F800000 #x7F800000 0 #x01010000 #x7FC00000 #x10110000)
    ;; the addend's NaN first; inf * 0 is invalid whatever the addend
    ("fmadd.s $f0, $f1, $f2, $f3" 32 #x7FC00001 #x7FC00002 #x7FC00003 0 #x7FC00003 0)
    ("fmadd.s $f0, $f1, $f2, $f3" 32 #x7FC00001 #x7F800002 #x7FC00003 0 #x7FC00002 #x10100000)
    ("fmadd.s $f0, $f1, $f2, $f3" 32 #x7F800000 #x00000000 #x7FC00055 0 #x7FC00055 #x10100000)
    ;; neither negation touches a NaN
    ("fmsub.s $f0, $f1, $f2, $f3" 32 #x3F800000 #x3F800000 #xFFC00007 0 #xFFC00007 0)
    ("fnmadd.s $f0, $f1, $f2, $f3" 32 #x7F800000 #x00000000 #x3F800000 0 #x7FC00000 #x10100000)
    ;; -(1 * 1 + -1) = -(+0) = -0; -(1 * 1 - 1) the same
    ("fnmadd.s $f0, $f1, $f2, $f3" 32 #x3F800000 #x3F800000 #xBF800000 0 #x80000000 0)
    ("fnmsub.d $f0, $f1, $f2, $f3" 64 #x3FF0000000000000 #x3FF0000000000000 #x3FF0000000000000 0
     #x8000000000000000 0)
    ;; the negation follows the rounding: 1 + 2^-24 up is 1 + 2^-23, so -(1 + 2^-23)
    ("fnmadd.s $f0, $f1, $f2, $f3" 32 #x3F800000 #x3F800000 #x33800000 #x200 #xBF800001 #x01010200)
    ;; maxNum: a quiet NaN gives the number, two the first, a signalling one a NaN; Cause is cleared
    ("fmax.s $f0, $f1, $f2" 32 #x7FC00001 #x3F800000 0 #x1F000000 #x3F800000 0)
    ("fmax.s $f0, $f1, $f2" 32 #x7FC00001 #x7FC00002 0 0 #x7FC00001 0)
    ("fmin.s $f0, $f1, $f2" 32 #x3F800000 #x7F800001 0 0 #x7FC00001 #x10100000)
    ("fmax.d $f0, $f1, $f2" 64 #x8000000000000000 0 0 0 0 0)
    ("fmaxa.s $f0, $f1, $f2" 32 #xC0000000 #x40000000 0 0 #x40000000 0)
    ("fmina.s $f0, $f1, $f2" 32 #xC0000000 #x40000000 0 0 #xC0000000 0)
    ("fsqrt.d $f0, $f1" 64 #xFFF8000000000005 0 0 0 #xFFF8000000000005 0)
    ("fsqrt.d $f0, $f1" 64 #xBFF0000000000000 0 0 0 #x7FF8000000000000 #x10100000)
    ("frecip.s $f0, $f1" 32 #x80000000 0 0 0 #xFF800000 #x08080000)
    ("frsqrt.s $f0, $f1" 32 #x7F800003 0 0 0 #x7FC00003 #x10100000)
    ("frint.s $f0, $f1" 32 #x3FC00000 0 0 0 #x40000000 #x01010000)
    ("frint.s $f0, $f1" 32 #xFF800009 0 0 0 #xFFC00009 #x10100000)
    ;; logB: 2^-149, the least number, gives -149; zero -inf and a division by zero; a negative number invalid
    ("flogb.s $f0, $f1" 32 #x00000001 0 0 0 #xC3150000 0)
    ("flogb.s $f0, $f1" 32 #x80000000 0 0 0 #xFF800000 #x08080000)
    ("flogb.s $f0, $f1" 32 #xC1000000 0 0 0 #x7FC00000 #x10100000)
    ("flogb.d $f0, $f1" 64 #x40F0000000000000 0 0 0 #x4030000000000000 0)
    ("fscaleb.s $f0, $f1, $f2" 32 #x7F800001 1 0 0 #x7FC00001 #x10100000)
    ("fscaleb.s $f0, $f1, $f2" 32 #x3F800000 #x7FFFFFFF 0 0 #x7F800000 #x05050000)
    ;; a NaN keeps its sign and top payload bits across formats: 0x4000020000000 >> 29 = 0x200001
    ("fcvt.s.d $f0, $f1" 32 #x7FF4000020000000 0 0 0 #x7FE00001 #x10100000)
    ("fcvt.d.s $f0, $f1" 64 #xFFC00001 0 0 0 #xFFF8000020000000 0)
    ("ftintrz.w.s $f0, $f1" 32 #x7FC00000 0 0 0 0 #x10100000)
    ("ftintrz.w.s $f0, $f1" 32 #xCF800000 0 0 0 #x80000000 #x10100000)))

(let ((ok t))
  (flet ((check (label got want)
           (unless (eql got want)
             (setq ok nil)
             (format t "FAIL ~A: got ~X want ~X~%" label got want))))
    (dolist (c *la-fpnan-cases*)
      (destructuring-bind (line bits f1 f2 f3 before want after) c
        (let ((cpu (make-loongarch)))
          (setf (aref (loongarch-f cpu) 1) f1 (aref (loongarch-f cpu) 2) f2 (aref (loongarch-f cpu) 3) f3
                (loongarch-fcsr cpu) before)
          (la-exec cpu (la-asm line))
          (check (format nil "~A ~X ~X ~X" line f1 f2 f3) (ldb (byte bits 0) (aref (loongarch-f cpu) 0)) want)
          (check (format nil "~A ~X ~X ~X fcsr" line f1 f2 f3) (loongarch-fcsr cpu) after)
          (check (format nil "~A exc" line) (loongarch-exc cpu) +exc-none+))))

    ;; comparisons: the condition's bits are less 2, equal 4, unordered 8, less or greater 16; bit 0 signals
    (loop for (fcond a b want fcsr exc)
            in `((8 #x7FC00000 #x3F800000 1 0 0)            ; cun, a quiet NaN: true, no exception
                 (9 #x7FC00000 #x3F800000 1 #x10100000 0)   ; sun: invalid
                 (4 #x7F800001 #x3F800000 0 #x10100000 0)   ; ceq, a signalling NaN
                 (16 #x7FC00000 #x3F800000 0 0 0)           ; cne is ordered here
                 (24 #x7FC00000 #x3F800000 1 0 0)           ; cune
                 (20 #x3F800000 #x3F800000 1 0 0)           ; cor
                 (12 #x3F800000 #x3F800000 1 0 0)           ; cueq
                 (18 #x3F800000 #x3F800000 0 0 ,+exc-illegal+)) ; reserved
          do (let ((cpu (make-loongarch)))
               (setf (aref (loongarch-f cpu) 1) a (aref (loongarch-f cpu) 2) b)
               (la-exec cpu (la-asm (format nil "fcmp.cond.s $fcc2, $f1, $f2, ~D" fcond)))
               (check (format nil "fcmp ~D" fcond) (aref (loongarch-fcc cpu) 2) want)
               (check (format nil "fcmp ~D fcsr" fcond) (loongarch-fcsr cpu) fcsr)
               (check (format nil "fcmp ~D exc" fcond) (loongarch-exc cpu) exc)))

    ;; Enables.V: inf - inf traps; Cause tells it, Flags and the destination stay
    (let ((cpu (make-loongarch)))
      (setf (aref (loongarch-f cpu) 1) #x7F800000 (aref (loongarch-f cpu) 0) 77 (loongarch-fcsr cpu) #x10)
      (la-exec cpu (la-asm "fsub.s $f0, $f1, $f1"))
      (check "trap exc" (loongarch-exc cpu) +exc-fpe+)
      (check "trap fcsr" (loongarch-fcsr cpu) #x10000010)
      (check "trap fd" (aref (loongarch-f cpu) 0) 77)))
  (format t "~A (LoongArch FP special cases verified)~%" (if ok "PASS" "FAIL"))
  (unless ok (error "loongarch_fpnan failed")))
