;;;; fpval.lisp - LoongArch floating-point results and flags, shared by the scalar and vector instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Each operation is two functions of its operands' bits for each format:
;;;; its value (LA-FP op fmt args...) and the core float flags it raises
;;;; (LA-FPF op fmt args...). The scalar instructions of fpu.lisp call them
;;;; once, the LSX and LASX ones of vecfp.lisp once for each element.
;;;;
;;;; [LAREF] Vol. 1 v1.10 chapter 3 gives the operations; the NaN rules are
;;;; those of [QEMU] target/loongarch/tcg/fpu_helper.c (restore_fp_status):
;;;; the first signalling operand, else the first quiet one, its quiet bit
;;;; set and its payload kept; a fused multiply-add looks at its addend
;;;; first; infinity times zero raises invalid whatever the addend is, and
;;;; gives the addend when that is a NaN; an invalid operation on numbers
;;;; gives the positive quiet NaN with no payload.

(in-package :isa.loongarch)

(deffloat-mode loongarch :fcsr
  :formats (:f32 :f64)
  :control (fcsr (rm 8 2))
  :rounding (:rne :rtz :rup :rdn :field (8 2) :codes (:rne :rtz :rup :rdn))
  :nan-rule :snan-first
  :default-nan :core
  :snan :quieted
  :tininess :after
  :exceptions (:slot fcsr
               :sticky ((:invalid 20) (:divzero 19) (:overflow 18) (:underflow 17) (:inexact 16))
               :traps (0 4))
  :inf-nan :ieee
  :denormals :ieee
  :fused t
  :fma-nan-order (:addend :first :second))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun la-fp-name (op fmt flags)
    (intern (format nil "LA-~A-~A~A" fmt op (if flags "-FLAGS" "")) :isa.loongarch))

  (defun la-fp-type (arg fmt)
    (cond ((string= arg "RM") '(unsigned-byte 8))
          ((string= arg "FCOND") '(unsigned-byte 8))
          ((string= arg "N") '(signed-byte 64))
          ((eq fmt :f32) '(unsigned-byte 32))
          (t '(unsigned-byte 64)))))

(defmacro la-fp (op fmt &rest args) `(,(la-fp-name op fmt nil) ,@args))
(defmacro la-fpf (op fmt &rest args) `(,(la-fp-name op fmt t) ,@args))

(defmacro def-la-fp (op args doc value flags)
  "The value and flags functions of OP in both formats; in their bodies FMT is the format, ONE is 1.0,
   SCALE-LIMIT an exponent step past every finite number of it."
  `(progn
     ,@(loop for fmt in '(:f32 :f64)
             for names = `((fmt . ,fmt)
                           (one . ,(if (eq fmt :f32) #x3F800000 #x3FF0000000000000))
                           (scale-limit . ,(if (eq fmt :f32) 2048 8192)))
             for decl = `(declare ,@(loop for a in args collect `(type ,(la-fp-type a fmt) ,a))
                                  (ignorable ,@args))
             collect `(defun-in-place ,(la-fp-name op fmt nil) ,args ,doc ,decl ,(sublis names value))
             collect `(defun-in-place ,(la-fp-name op fmt t) ,args
                        ,(format nil "~A: the core float flags" doc) ,decl ,(sublis names flags)))))

;;; ---- NaN operands ---------------------------------------------------------

(defmacro la-nan2 (fmt a b)
  "the NaN of an operation on A and B, one of them a NaN"
  `(fquiet ,fmt (if (fsnan-p ,fmt ,a) ,a
                    (if (fsnan-p ,fmt ,b) ,b
                        (if (fnan-p ,fmt ,a) ,a ,b)))))

(defmacro la-nan3 (fmt a b c)
  "the NaN of a fused multiply-add A * B + C, one of them a NaN: C first"
  `(fquiet ,fmt (if (fsnan-p ,fmt ,c) ,c
                    (if (fsnan-p ,fmt ,a) ,a
                        (if (fsnan-p ,fmt ,b) ,b
                            (if (fnan-p ,fmt ,c) ,c
                                (if (fnan-p ,fmt ,a) ,a ,b)))))))

;;; ---- Arithmetic ([LAREF] 3.2.1.1) -----------------------------------------

(defmacro def-la-fp-bin (op core doc)
  `(def-la-fp ,op (rm a b) ,doc
     (if (or (fnan-p fmt a) (fnan-p fmt b)) (la-nan2 fmt a b) (,core fmt rm a b))
     (fflags ,core fmt rm a b)))

(def-la-fp-bin add fadd "A + B")
(def-la-fp-bin sub fsub "A - B")
(def-la-fp-bin mul fmul "A * B")
(def-la-fp-bin div fdiv "A / B")

;;; ---- Fused multiply-add ([LAREF] 3.2.1.2) ---------------------------------
;;;
;;; The addend's sign is flipped before the operation, the result's after its
;;; rounding; neither touches a NaN operand.

(defmacro def-la-fp-fma (op neg-c neg-r doc)
  (let ((c (if neg-c '(fneg fmt c) 'c)))
    `(def-la-fp ,op (rm a b c) ,doc
       (if (or (fnan-p fmt a) (fnan-p fmt b) (fnan-p fmt c))
           (la-nan3 fmt a b c)
           ,(if neg-r
                `(let ((r (ffma fmt rm a b ,c)))
                   (if (fnan-p fmt r) r (fneg fmt r)))
                `(ffma fmt rm a b ,c)))
       (logior (fflags ffma fmt rm a b ,c)
               (if (or (and (finf-p fmt a) (fzero-p fmt b))
                       (and (fzero-p fmt a) (finf-p fmt b)))
                   1 0)))))

(def-la-fp-fma madd nil nil "A * B + C")
(def-la-fp-fma msub t nil "A * B - C")
(def-la-fp-fma nmadd nil t "-(A * B + C)")
(def-la-fp-fma nmsub t t "-(A * B - C)")

;;; ---- Minimum and maximum ([LAREF] 3.2.1.3) --------------------------------
;;;
;;; IEEE 754-2008 minNum and maxNum, and minNumMag and maxNumMag: a quiet NaN
;;; gives the other operand, a signalling one a NaN.

(defmacro def-la-fp-minmax (op number doc)
  "NUMBER: the result for two numbers A and B"
  `(def-la-fp ,op (a b) ,doc
     (if (and (fnan-p fmt a) (not (fsnan-p fmt a)) (not (fnan-p fmt b))) b
         (if (and (fnan-p fmt b) (not (fsnan-p fmt b)) (not (fnan-p fmt a))) a
             (if (or (fnan-p fmt a) (fnan-p fmt b)) (la-nan2 fmt a b) ,number)))
     (if (or (fsnan-p fmt a) (fsnan-p fmt b)) 1 0)))

(def-la-fp-minmax max (fmax fmt a b) "the greater of A and B")
(def-la-fp-minmax min (fmin fmt a b) "the lesser of A and B")
(def-la-fp-minmax maxa
  (if (= (flt fmt (fabs fmt b) (fabs fmt a)) 1) a
      (if (= (flt fmt (fabs fmt a) (fabs fmt b)) 1) b (fmax fmt a b)))
  "the one of A and B of the greater magnitude")
(def-la-fp-minmax mina
  (if (= (flt fmt (fabs fmt a) (fabs fmt b)) 1) a
      (if (= (flt fmt (fabs fmt b) (fabs fmt a)) 1) b (fmin fmt a b)))
  "the one of A and B of the lesser magnitude")

;;; ---- Roots, reciprocals, integral values ([LAREF] 3.2.1.4, 3.2.2) ---------

(def-la-fp sqrt (rm a) "the square root of A"
  (if (fnan-p fmt a) (fquiet fmt a) (fsqrt fmt rm a))
  (fflags fsqrt fmt rm a))

(def-la-fp recip (rm a) "1 / A"
  (if (fnan-p fmt a) (fquiet fmt a) (fdiv fmt rm one a))
  (fflags fdiv fmt rm one a))

;; two roundings and the flags of both: [QEMU] helper_frsqrt_s
(def-la-fp rsqrt (rm a) "1 / the square root of A"
  (if (fnan-p fmt a) (fquiet fmt a) (fdiv fmt rm one (fsqrt fmt rm a)))
  (logior (fflags fsqrt fmt rm a) (fflags fdiv fmt rm one (fsqrt fmt rm a))))

(def-la-fp rint (rm a) "A rounded to an integral value"
  (if (fnan-p fmt a) (fquiet fmt a) (fround-int fmt rm a))
  (fflags fround-int fmt rm a))

;;; ---- Exponent, class ([LAREF] 3.2.1.5-6) ----------------------------------

(def-la-fp scaleb (rm a n) "A * 2^N"
  (if (fnan-p fmt a) (fquiet fmt a)
      (if (or (finf-p fmt a) (fzero-p fmt a)) a
          (let ((e (cond ((> n scale-limit) scale-limit) ((< n (- scale-limit)) (- scale-limit)) (t n))))
            (fround-parts fmt rm (fsign fmt a) (+ (funit-exp fmt a) e) (fsig fmt a)))))
  (if (fnan-p fmt a) (if (fsnan-p fmt a) 1 0)
      (if (or (finf-p fmt a) (fzero-p fmt a)) 0
          (let ((e (cond ((> n scale-limit) scale-limit) ((< n (- scale-limit)) (- scale-limit)) (t n))))
            (fflags fround-parts fmt rm (fsign fmt a) (+ (funit-exp fmt a) e) (fsig fmt a))))))

;; [LAREF] says IEEE logB; the instruction gives a negative number the invalid operation of a
;; logarithm ([QEMU] helper_flogb_s, floor(log2 A); GCC's logb takes FABS first for that reason,
;; https://gcc.gnu.org/pipermail/gcc-patches/2022-November/605458.html)
(def-la-fp logb (a) "the unbiased exponent of A, as a number"
  (cond ((fnan-p fmt a) (fquiet fmt a))
        ((fzero-p fmt a) (finfinity fmt 1))
        ((= (fsign fmt a) 1) (fdefault-nan fmt))
        ((finf-p fmt a) (finfinity fmt 0))
        (t (int-to-f fmt 0 (+ (funit-exp fmt a) (- 63 (clz 64 (fsig fmt a)))))))
  (cond ((fnan-p fmt a) (if (fsnan-p fmt a) 1 0))
        ((fzero-p fmt a) 2)
        ((= (fsign fmt a) 1) 1)
        (t 0)))

(def-la-fp class (a) "the class of A, one bit of ten ([LAREF] 3.2.1.6)"
  (cond ((fsnan-p fmt a) #x001)
        ((fnan-p fmt a) #x002)
        ((finf-p fmt a) (if (= (fsign fmt a) 1) #x004 #x040))
        ((fzero-p fmt a) (if (= (fsign fmt a) 1) #x020 #x200))
        ((fsubnormal-p fmt a) (if (= (fsign fmt a) 1) #x010 #x100))
        (t (if (= (fsign fmt a) 1) #x008 #x080)))
  0)

;;; ---- Comparisons ([LAREF] 3.2.1.7) ----------------------------------------
;;;
;;; The condition field: bit 0 asks for a signalling comparison; of the rest,
;;; bit 1 is less, bit 2 equal, bit 3 unordered, bit 4 less or greater. The
;;; conditions no name is given to are reserved.

(defmacro la-fcond-p (fcond)
  "is FCOND one of the 22 defined conditions? ([QEMU] trans_fcmp.c.inc, get_fcmp_flags)"
  `(= (bit-at #x15FF (bit-field ,fcond 1 4)) 1))

(def-la-fp cmp (fcond a b) "does FCOND hold between A and B: 1 or 0"
  (logior (logand (bit-at fcond 1) (flt fmt a b))
          (logand (bit-at fcond 2) (feq fmt a b))
          (logand (bit-at fcond 3) (funord fmt a b))
          (logand (bit-at fcond 4) (logior (flt fmt a b) (flt fmt b a))))
  (if (or (fsnan-p fmt a) (fsnan-p fmt b)
          (and (= (bit-at fcond 0) 1) (= (funord fmt a b) 1)))
      1 0))

;;; ---- Conversions ([LAREF] 3.2.2) ------------------------------------------

(defmacro la-fcvt (to from rm a)
  "A of format FROM in format TO: a NaN keeps its sign and the top bits of its payload, quiet"
  (flet ((total (f) (ecase f (:f16 16) (:f32 32) (:f64 64)))
         (frac (f) (ecase f (:f16 10) (:f32 23) (:f64 52))))
    (let* ((p (1- (min (frac to) (frac from)))) ; the payload both hold, below the quiet bit
           (v (gensym "V")))
      `(let ((,v ,a))
         (if (fnan-p ,from ,v)
             (logior (ash (bit-at ,v ,(1- (total from))) ,(1- (total to)))
                     ,(ash (1- (ash 1 (- (total to) (frac to)))) (1- (frac to)))
                     (ash (bit-field ,v ,(- (frac from) 1 p) ,p) ,(- (frac to) 1 p)))
             (fcvt ,to ,from ,rm ,v))))))

(defmacro la-fcvt-flags (to from rm a) `(fflags fcvt ,to ,from ,rm ,a))

(defmacro la-ftint (bits signed fmt rm a)
  "A as an integer of BITS bits, rounded in RM and saturated; 0 for a NaN"
  `(wrap ,bits (fcvt-to-int ,fmt ,rm ,a ,(if signed (- (ash 1 (1- bits))) 0)
                            ,(1- (ash 1 (if signed (1- bits) bits))))))

(defmacro la-ftint-flags (bits signed fmt rm a)
  `(fflags fcvt-to-int ,fmt ,rm ,a ,(if signed (- (ash 1 (1- bits))) 0)
           ,(1- (ash 1 (if signed (1- bits) bits)))))
