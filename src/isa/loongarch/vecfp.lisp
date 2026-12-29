;;;; vecfp.lisp - LSX and LASX floating-point arithmetic, conversions and comparisons.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Sources: vec.lisp's header; the elements' results, flags and NaN rules are
;;;; fpval.lisp's. FCSR0 after a vector instruction: Cause has the exceptions of
;;;; all its elements together and Flags gains them, unless Enables traps one:
;;;; then the whole destination stays and the exception is raised ([QEMU]'s
;;;; helpers check element by element and may have written those before it).

(in-package :isa.loongarch)

(defmacro la-flags-of (n (i) flags)
  "the core float flags FLAGS gives for each I below N, together"
  `(logior ,@(loop for e below n collect `(let ((,i ,e)) (declare (ignorable ,i)) ,flags))))

(defmacro def-la-vfp (name params doc w n value flags)
  "The instruction NAME and its LASX twin on the vectors PARAMS, RM the rounding mode of FCSR0: element I of
   128 bits, one of N of W bits, is VALUE and raises FLAGS"
  (let* ((fn (la-vec-symbol "LV-" name)) (fl (la-vec-symbol fn "-FLAGS"))
         (types `((rm (unsigned-byte 8)) ,@(loop for p in params collect (list p (la-vec-type p)))))
         (lo (la-vec-args params 'vr)) (hi (la-vec-args params 'xrh)))
    `(progn
       (defsemantics loongarch ,fn ,types ,doc (vlanes-le ,w ,n (i) ,value))
       (defsemantics loongarch ,fl ,types ,(format nil "~A: the core float flags" doc) (la-flags-of ,n (i) ,flags))
       (defla ,name (:doc ,doc)
         (let ((rm (la-rm-code cpu)))
           (la-fp-commit (,fl cpu rm ,@lo)
             (set-reg vr vd (,fn cpu rm ,@lo)))))
       (defla ,(la-vec-symbol "X" name) (:doc ,doc)
         (let ((rm (la-rm-code cpu)))
           (la-fp-commit (logior (,fl cpu rm ,@lo) (,fl cpu rm ,@hi))
             (la-set-xr vd (,fn cpu rm ,@lo) (,fn cpu rm ,@hi))))))))

;;; ---- Arithmetic: each element as the scalar instruction ([LAREF] 3.2.1) ---

(defmacro def-la-vfp-op (stem op rm params doc)
  "STEM.S and STEM.D: OP of fpval.lisp on the elements of PARAMS"
  `(progn
     ,@(loop for (suffix fmt w) in '((".S" :f32 32) (".D" :f64 64))
             for args = `(,@(when rm '(rm)) ,@(loop for p in params collect `(la-u ,w ,p i)))
             collect `(def-la-vfp ,(la-vec-symbol stem suffix) ,params ,(format nil "~A (~A)" doc suffix) ,w ,(floor 128 w)
                        (la-fp ,op ,fmt ,@args) (la-fpf ,op ,fmt ,@args)))))

(def-la-vfp-op vfadd add t (j k) "FP Add")
(def-la-vfp-op vfsub sub t (j k) "FP Subtract")
(def-la-vfp-op vfmul mul t (j k) "FP Multiply")
(def-la-vfp-op vfdiv div t (j k) "FP Divide")
(def-la-vfp-op vfmadd madd t (j k a) "FP Fused Multiply-Add")
(def-la-vfp-op vfmsub msub t (j k a) "FP Fused Multiply-Subtract")
(def-la-vfp-op vfnmadd nmadd t (j k a) "FP Fused Negated Multiply-Add")
(def-la-vfp-op vfnmsub nmsub t (j k a) "FP Fused Negated Multiply-Subtract")
(def-la-vfp-op vfmax max nil (j k) "FP Maximum")
(def-la-vfp-op vfmin min nil (j k) "FP Minimum")
(def-la-vfp-op vfmaxa maxa nil (j k) "FP Maximum Magnitude")
(def-la-vfp-op vfmina mina nil (j k) "FP Minimum Magnitude")
(def-la-vfp-op vflogb logb nil (j) "FP Extract Unbiased Exponent")
(def-la-vfp-op vfsqrt sqrt t (j) "FP Square Root")
(def-la-vfp-op vfrecip recip t (j) "FP Reciprocal")
(def-la-vfp-op vfrsqrt rsqrt t (j) "FP Reciprocal Square Root")
;; the estimates as the scalar ones: the rounded quotient ([QEMU] trans_vec.c.inc, vfrecipe_s)
(def-la-vfp-op vfrecipe recip t (j) "FP Reciprocal Estimate")
(def-la-vfp-op vfrsqrte rsqrt t (j) "FP Reciprocal Square Root Estimate")
(def-la-vfp-op vfrint rint t (j) "FP Round to Integral")

;; the class touches no flag ([QEMU] vec_helper.c, FCLASS)
(defmacro def-la-vfclass ()
  `(progn
     ,@(loop for (set fmt w) in '((:s :f32 32) (:d :f64 64))
             collect `(def-la-vec vfclass ,(if (eq set :s) :fs :fd) (j) "FP Classify"
                        (vlanes-le ,w ,(floor 128 w) (i) (la-fp class ,fmt (la-u ,w j i)))))))
(eval-when (:compile-toplevel :load-toplevel :execute)
  (push '(:fs (".S" 32)) *la-lane-sets*)
  (push '(:fd (".D" 64)) *la-lane-sets*))
(def-la-vfclass)

;;; ---- Conversions ----------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *la-round-suffixes* '(("" rm "")
                                       ("RM" 4 ", Down") ("RP" 3 ", Up") ("RZ" 2 ", toward Zero") ("RNE" 0 ", to Nearest"))
    "(suffix, the core's rounding code or RM for FCSR0's, words) of the conversions that name their rounding"))

(defmacro def-la-vfrint ()
  `(progn
     ,@(loop for (r code words) in (rest *la-round-suffixes*)
             append (loop for (suffix fmt w) in '((".S" :f32 32) (".D" :f64 64))
                          collect `(def-la-vfp ,(la-vec-symbol "VFRINT" r suffix) (j)
                                     ,(format nil "FP Round to Integral~A (~A)" words suffix)
                                     ,w ,(floor 128 w)
                                     (la-fp rint ,fmt ,code (la-u ,w j i))
                                     (la-fpf rint ,fmt ,code (la-u ,w j i)))))))
(def-la-vfrint)

;; one element of the result from one of the source: the low half's for L, the high half's for H
(def-la-vfp vfcvtl.s.h (j) "Convert the Low Half to Single" 32 4
  (la-fcvt :f32 :f16 rm (la-u 16 j i)) (la-fcvt-flags :f32 :f16 rm (la-u 16 j i)))
(def-la-vfp vfcvth.s.h (j) "Convert the High Half to Single" 32 4
  (la-fcvt :f32 :f16 rm (la-u 16 j (+ i 4))) (la-fcvt-flags :f32 :f16 rm (la-u 16 j (+ i 4))))
(def-la-vfp vfcvtl.d.s (j) "Convert the Low Half to Double" 64 2
  (la-fcvt :f64 :f32 rm (la-u 32 j i)) (la-fcvt-flags :f64 :f32 rm (la-u 32 j i)))
(def-la-vfp vfcvth.d.s (j) "Convert the High Half to Double" 64 2
  (la-fcvt :f64 :f32 rm (la-u 32 j (+ i 2))) (la-fcvt-flags :f64 :f32 rm (la-u 32 j (+ i 2))))

;; K's elements narrowed into the low half, J's into the high one
(defmacro la-2src (w i)
  "wide element I of the pair J, K: K's below J's"
  (let ((n (floor 128 w)))
    `(la-u ,w (if (< ,i ,n) k j) (mod ,i ,n))))

(def-la-vfp vfcvt.h.s (j k) "Convert Single to Half" 16 8
  (la-fcvt :f16 :f32 rm (la-2src 32 i)) (la-fcvt-flags :f16 :f32 rm (la-2src 32 i)))
(def-la-vfp vfcvt.s.d (j k) "Convert Double to Single" 32 4
  (la-fcvt :f32 :f64 rm (la-2src 64 i)) (la-fcvt-flags :f32 :f64 rm (la-2src 64 i)))
(def-la-vfp vffint.s.l (j k) "Convert Signed Doublewords to Single" 32 4
  (int-to-f :f32 rm (sext 64 (la-2src 64 i))) (fflags int-to-f :f32 rm (sext 64 (la-2src 64 i))))

(defmacro def-la-vftint ()
  `(progn
     ,@(loop for (r code words) in *la-round-suffixes*
             for name = (lambda (x) (la-vec-symbol "VFTINT" r x))
             collect `(def-la-vfp ,(funcall name ".W.S") (j) ,(format nil "Convert Single to Signed Word~A" words) 32 4
                        (la-ftint 32 t :f32 ,code (la-u 32 j i)) (la-ftint-flags 32 t :f32 ,code (la-u 32 j i)))
             collect `(def-la-vfp ,(funcall name ".L.D") (j) ,(format nil "Convert Double to Signed Doubleword~A" words) 64 2
                        (la-ftint 64 t :f64 ,code (la-u 64 j i)) (la-ftint-flags 64 t :f64 ,code (la-u 64 j i)))
             collect `(def-la-vfp ,(funcall name ".W.D") (j k) ,(format nil "Convert Double to Signed Word~A" words) 32 4
                        (la-ftint 32 t :f64 ,code (la-2src 64 i)) (la-ftint-flags 32 t :f64 ,code (la-2src 64 i)))
             append (loop for (half off half-words) in '(("L" 0 "Low") ("H" 2 "High"))
                          collect `(def-la-vfp ,(funcall name (format nil "~A.L.S" half)) (j)
                                     ,(format nil "Convert the ~A Singles to Signed Doubleword~A" half-words words) 64 2
                                     (la-ftint 64 t :f32 ,code (la-u 32 j (+ i ,off)))
                                     (la-ftint-flags 64 t :f32 ,code (la-u 32 j (+ i ,off)))))
             when (member r '("" "RZ") :test #'string=)
               append `((def-la-vfp ,(funcall name ".WU.S") (j)
                          ,(format nil "Convert Single to Unsigned Word~A" words) 32 4
                          (la-ftint 32 nil :f32 ,code (la-u 32 j i)) (la-ftint-flags 32 nil :f32 ,code (la-u 32 j i)))
                        (def-la-vfp ,(funcall name ".LU.D") (j)
                          ,(format nil "Convert Double to Unsigned Doubleword~A" words) 64 2
                          (la-ftint 64 nil :f64 ,code (la-u 64 j i)) (la-ftint-flags 64 nil :f64 ,code (la-u 64 j i)))))))
(def-la-vftint)

(defmacro def-la-vffint (name doc w fmt get sw off)
  "element I from the integer GET reads of SW bits at I + OFF"
  (let ((x `(,get ,sw j (+ i ,off))))
    `(def-la-vfp ,name (j) ,doc ,w ,(floor 128 w) (int-to-f ,fmt rm ,x) (fflags int-to-f ,fmt rm ,x))))
(def-la-vffint vffint.s.w "Convert Signed Word to Single" 32 :f32 la-s 32 0)
(def-la-vffint vffint.s.wu "Convert Unsigned Word to Single" 32 :f32 la-u 32 0)
(def-la-vffint vffint.d.l "Convert Signed Doubleword to Double" 64 :f64 la-s 64 0)
(def-la-vffint vffint.d.lu "Convert Unsigned Doubleword to Double" 64 :f64 la-u 64 0)
(def-la-vffint vffintl.d.w "Convert the Low Signed Words to Double" 64 :f64 la-s 32 0)
(def-la-vffint vffinth.d.w "Convert the High Signed Words to Double" 64 :f64 la-s 32 2)

;;; ---- Comparisons: ones or zeros in each element ---------------------------

(defmacro def-la-vfcmp (suffix fmt w)
  (let* ((name (la-vec-symbol "VFCMP.COND" suffix)) (fn (la-vec-symbol "LV-" name)) (fl (la-vec-symbol fn "-FLAGS"))
         (n (floor 128 w))
         (types '((fcond (unsigned-byte 8)) (j (unsigned-byte 128)) (k (unsigned-byte 128)))))
    `(progn
       (defsemantics loongarch ,fn ,types "Compare: ones where the condition holds"
         (vlanes-le ,w ,n (i) (if (= (la-fp cmp ,fmt fcond (la-u ,w j i) (la-u ,w k i)) 1) ,(ones w) 0)))
       (defsemantics loongarch ,fl ,types "Compare: the core float flags"
         (la-flags-of ,n (i) (la-fpf cmp ,fmt fcond (la-u ,w j i) (la-u ,w k i))))
       (defla ,name (:doc "FP Compare")
         (if (la-fcond-p fcond)
             (la-fp-commit (,fl cpu fcond (reg vr vj) (reg vr vk))
               (set-reg vr vd (,fn cpu fcond (reg vr vj) (reg vr vk))))
             (raise :illegal)))
       (defla ,(la-vec-symbol "X" name) (:doc "FP Compare")
         (if (la-fcond-p fcond)
             (la-fp-commit (logior (,fl cpu fcond (reg vr vj) (reg vr vk)) (,fl cpu fcond (reg xrh vj) (reg xrh vk)))
               (la-set-xr vd (,fn cpu fcond (reg vr vj) (reg vr vk)) (,fn cpu fcond (reg xrh vj) (reg xrh vk))))
             (raise :illegal))))))
(def-la-vfcmp ".S" :f32 32)
(def-la-vfcmp ".D" :f64 64)
