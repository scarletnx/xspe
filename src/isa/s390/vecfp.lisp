;;;; vecfp.lisp - z/Architecture vector floating-point instructions: short, long and extended BFP elements.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; From [ZPOP] chapter 24 ("Vector Floating-Point Instructions"); QEMU's
;;;; vec_fpu_helper.c ([QEMUS390V]) was read as the second source. The arithmetic
;;;; is bfp128.lisp's; here are the elements, the modifiers and the
;;;; exceptions.
;;;;
;;;; The exceptions of all elements are ORed into the FPC's flags. One whose
;;;; mask is one suppresses the instruction, sets no flag, and gives a
;;;; vector-processing exception that names the leftmost such element (24-1).

(in-package :isa.s390)

;;; ---- Elements, modes, exceptions ----------------------------------------------

(defun bfp-get (v fmt i)
  "element I of V, of the format's width"
  (declare (type (unsigned-byte 128) v) (type (unsigned-byte 4) fmt) (type (unsigned-byte 3) i))
  (case fmt (2 (lane-be 32 v (wrap 2 i))) (3 (lane-be 64 v (wrap 1 i))) (t v)))
(defun bfp-put (r fmt i x)
  "R, whose element I is zero, with X there"
  (declare (type (unsigned-byte 128) r x) (type (unsigned-byte 4) fmt) (type (unsigned-byte 3) i))
  (case fmt (2 (logior r (wrap 128 (ash x (- 96 (* 32 i)))))) (3 (logior r (wrap 128 (ash x (- 64 (* 64 i)))))) (t x)))

(defun bfp-fpc-mode (fpc)
  "bfp-round's mode for the FPC's bits 29-31: nearest, zero, up, down, and 7 to prepare for shorter precision (4 to 6
   are not assigned, and no instruction leaves them there: nearest)"
  (declare (type (unsigned-byte 32) fpc))
  (case (logand fpc 7) (1 2) (2 3) (3 4) (7 5) (t 0)))
(defmacro fpc-mode () `(bfp-fpc-mode (s390-fpc cpu)))
(defmacro m-mode (m)
  "the mode that a rounding modifier gives: 0 the FPC's, 1 nearest ties away, 3 shorter precision, 4 nearest ties to
   even, 5 zero, 6 up, 7 down; the others are specification exceptions"
  `(case ,m (0 (fpc-mode)) (1 1) (3 5) (4 0) (5 2) (6 3) (7 4) (t (raise :specification) 0)))

(defmacro bfp-trap (flags vix)
  "the exceptions FLAGS of element VIX whose FPC mask is one: the first of invalid, division by zero, overflow,
   underflow (of a tiny result, exact or not) and inexact is taken"
  (let ((f (gensym "F")) (m (gensym "M")))
    `(let ((,f ,flags) (,m (ash (s390-fpc cpu) -27)))
       (declare (type (unsigned-byte 6) ,f) (type (unsigned-byte 5) ,m))
       (cond ((= (logand (bit-at ,f 0) (bit-at ,m 4)) 1) (raise-vector ,vix 1))
             ((= (logand (bit-at ,f 1) (bit-at ,m 3)) 1) (raise-vector ,vix 2))
             ((= (logand (bit-at ,f 2) (bit-at ,m 2)) 1) (raise-vector ,vix 3))
             ((= (logand (bit-at ,f 5) (bit-at ,m 1)) 1) (raise-vector ,vix 4))
             ((= (logand (bit-at ,f 4) (bit-at ,m 0)) 1) (raise-vector ,vix 5))))))
(defmacro bfp-set-flags (flags)
  "FLAGS into the FPC's bits 8-12: invalid, division by zero, overflow, underflow, inexact"
  `(setf (s390-fpc cpu)
         (logior (s390-fpc cpu) (ash (bit-at ,flags 0) 23) (ash (bit-at ,flags 1) 22) (ash (bit-at ,flags 2) 21)
                 (ash (bit-at ,flags 3) 20) (ash (bit-at ,flags 4) 19))))

(defmacro bfp-each ((i count) (&key (vix i) (to i) (fmt 'fmt)) word &body after)
  "V1 made of WORD (bfp128.lisp's) for each I below COUNT, put as element TO of the format FMT; the others zeros. VIX
   is the element that an exception names. AFTER, with R the result, comes before the write"
  `(let ((r 0) (fl 0))
     (declare (type (unsigned-byte 128) r) (type (unsigned-byte 6) fl))
     (dotimes (,i ,count)
       (let ((w ,word))
         (declare (type (unsigned-byte 256) w))
         (bfp-trap (bfp-flags w) ,vix)
         (setq fl (logior fl (bfp-flags w)) r (bfp-put r ,fmt ,to (wrap 128 w)))))
     (bfp-set-flags fl)
     ,@after
     (vout r1 r)))

(defmacro fp-form ((single-field other-bits) &body body)
  "BODY for the format M7, 2 to 4 (short, long, extended): SINGLE-FIELD's bit 0 (value 8) takes element 0 alone, its
   bits OTHER-BITS are reserved. N is the number of elements, A and B the second and third operands"
  `(progn
     (spec-unless (and (>= m7 2) (<= m7 4) (= (logand ,single-field ,other-bits) 0)))
     (let ((fmt m7) (n (if (= (bit-at ,single-field 3) 1) 1 (ash 16 (- m7)))) (a (vin r2)) (b (vin r3)))
       (declare (type (unsigned-byte 4) fmt) (type (unsigned-byte 3) n) (type (unsigned-byte 128) a b) (ignorable n b))
       ,@body)))
(defmacro fp-form-1 ((single-field other-bits (&rest formats)) &body body)
  "FP-FORM for one operand, the format one of FORMATS"
  `(progn
     (spec-unless (and (or ,@(loop for f in formats collect `(= m7 ,f))) (= (logand ,single-field ,other-bits) 0)))
     (let ((fmt m7) (n (if (= (bit-at ,single-field 3) 1) 1 (ash 16 (- m7)))) (a (vin r2)))
       (declare (type (unsigned-byte 4) fmt) (type (unsigned-byte 3) n) (type (unsigned-byte 128) a) (ignorable n))
       ,@body)))
(defmacro ael () '(bfp-get a fmt i))
(defmacro bel () '(bfp-get b fmt i))

;;; ---- Arithmetic --------------------------------------------------------------------

(def-vector vfa "Vector FP Add" (fp-form (m6 7) (let ((rm (fpc-mode))) (bfp-each (i n) () (bfp-add fmt rm (ael) (bel))))))
(def-vector vfm "Vector FP Multiply" (fp-form (m6 7) (let ((rm (fpc-mode))) (bfp-each (i n) () (bfp-mul fmt rm (ael) (bel))))))
(def-vector vfd "Vector FP Divide" (fp-form (m6 7) (let ((rm (fpc-mode))) (bfp-each (i n) () (bfp-div fmt rm (ael) (bel))))))
;; the operand subtracted takes part with its sign inverted, when it is a number
(defun bfp-minus (fmt a)
  (declare (type (unsigned-byte 4) fmt) (type (unsigned-byte 128) a))
  (if (= (bfp-nan fmt a) 1) a (logxor a (ash 1 (bfp-sign-pos fmt)))))
(def-vector vfs "Vector FP Subtract"
  (fp-form (m6 7) (let ((rm (fpc-mode))) (bfp-each (i n) () (bfp-add fmt rm (ael) (bfp-minus fmt (bel)))))))
(def-vector vfsq "Vector FP Square Root"
  (fp-form-1 (m6 7 (2 3 4)) (let ((rm (fpc-mode))) (bfp-each (i n) () (bfp-sqrt fmt rm (ael))))))

;; the third operand by the second (the order in which NaNs are chosen), and the fourth
(defmacro def-fma (name doc subtract negate)
  `(def-vector ,name ,doc
     (spec-unless (and (>= m4 2) (<= m4 4) (= (logand m6 7) 0)))
     (let ((fmt m4) (n (if (= (bit-at m6 3) 1) 1 (ash 16 (- m4)))) (a (vin r2)) (b (vin r3)) (c (vin r4)) (rm (fpc-mode)))
       (declare (type (unsigned-byte 4) fmt) (type (unsigned-byte 3) n rm) (type (unsigned-byte 128) a b c))
       (bfp-each (i n) ()
         (let ((x (bfp-fma fmt rm (bel) (ael) ,(if subtract '(bfp-minus fmt (bfp-get c fmt i)) '(bfp-get c fmt i)))))
           (declare (type (unsigned-byte 256) x))
           ,(if negate '(bfp-word (bfp-minus fmt (wrap 128 x)) (bfp-flags x)) 'x))))))
(def-fma vfma "Vector FP Multiply and Add" nil nil)
(def-fma vfms "Vector FP Multiply and Subtract" t nil)
(def-fma vfnma "Vector FP Negative Multiply and Add" nil t)
(def-fma vfnms "Vector FP Negative Multiply and Subtract" t t)

;;; ---- Compare --------------------------------------------------------------------------

(defun bfp-compare (fmt a b signal)
  "BFP-ORDER's code as a word: invalid for a signalling NaN, and with SIGNAL for any"
  (declare (type (unsigned-byte 4) fmt) (type (unsigned-byte 128) a b) (type (unsigned-byte 1) signal))
  (let ((o (bfp-order fmt a b)))
    (declare (type (unsigned-byte 2) o))
    (bfp-word o (logior (bfp-snan fmt a) (bfp-snan fmt b) (logand signal (b2i (= o 3)))))))

(defmacro def-scalar-compare (name doc signal)
  "elements 0 of V1 and V2: condition code 0 equal, 1 low, 2 high, 3 unordered"
  `(def-vector ,name ,doc
     (spec-unless (and (>= m7 2) (<= m7 4) (= m6 0)))
     (let* ((fmt m7) (w (bfp-compare fmt (bfp-get (vin r1) fmt 0) (bfp-get (vin r2) fmt 0) ,signal)) (fl (bfp-flags w)))
       (declare (type (unsigned-byte 4) fmt) (type (unsigned-byte 256) w) (type (unsigned-byte 6) fl))
       (bfp-trap fl 0)
       (bfp-set-flags fl)
       (set-cc (wrap 2 w)))))
(def-scalar-compare wfc "Vector FP Compare Scalar" 0)
(def-scalar-compare wfk "Vector FP Compare and Signal Scalar" 1)

;; element masks; M5's bit 1 (4) makes quiet NaNs signal; M6's bit 3 sets the condition code: 0 all, 1 some, 3 none
(defmacro def-fp-compare (name doc test)
  `(def-vector ,name ,doc
     (spec-unless (< m5 2))
     (fp-form (m6 3)
       (let ((hits 0))
         (declare (type (unsigned-byte 3) hits))
         (bfp-each (i n) ()
             (let* ((w (bfp-compare fmt (ael) (bel) (bit-at m6 2))) (o (wrap 2 w)))
               (declare (type (unsigned-byte 256) w) (type (unsigned-byte 2) o))
               (if ,test
                   (progn (setq hits (wrap 3 (+ hits 1)))
                          (bfp-word (bfp-by fmt #xFFFFFFFF #xFFFFFFFFFFFFFFFF (ones 128)) (bfp-flags w)))
                   (bfp-word 0 (bfp-flags w))))
           (when (= m5 1) (set-cc (cond ((= hits n) 0) ((= hits 0) 3) (t 1)))))))))
(def-fp-compare vfce "Vector FP Compare Equal" (= o 0))
(def-fp-compare vfch "Vector FP Compare High" (= o 2))
(def-fp-compare vfche "Vector FP Compare High or Equal" (or (= o 0) (= o 2)))

;;; ---- Convert ------------------------------------------------------------------------------

;; M5 the rounding, M4's bit 1 (4) suppresses the inexact exception (XxC), whether it is a flag or a trap
(defmacro without-inexact (word) `(let ((x ,word))
                                    (declare (type (unsigned-byte 256) x))
                                    (if (= (bit-at m6 2) 1) (bfp-word (wrap 128 x) (logand (bfp-flags x) 47)) x)))

(defun bfp-from-fixed (fmt rm signed x)
  "the integer X of the format's width, two's complement with SIGNED, as a number: a zero is +0"
  (declare (type (unsigned-byte 4) fmt) (type (unsigned-byte 3) rm) (type (unsigned-byte 1) signed) (type (unsigned-byte 128) x))
  (let ((x64 (wrap 64 x)) (x32 (wrap 32 x)))
    (declare (type (unsigned-byte 64) x64) (type (unsigned-byte 32) x32))
    (if (= fmt 2)
        (if (= signed 1) (bfp-core 32 :f32 rm int-to-f :f32 mode (sext 32 x32)) (bfp-core 32 :f32 rm int-to-f :f32 mode x32))
        (if (= signed 1) (bfp-core 64 :f64 rm int-to-f :f64 mode (sext 64 x64)) (bfp-core 64 :f64 rm int-to-f :f64 mode x64)))))

(defmacro bfp-fix (w key lo hi)
  `(let* ((a (wrap ,w a)) (mode (if (= rm 5) 2 rm)) (v (fcvt-to-int ,key mode a ,lo ,hi))
          (fl (fflags fcvt-to-int ,key mode a ,lo ,hi)) (sign (fsign ,key a)))
     (declare (type (unsigned-byte ,w) a) (type (unsigned-byte 3) mode) (type (signed-byte ,(+ w 2)) v)
              (type (unsigned-byte 5) fl) (type (unsigned-byte 1) sign))
     ;; mode 5: the truncated magnitude made odd, which only for an unsigned result of a negative number leaves the range
     (when (and (= rm 5) (= fl 16))
       (setq v (if (= sign 1) (- (logior (- v) 1)) (logior v 1)))
       (when (< v ,lo) (setq v ,lo fl 1)))
     (cond ((fnan-p ,key a) (bfp-word (wrap ,w ,lo) 17))
           ((= (logand fl 1) 1) (bfp-word (wrap ,w v) 17))
           (t (bfp-word (wrap ,w v) fl)))))
(defun bfp-to-fixed (fmt rm signed a)
  "A rounded to an integer of the format's width. Out of range: the nearest number there is, a NaN the least, with
   invalid and inexact (figures 24-15 and 24-18)"
  (declare (type (unsigned-byte 4) fmt) (type (unsigned-byte 3) rm) (type (unsigned-byte 1) signed) (type (unsigned-byte 128) a))
  (if (= fmt 2)
      (if (= signed 1) (bfp-fix 32 :f32 (- (ash 1 31)) (- (ash 1 31) 1)) (bfp-fix 32 :f32 0 (- (ash 1 32) 1)))
      (if (= signed 1) (bfp-fix 64 :f64 (- (ash 1 63)) (- (ash 1 63) 1)) (bfp-fix 64 :f64 0 (- (ash 1 64) 1)))))

(defmacro def-convert (name doc fn signed)
  `(def-vector ,name ,doc
     (fp-form-1 (m6 3 (2 3))
       (let ((rm (m-mode m5)))
         (declare (type (unsigned-byte 3) rm))
         (bfp-each (i n) () (without-inexact (,fn fmt rm ,signed (ael))))))))
(def-convert vcdg "Vector FP Convert from Fixed" bfp-from-fixed 1)
(def-convert vcdlg "Vector FP Convert from Logical" bfp-from-fixed 0)
(def-convert vcgd "Vector FP Convert to Fixed" bfp-to-fixed 1)
(def-convert vclgd "Vector FP Convert to Logical" bfp-to-fixed 0)

(def-vector vfi "Vector Load FP Integer"
  (fp-form-1 (m6 3 (2 3 4))
    (let ((rm (m-mode m5)))
      (declare (type (unsigned-byte 3) rm))
      (bfp-each (i n) () (without-inexact (bfp-integral fmt rm (ael)))))))
;; the even elements to twice the width; and back into the even elements, zeros in the odd
(def-vector vlde "Vector FP Load Lengthened"
  (fp-form-1 (m6 7 (2 3))
    (let ((count (if (= n 1) 1 (ash n -1))))
      (declare (type (unsigned-byte 3) count))
      (bfp-each (i count) (:vix (* 2 i) :fmt (+ fmt 1)) (bfp-lengthen fmt (bfp-get a fmt (* 2 i)))))))
(def-vector vled "Vector FP Load Rounded"
  (fp-form-1 (m6 3 (3 4))
    (let ((rm (m-mode m5)))
      (declare (type (unsigned-byte 3) rm))
      (bfp-each (i n) (:to (* 2 i) :fmt (- fmt 1)) (without-inexact (bfp-shorten fmt rm (ael)))))))

;;; ---- Sign, class, minimum and maximum ------------------------------------------------------------

;; any element, a NaN too: no exception
(def-vector vfpso "Vector FP Perform Sign Operation"
  (spec-unless (< m5 3))
  (fp-form-1 (m6 7 (2 3 4))
    (bfp-each (i n) ()
      (let ((s (ash 1 (bfp-sign-pos fmt))))
        (declare (type (unsigned-byte 128) s))
        (bfp-word (case m5 (0 (logxor (ael) s)) (1 (logior (ael) s)) (t (bfp-mag fmt (ael)))) 0)))))

(defun bfp-class (fmt a)
  "the place, 0-11 from the left, of A's bit in VFTCI's mask: zero, normal, subnormal, infinity, quiet NaN, signalling
   NaN, each + before -"
  (declare (type (unsigned-byte 4) fmt) (type (unsigned-byte 128) a))
  (let ((m (bfp-mag fmt a)))
    (declare (type (unsigned-byte 128) m))
    (+ (bfp-sign fmt a)
       (cond ((= m 0) 0) ((= (bfp-expf fmt a) 0) 4) ((< m (bfp-inf fmt)) 2) ((= m (bfp-inf fmt)) 6)
             ((= (bfp-snan fmt a) 0) 8) (t 10)))))
(def-vector vftci "Vector FP Test Data Class Immediate"
  (fp-form-1 (m6 7 (2 3 4))
    (let ((hits 0))
      (declare (type (unsigned-byte 3) hits))
      (bfp-each (i n) ()
          (if (= (bit-at u12 (- 11 (bfp-class fmt (ael)))) 1)
              (progn (setq hits (wrap 3 (+ hits 1))) (bfp-word (bfp-by fmt #xFFFFFFFF #xFFFFFFFFFFFFFFFF (ones 128)) 0))
              0)
        (set-cc (cond ((= hits n) 0) ((= hits 0) 3) (t 1)))))))

;; Figures 24-23 to 24-32. KIND: 0 IEEE 754 maxNum/minNum, 1 Java's Math.max/min, 2 a C macro A > B ? A : B, 3 C++'s
;; std::max/min, 4 C's fmax/fmin. The codes 8 to 12 are the same on absolute values; 8, maxNumMag, gives the operand
;; of the greater magnitude itself, and compares the operands when the magnitudes are equal.
(defun bfp-minmax (fmt max kind a b)
  "the word of the greater (MAX 1) or the lesser of A and B"
  (declare (type (unsigned-byte 4) fmt) (type (unsigned-byte 1) max) (type (unsigned-byte 3) kind) (type (unsigned-byte 128) a b))
  (let* ((o (bfp-order fmt a b)) (na (bfp-nan fmt a)) (nb (bfp-nan fmt b)) (sa (bfp-snan fmt a)) (sb (bfp-snan fmt b))
         ;; the operand wanted is A: strictly beyond B
         (beyond (b2i (= o (if (= max 1) 2 1)))))
    (declare (type (unsigned-byte 2) o) (type (unsigned-byte 1) na nb sa sb beyond))
    (cond ((= kind 2) (bfp-word (if (= beyond 1) a b) (logior na nb)))
          ((= kind 3) (bfp-word (if (= o (if (= max 1) 1 2)) b a) (logior na nb)))
          ((/= o 3)
           ;; equal zeros of two signs: -0 is below +0
           (bfp-word (if (and (= o 0) (/= a b)) (if (= (bfp-sign fmt a) max) b a) (if (or (= o 0) (= beyond 1)) a b)) 0))
          ((= kind 4) (bfp-word (if (= nb 1) a b) (logior sa sb)))
          ((= kind 1) (bfp-pick-nan fmt a b))
          ((= (logior sa sb) 1) (bfp-pick-nan fmt a b))
          (t (bfp-word (if (= nb 1) a b) 0)))))
(defmacro def-minmax (name doc max)
  `(def-vector ,name ,doc
     (spec-unless (or (<= m5 4) (and (>= m5 8) (<= m5 12))))
     (fp-form (m6 7)
       (bfp-each (i n) ()
         (let* ((x (ael)) (y (bel)) (mx (bfp-mag fmt x)) (my (bfp-mag fmt y)))
           (declare (type (unsigned-byte 128) x y mx my))
           (cond ((< m5 8) (bfp-minmax fmt ,max (logand m5 7) x y))
                 ((> m5 8) (bfp-minmax fmt ,max (logand m5 7) mx my))
                 ((or (= mx my) (= (bfp-nan fmt x) 1) (= (bfp-nan fmt y) 1)) (bfp-minmax fmt ,max 0 x y))
                 (t (bfp-word (if (= (b2i (> mx my)) ,max) x y) 0))))))))
(def-minmax vfmax "Vector FP Maximum" 1)
(def-minmax vfmin "Vector FP Minimum" 0)
