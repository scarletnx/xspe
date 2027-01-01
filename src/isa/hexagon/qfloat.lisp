;;;; qfloat.lisp - HVX's qfloat: the qf16 and qf32 elements, their sums, products and conversions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; qfloat is HVX's intermediate format: a qf32 is a signed 24-bit
;;;; significand (bits 31-8, two's complement) and an 8-bit exponent (bits
;;;; 7-0, bias 127); a qf16 a signed 11-bit significand (bits 15-5) and a
;;;; 5-bit exponent (bias 15). An operation reads its operands (hf, sf, qf16,
;;;; qf32) as "unfloats" (QEMU's name: a value with the exponent it came
;;;; with), adds or multiplies them exactly, then rounds and saturates the
;;;; result into a qfloat. Facts from QEMU [QEMUHEX]
;;;; target/hexagon/mmvec/hvx_qfloat.c, mmvec_qfloat.h, macros.h (fQFADD,
;;;; fQFMPY, fPARSEQF_EXT, fCONVERT_*) and the softfloat parts they call
;;;; (fpu/softfloat-parts.c.inc canonicalize, addsub, mul;
;;;; softfloat-parts-addsub.c.inc add_normal, sub_normal), read and
;;;; written again here; the Qualcomm HVX PRM was not read.
;;;;
;;;;   formats      V68-V78: the legacy format, the element is all there is.
;;;;                V79 and later (QEMU's qfloat_is_extended): the extended
;;;;                format, extension bits beside each element in its vector
;;;;                register (LREQ, 4 bits a qf32; LR, 2 bits a qf16), its
;;;;                own parse, rounding and patterns (below, "the extended
;;;;                format")
;;;;   parse        an hf or sf: its exponent (the subnormals' the least
;;;;                normal one) and its value as softfloat canonicalizes it
;;;;                (zero, normal, denormal, infinity, NaN); a qf: the value
;;;;                of its significand with a 1 appended (sig * 2 + 1, half an
;;;;                ulp: legacy_parse_qf32/16)
;;;;   add, mpy     softfloat's exact sum (jammed beyond 64 bits) or product
;;;;                (jammed), then legacy_rnd_sat_qf: an exponent from the
;;;;                operands' (the larger, or their sum), saturation above
;;;;                and below, a rounding with thresholds of its own
;;;;   convert      a qf32 or qf16 to sf or hf: the value rounded to nearest
;;;;                even (core's fround-parts)
;;;;
;;;; Where QEMU's legacy model of a case is an assert (it aborts, as QEMU
;;;; 11.2.0-rc1 does): a NaN operand of an add or a product, an infinity
;;;; minus an infinity, an infinity times zero (softfloat's NaN rules with a
;;;; zero float_status), a subnormal or infinite result reaching
;;;; legacy_round_n: the instruction is refused (+refused-hvx+), never a
;;;; result QEMU cannot vouch for. Those are QEMU idiosyncrasies (a crash),
;;;; the hardware's results there are *unverified*. The extended format
;;;; meets none of them (its infinities and NaNs are patterns, handled
;;;; before softfloat).
;;;;
;;;; A value in flight is one integer (ctil has no multiple values): a
;;;; parts (softfloat's FloatParts64) in bits 0-83, an unfloat's own fields
;;;; above (QP- and QU- below). The unfloat of every field zero is 0: QEMU's
;;;; INIT_UNFLOAT.

(in-package :isa.hexagon)

;;; ---- the packed values --------------------------------------------------------------------

;; parts: frac 63-0 (the binary point after bit 63), exp 79-64 (signed), class 82-80, sign 83
(defconstant +qc-zero+ 0)
(defconstant +qc-normal+ 1)
(defconstant +qc-denormal+ 2)                ; softfloat's float_class_denormal: a subnormal operand
(defconstant +qc-inf+ 3)
(defconstant +qc-nan+ 4)
(defmacro qp-frac (p) `(ldb (byte 64 0) ,p))
(defmacro qp-exp (p) `(sext 16 (ldb (byte 16 64) ,p)))
(defmacro qp-cls (p) `(ldb (byte 3 80) ,p))
(defmacro qp-sign (p) `(ldb (byte 1 83) ,p))
(defmacro qp-make (cls sign exp frac)
  `(the (unsigned-byte 128)
        (logior (ldb (byte 64 0) ,frac) (ash (ldb (byte 16 0) ,exp) 64) (ash ,cls 80) (ash ,sign 83))))
(defmacro qp-parts (u) `(ldb (byte 84 0) ,u))
;; an unfloat: its parts, exp 99-84 (signed), inf 100, nan 101, sign 102 (QEMU's int, 0 or 1), zero 103
(defmacro qu-exp (u) `(sext 16 (ldb (byte 16 84) ,u)))
(defmacro qu-inf (u) `(ldb (byte 1 100) ,u))
(defmacro qu-nan (u) `(ldb (byte 1 101) ,u))
(defmacro qu-sign (u) `(ldb (byte 1 102) ,u))
(defmacro qu-zero (u) `(ldb (byte 1 103) ,u))
(defmacro qu-make (parts exp inf nan sign zero)
  `(the (unsigned-byte 128)
        (logior ,parts (ash (ldb (byte 16 0) ,exp) 84) (ash ,inf 100) (ash ,nan 101) (ash ,sign 102) (ash ,zero 103))))
;; the semantics write an unfloat's sign and exp (u.sign = !u.sign; v.exp = E_MIN_EXTQF16)
(define-setf-expander qu-sign (u)
  (let ((g (gensym "V")))
    (values nil nil (list g) `(progn (setq ,u (dpb (logand ,g 1) (byte 1 102) ,u)) ,g) `(qu-sign ,u))))
(define-setf-expander qu-exp (u)
  (let ((g (gensym "V")))
    (values nil nil (list g) `(progn (setq ,u (dpb (ldb (byte 16 0) ,g) (byte 16 84) ,u)) ,g) `(qu-exp ,u))))

;; is_unfloat_neg: the parts' sign, negated by the unfloat's
(defmacro qu-neg (u) `(logxor (qp-sign ,u) (qu-sign ,u)))
;; qfloat_unfloat_parts: the parts with the unfloat's sign applied
(defmacro qu-parts (u) `(logxor (qp-parts ,u) (ash (qu-sign ,u) 83)))

;;; ---- softfloat's parts ------------------------------------------------------------------------

;; FRAC >> C with the bits shifted out jammed into bit 0 (fracN(shrjam))
(defmacro qf-shrjam (frac c)
  (let ((f (gensym "F")) (n (gensym "C")))
    `(let ((,f ,frac) (,n ,c))
       (declare (type (unsigned-byte 64) ,f) (type (unsigned-byte 32) ,n))
       (cond ((= ,n 0) ,f)
             ((< ,n 64) (logior (ash ,f (- ,n)) (if (= (ldb (byte ,n 0) ,f) 0) 0 1)))
             (t (if (= ,f 0) 0 1))))))

;; the IEEE value RAW of WIDTH bits (EB exponent bits, FB fraction bits) canonicalized with a zero
;; float_status (canonicalize: a subnormal normalized, class denormal; an infinity or NaN keeps the
;; raw exponent)
(defmacro qf-canon (raw width eb fb)
  (let ((r (gensym "R")) (e (gensym "E")) (f (gensym "F")) (s (gensym "S"))
        (bias (1- (ash 1 (1- eb)))) (emax (1- (ash 1 eb))) (shift (- 63 fb)))
    `(let* ((,r ,raw) (,s (ldb (byte 1 ,(1- width)) ,r)) (,e (ldb (byte ,eb ,fb) ,r)) (,f (ldb (byte ,fb 0) ,r)))
       (cond ((and (= ,e 0) (= ,f 0)) (qp-make +qc-zero+ ,s 0 0))
             ((= ,e 0)
              (let ((n (clz 64 ,f)))
                (qp-make +qc-denormal+ ,s (- ,(+ (- shift bias) 1) n) (wrap 64 (ash ,f n)))))
             ((and (= ,e ,emax) (= ,f 0)) (qp-make +qc-inf+ ,s ,emax 0))
             ((= ,e ,emax) (qp-make +qc-nan+ ,s ,emax (ash ,f ,shift)))
             (t (qp-make +qc-normal+ ,s (- ,e ,bias) (logior (ash ,f ,shift) #x8000000000000000)))))))

(defmacro qc-normals-p (c) `(or (= ,c +qc-normal+) (= ,c +qc-denormal+)))

;; parts64_addsub (A + B) with a zero float_status: exact but for the bits jammed; the cases QEMU
;; asserts on (a NaN: pick_nan with no propagation rule; inf - inf: default_nan with no pattern) refused
(defhexfn (qf-addsub (unsigned-byte 128)) ((a (unsigned-byte 128)) (b (unsigned-byte 128)))
  (let ((ac (qp-cls a)) (bc (qp-cls b)) (as (qp-sign a)) (bs (qp-sign b))
        (ae (qp-exp a)) (be (qp-exp b)) (af (qp-frac a)) (bf (qp-frac b)))
    (declare (type (signed-byte 32) ae be) (type (unsigned-byte 64) af bf))
    (when (or (= ac +qc-nan+) (= bc +qc-nan+)) (refuse +refused-hvx+))
    (cond
      ((/= as bs)
       (cond
         ((and (qc-normals-p ac) (qc-normals-p bc))
          ;; sub_normal
          (let ((d (- ae be)) (s as) (e ae) (f 0))
            (declare (type (signed-byte 32) d e) (type (unsigned-byte 64) f) (type (unsigned-byte 1) s))
            (cond ((> d 0) (setq f (wrap 64 (- af (qf-shrjam bf d)))))
                  ((< d 0) (setq e be s (logxor s 1) f (wrap 64 (- bf (qf-shrjam af (- d))))))
                  ((< af bf) (setq f (- bf af) s (logxor s 1)))
                  (t (setq f (- af bf))))
            (if (= f 0)
                (qp-make +qc-zero+ 0 e 0)              ; exact: the sign of round-to-nearest
                (let ((n (clz 64 f))) (qp-make ac s (- e n) (wrap 64 (ash f n)))))))
         ((and (= ac +qc-zero+) (= bc +qc-zero+)) (qp-make ac 0 ae af))
         ((and (= ac +qc-inf+) (= bc +qc-inf+)) (refuse +refused-hvx+) 0)
         ((= ac +qc-inf+) a)
         ((= bc +qc-inf+) b)
         ((= bc +qc-zero+) a)
         (t b)))
      ((and (qc-normals-p ac) (qc-normals-p bc))
       ;; add_normal
       (let ((d (- ae be)) (e ae) (x af) (y bf))
         (declare (type (signed-byte 32) d e) (type (unsigned-byte 64) x y))
         (cond ((> d 0) (setq y (qf-shrjam y d)))
               ((< d 0) (setq x (qf-shrjam x (- d)) e be)))
         (let ((sum (+ x y)))
           (if (>= sum (ash 1 64))
               (qp-make ac as (1+ e) (logior (qf-shrjam (wrap 64 sum) 1) #x8000000000000000))
               (qp-make ac as e sum)))))
      ((and (= ac +qc-zero+) (= bc +qc-zero+)) a)
      ((or (= ac +qc-inf+) (= bc +qc-inf+)) (qp-make +qc-inf+ as ae af))
      ((= bc +qc-zero+) a)
      (t b))))

;; parts64_mul with a zero float_status; inf * 0 and a NaN refused (QEMU asserts)
(defhexfn (qf-mul (unsigned-byte 128)) ((a (unsigned-byte 128)) (b (unsigned-byte 128)))
  (let ((ac (qp-cls a)) (bc (qp-cls b)) (s (logxor (qp-sign a) (qp-sign b))))
    (cond
      ((and (qc-normals-p ac) (qc-normals-p bc))
       (let* ((p (* (qp-frac a) (qp-frac b)))
              (f (logior (ldb (byte 64 64) p) (if (= (ldb (byte 64 0) p) 0) 0 1)))
              (e (+ (qp-exp a) (qp-exp b) 1)))
         (declare (type (unsigned-byte 64) f) (type (signed-byte 32) e))
         (if (logbitp 63 f)
             (qp-make +qc-normal+ s e f)
             (qp-make +qc-normal+ s (1- e) (wrap 64 (+ f f))))))
      ((or (and (= ac +qc-inf+) (= bc +qc-zero+)) (and (= ac +qc-zero+) (= bc +qc-inf+))
           (= ac +qc-nan+) (= bc +qc-nan+))
       (refuse +refused-hvx+) 0)
      ((or (= ac +qc-inf+) (= bc +qc-inf+)) (qp-make +qc-inf+ s 0 0))
      (t (qp-make +qc-zero+ s 0 0)))))

;;; ---- parsing: hf, sf, qf16, qf32 to unfloats ---------------------------------------------------

;; parse_hf, parse_sf: the exponent (at least the least normal one), the canonical parts unsigned, the sign apart
(defmacro qf-parse-ieee (raw width eb fb)
  (let ((p (gensym "P")) (r (gensym "R")) (bias (1- (ash 1 (1- eb)))))
    `(let* ((,r ,raw) (,p (qf-canon ,r ,width ,eb ,fb)) (c (qp-cls ,p)))
       (qu-make (ldb (byte 83 0) ,p)
                (max (- (ldb (byte ,eb ,fb) ,r) ,bias) ,(- 1 bias))
                (if (= c +qc-inf+) 1 0) (if (= c +qc-nan+) 1 0) (ldb (byte 1 ,(1- width)) ,r)
                (if (= c +qc-zero+) 1 0)))))
(defhexfn (qf-parse-hf (unsigned-byte 128)) ((a (unsigned-byte 16))) (qf-parse-ieee a 16 5 10))
(defhexfn (qf-parse-sf (unsigned-byte 128)) ((a (unsigned-byte 32))) (qf-parse-ieee a 32 8 23))

;; legacy_parse_qf32/16: the significand with a 1 appended, its magnitude normalized; the sign apart
(defmacro qf-parse-legacy (raw width eb bias mant)
  (let ((r (gensym "R")))
    `(let* ((,r ,raw)
            (sig (logior (sext ,(- width eb -1) (ldb (byte ,(- width eb -1) ,(1- eb)) ,r)) 1))
            (mag (abs sig))
            (n (clz 32 mag))
            (ex (- (ldb (byte ,eb 0) ,r) ,bias)))
       (declare (type (unsigned-byte 32) mag))
       (qu-make (qp-make +qc-normal+ 0 (- (+ ex 31) n ,mant) (ash mag (+ 32 n)))
                ex 0 0 (ldb (byte 1 ,(1- width)) ,r) 0))))
(defhexfn (qf-parse-qf32 (unsigned-byte 128)) ((a (unsigned-byte 32))) (qf-parse-legacy a 32 8 127 23))
(defhexfn (qf-parse-qf16 (unsigned-byte 128)) ((a (unsigned-byte 16))) (qf-parse-legacy a 16 5 15 10))

;;; ---- rounding and saturation: legacy_rnd_sat_qf --------------------------------------------------

;; legacy_round_n: the rounded significand's numerator N, the rounded value N * 2^-(FRAC + 1), or with
;; HALF (returned in bit 0 of the high word: N + HALF * 2^64, N as a 64-bit two's complement) N * 2^-(FRAC + 2)
(defhexfn (qf-round-n (unsigned-byte 65))
    ((frac (unsigned-byte 64)) (sign (unsigned-byte 1)) (pexp (signed-byte 32)) (exp (signed-byte 32))
     (fb (unsigned-byte 8)) (adj (unsigned-byte 1)) (midpoint (unsigned-byte 1)))
  (let ((shift (+ 65 (- exp pexp) (- fb) adj)))
    (declare (type (signed-byte 32) shift))
    (cond
      ((>= shift 64) (if (= sign 1) #xFFFFFFFFFFFFFFFF 1))
      ((<= shift 0)
       (let ((m (wrap 64 (ash frac (- shift)))))
         (if (= sign 1) (wrap 64 (- m)) m)))
      (t
       (let* ((mask (1- (ash 1 shift)))
              (low (if (= sign 1) (logand (wrap 64 (- frac)) mask) (logand frac mask)))
              (base (if (= sign 1)
                        (- (* 4 (ash (wrap 64 (+ frac mask)) (- shift))))
                        (* 4 (ash frac (- shift))))))
         (declare (type (signed-byte 68) base))
         (cond
           ((= midpoint 1)
            (when (< shift 41) (refuse +refused-hvx+))   ; QEMU's g_assert
            (cond ((<= low (ash 3 (- shift 3))) (wrap 64 (1+ base)))
                  ((<= low (ash 5 (- shift 3))) (logior (ash 1 64) (wrap 64 (+ base 2))))
                  (t (wrap 64 (+ base 3)))))
           ((<= low (ash 1 (1- shift))) (wrap 64 (1+ base)))
           (t (wrap 64 (+ base 3)))))))))

;; legacy_rnd_sat_qf: the parts P rounded into a qf of SIZE (32 or 16) bits at the exponent EXP
(defhexfn (qf-rnd-sat (unsigned-byte 32)) ((size (unsigned-byte 8)) (exp (signed-byte 32)) (p (unsigned-byte 128)))
  (let* ((fb (if (= size 32) 23 10)) (emax (if (= size 32) 128 16)) (emin (if (= size 32) -127 -15))
         (bias (if (= size 32) 127 15)) (mask (if (= size 32) #x7FFFFF #x3FF)) (eb (if (= size 32) 8 5))
         (cls (qp-cls p)) (sign (qp-sign p)) (pexp (qp-exp p)) (frac (qp-frac p))
         (neg2 (and (= sign 1) (= pexp (1+ exp)) (= frac #x8000000000000000)))
         (ovf (and (/= cls +qc-zero+) (>= pexp (1+ exp)) (not neg2)))
         (sig 0) (e 0))
    (declare (type (unsigned-byte 32) sig) (type (signed-byte 32) e))
    (cond
      ((= cls +qc-zero+) (return-from hex-sem 0))
      ((or (>= exp (1+ emax)) (and ovf (= exp emax)))
       (setq sig (logand (wrap 32 (1- sign)) mask) e (+ emax bias)))
      ((<= exp (- emin 2))
       (setq sig (logand (wrap 32 (- sign)) mask) e (+ emin bias)))
      (t
       ;; legacy_round_n asserts a normal value
       (unless (= cls +qc-normal+) (refuse +refused-hvx+))
       (let* ((adj (if (or (= exp (1- emin)) (and ovf (< exp emax))) 1 0))
              (mid (if (and (= adj 0) (>= exp emin) (< exp emax)) 1 0))
              (r (mcall qf-round-n frac sign pexp exp fb adj mid))
              (half (ldb (byte 1 64) r))
              (n (ldb (byte 64 0) r))
              (m (if (logbitp 63 n) (wrap 64 (- n)) n)))
         (setq sig (logand (ash m (- (1+ half))) mask))
         (when (= sign 1) (setq sig (wrap 32 (lognot sig))))
         (setq e (+ exp bias adj half)))))
    (wrap 32 (logior (ash (logior (ash sign fb) (logand sig mask)) eb) (ldb (byte eb 0) e)))))

;;; ---- the extended format (V79 and later) ------------------------------------------------------------
;;;
;;; From V79 (QEMU's qfloat_is_extended) every qf element has extension bits beside it in its vector
;;; register (state.lisp's vext: 4 bits for each word, a vector's 128 bits). A qf32 element has 4,
;;; LREQ: L bit 3, R 2, E 1, Q 0; a qf16 element 2, LR: L bit 1, R bit 0, the even element's in bits 1-0
;;; of its word's 4, the odd one's in bits 3-2 (mmvec.h set_extended_bits). qfloat_unpack_ext_parts
;;; reads them so:
;;;
;;;   L   one more significand bit below the element's (a 25-bit qf32, a 12-bit qf16 significand)
;;;   R   a deferred negation: the significand read is the element's (with L) plus R
;;;   E   qf32: the exponent's ninth bit (the 9-bit exponent minus 128, wrapped, minus 255: -255 to 256)
;;;   Q   with R, whether the value is inexact: a conversion moves it by half an ulp of its
;;;       significand when R and Q differ (qfloat_apply_inexact)
;;;
;;; A sum or product is rounded to nearest even into the element and its bits (qfloat_round_ext_parts:
;;; the quarters of the discarded part kept in L, R and Q); beyond the exponents it saturates to the
;;; largest significand (qfloat_ext_overflow) or to the least exponent (qfloat_ext_underflow). An
;;; infinity or NaN operand gives one of fixed patterns (extqf32_pos_nan ... extqf16_neg_inf,
;;; handle_infinity_nan_add/_mpy), and only those patterns read back as infinities and NaNs. A result
;;; R here is the element << 4 with its bits in bits 3-0 (bits 1-0 for a qf16). These rules are
;;; QEMU's (hvx_qfloat.c, mmvec_qfloat.h, macros.h): the Qualcomm HVX PRM was not read, the
;;; hardware's results are *unverified*.

;; the patterns: an element << 4 and its bits
(defconstant +xq32-pos-nan+ #x7FFFFF7FD)
(defconstant +xq32-neg-nan+ #x8000007F0)
(defconstant +xq32-pos-nan-inexact+ #x7FFFFF7FC)
(defconstant +xq32-neg-nan-inexact+ #x8000007F1)
(defconstant +xq32-pos-inf+ #x7FFFFF7F8)
(defconstant +xq32-pos-inf-inexact+ #x7FFFFF7F9)
(defconstant +xq32-neg-inf+ #x8000007F5)
(defconstant +xq32-neg-inf-inexact+ #x8000007F4)
(defconstant +xq16-pos-nan+ #x7FFF3)
(defconstant +xq16-neg-nan+ #x801F0)
(defconstant +xq16-pos-inf+ #x7FFF2)
(defconstant +xq16-neg-inf+ #x801F1)

(defmacro xq32-nan-p (raw)
  `(let ((r ,raw)) (or (= r +xq32-pos-nan+) (= r +xq32-neg-nan+) (= r +xq32-pos-nan-inexact+) (= r +xq32-neg-nan-inexact+))))
(defmacro xq32-inf-p (raw)
  `(let ((r ,raw)) (or (= r +xq32-pos-inf+) (= r +xq32-pos-inf-inexact+) (= r +xq32-neg-inf+) (= r +xq32-neg-inf-inexact+))))
(defmacro xq16-nan-p (raw) `(let ((r ,raw)) (or (= r +xq16-pos-nan+) (= r +xq16-neg-nan+))))
(defmacro xq16-inf-p (raw) `(let ((r ,raw)) (or (= r +xq16-pos-inf+) (= r +xq16-neg-inf+))))

;; the extension bits of element I (SIZE 32 or 16) of the vector at BASE, a place; bit BITNO of the
;; vector's 128 (fGETQFEXT_BIT: the 4 bits of word BITNO / 4)
(defmacro hex-vext-get (base size i)
  (if (= size 32)
      `(aref (hex-vext cpu) (+ ,base (logand ,i 31)))
      (let ((k (gensym "I")))
        `(let ((,k ,i)) (logand (ash (aref (hex-vext cpu) (+ ,base (logand (ash ,k -1) 31))) (- (* 2 (logand ,k 1)))) 3)))))
(defmacro hex-vext-put (base size i v)
  (if (= size 32)
      `(setf (aref (hex-vext cpu) (+ ,base (logand ,i 31))) (logand ,v 15))
      (let ((k (gensym "I")) (w (gensym "W")) (sh (gensym "SH")))
        `(let* ((,k ,i) (,w (+ ,base (logand (ash ,k -1) 31))) (,sh (* 2 (logand ,k 1))))
           (setf (aref (hex-vext cpu) ,w)
                 (logior (logand (aref (hex-vext cpu) ,w) (logxor 15 (ash 3 ,sh))) (ash (logand ,v 3) ,sh)))))))
(defmacro hex-vext-bit (base bitno)
  (let ((k (gensym "B")))
    `(let ((,k ,bitno)) (ldb (byte 1 (logand ,k 3)) (aref (hex-vext cpu) (+ ,base (logand (ash ,k -2) 31)))))))

;; qfloat_unpack_ext_parts: the parts of element VALUE with its bits EXT (zero, or normal, signed)
(defhexfn (qf-unpack-ext (unsigned-byte 128)) ((size (unsigned-byte 8)) (value (unsigned-byte 32)) (ext (unsigned-byte 8)))
  (let ((sig 0) (exp 0) (prec 23))
    (declare (type (signed-byte 32) sig exp prec))
    (if (= size 32)
        (setq sig (+ (sext 25 (logior (logand (ldb (byte 25 7) value) #x1FFFFFE) (ldb (byte 1 3) ext))) (ldb (byte 1 2) ext))
              exp (- (ldb (byte 9 0) (- (logior (ldb (byte 8 0) value) (ash (ldb (byte 1 1) ext) 8)) 128)) 255))
        (setq sig (+ (sext 12 (logior (logand (ldb (byte 12 4) value) #xFFE) (ldb (byte 1 1) ext))) (ldb (byte 1 0) ext))
              exp (- (ldb (byte 5 0) value) 15)
              prec 10))
    (if (= sig 0)
        (qp-make +qc-zero+ 0 0 0)
        (let* ((mag (abs sig)) (n (clz 64 mag)))
          (qp-make +qc-normal+ (if (< sig 0) 1 0) (- (+ exp 63) n prec) (wrap 64 (ash mag n)))))))

;; parse_extqf32, parse_extqf16: the unfloat of an element and its bits; its sign the R bit, the parts'
;; sign flipped by it (is_unfloat_neg then gives the significand's sign); an infinity or NaN only as the
;; patterns
(defhexfn (qf-parse-ext32 (unsigned-byte 128)) ((a (unsigned-byte 32)) (ext (unsigned-byte 8)))
  (let* ((e (logand ext 15)) (raw (logior (ash a 4) e)) (r (ldb (byte 1 2) e))
         (p (mcall qf-unpack-ext 32 a e)))
    (declare (type (unsigned-byte 64) raw))
    (qu-make (logxor (qp-parts p) (ash r 83))
             (- (ldb (byte 9 0) (- (logior (ldb (byte 8 0) a) (ash (ldb (byte 1 1) e) 8)) 128)) 255)
             (if (xq32-inf-p raw) 1 0) (if (xq32-nan-p raw) 1 0) r (if (= (qp-cls p) +qc-zero+) 1 0))))
(defhexfn (qf-parse-ext16 (unsigned-byte 128)) ((a (unsigned-byte 32)) (ext (unsigned-byte 8)))
  (let* ((h (wrap 16 a)) (e (logand ext 3)) (raw (logior (ash h 4) e)) (r (ldb (byte 1 0) e))
         (p (mcall qf-unpack-ext 16 h e)))
    (declare (type (unsigned-byte 32) raw))
    (qu-make (logxor (qp-parts p) (ash r 83)) (- (ldb (byte 5 0) h) 15)
             (if (xq16-inf-p raw) 1 0) (if (xq16-nan-p raw) 1 0) r (if (= (qp-cls p) +qc-zero+) 1 0))))

;; negate_lreq: L, R and Q complemented, E kept
(defmacro xq-negate (l) `(let ((x ,l)) (logior (logand (logxor x 15) 13) (logand x 2))))

;; qfloat_pack_ext: the significand SIG (C's int64, two's complement) and the biased exponent BEXP into
;; an element; E from BEXP's bit 8. A result R
(defmacro xq-pack (size sig bexp lreq)
  `(let* ((be ,bexp) (l (logior (logand ,lreq 13) (if (logbitp 8 be) 2 0))) (s (wrap 64 ,sig)))
     (declare (type (signed-byte 32) be) (type (unsigned-byte 64) s))
     (if (= ,size 32)
         (logior (ash (logand (logior (wrap 64 (ash s 8)) (logand be #xFF)) #xFFFFFFFF) 4) (logand l 15))
         (logior (ash (logand (logior (wrap 64 (ash s 5)) (logand be #x1F)) #xFFFF) 4) (logand (ash l -2) 3)))))

;; qfloat_round_ext_parts (to nearest even, the only mode QEMU selects, CVI_QFRND_MODE): the parts P at
;; the exponent EXP into a result R; DSIGN the deferred sign (its bits negated once more)
(defhexfn (qf-round-ext (unsigned-byte 64))
    ((size (unsigned-byte 8)) (p (unsigned-byte 128)) (exp (signed-byte 32)) (dsign (unsigned-byte 1)))
  (let* ((prec (if (= size 32) 23 10)) (emax (if (= size 32) 256 16)) (emin (if (= size 32) -255 -15))
         (bias (if (= size 32) 383 15)) (msig (if (= size 32) #x7FFFFF #x3FF))
         (pexp (qp-exp p)) (frac (qp-frac p)) (sign (qp-sign p)) (e exp))
    (declare (type (signed-byte 32) prec emax emin bias pexp e) (type (unsigned-byte 64) frac)
             (type (unsigned-byte 32) msig))
    ;; a zero: the least exponent, R, E and Q (L, R for a qf16)
    (when (= (qp-cls p) +qc-zero+) (return-from hex-sem (if (= size 32) #x807 3)))
    (when (>= (- pexp e) 1) (setq e (1+ e)))
    (cond
      ((or (> e emax) (and (= e emax) (> frac #x8000000000000000)))
       ;; qfloat_ext_overflow: the largest significand at the greatest exponent, L and Q
       (if (= sign 1)
           (xq-pack size (wrap 32 (lognot msig)) (+ emax bias) (xq-negate 9))
           (xq-pack size msig (+ emax bias) 9)))
      ((< e emin)
       ;; qfloat_ext_underflow: a zero significand at the least exponent, Q
       (if (= sign 1)
           (xq-pack size #xFFFFFFFF (+ emin bias) (xq-negate 1))
           (xq-pack size 0 (+ emin bias) 1)))
      (t
       (let ((shift (- 63 prec (- pexp e))) (int 0) (half 0) (sticky 0))
         (declare (type (signed-byte 32) shift) (type (unsigned-byte 64) int) (type (unsigned-byte 1) half sticky))
         (cond ((> shift 64) (setq sticky 1))
               ((= shift 64) (setq half (ldb (byte 1 63) frac) sticky (if (= (ldb (byte 63 0) frac) 0) 0 1)))
               ((> shift 0) (setq int (ash frac (- shift))
                                  half (ldb (byte 1 (1- shift)) frac)
                                  sticky (if (= (ldb (byte (1- shift) 0) frac) 0) 0 1)))
               ((> shift -64) (setq int (wrap 64 (ash frac (- shift)))))
               (t (refuse +refused-hvx+)))       ; a C shift of 64 or more (undefined): never met
         (let* ((q (wrap 64 (+ (wrap 64 (* int 4)) (* half 2) sticky)))
                (inc (if (>= (logand q 3) (if (logbitp 2 q) 2 3)) 1 0))
                (rq1 (wrap 64 (+ (wrap 64 (* (ash q -2) 8)) (* inc 4)
                                 (* (logxor inc (if (= (logand q 3) 0) 0 1)) 2) 1)))
                (even (logand (ash rq1 -3) #xFFFFFFFFFFFFFFFE))
                (rq (wrap 64 (- rq1 (wrap 64 (+ (wrap 64 (* even 8)) 1)))))
                (sig (ash even -1))
                (lreq (logior (if (= (ash rq -3) 0) 0 8) (if (logbitp 2 rq) 4 0) (if (logbitp 1 rq) 1 0))))
           (declare (type (unsigned-byte 64) q rq1 even rq sig) (type (unsigned-byte 8) lreq))
           (when (= sign 1) (setq sig (wrap 64 (lognot sig)) lreq (xq-negate lreq)))
           (when (= dsign 1) (setq lreq (xq-negate lreq)))
           (xq-pack size sig (+ e bias) lreq)))))))

;; handle_infinity_nan_add (MPY 0), _mpy (MPY 1): an infinity or NaN operand's pattern, as a result R
(defhexfn (qf-ext-special (unsigned-byte 64))
    ((size (unsigned-byte 8)) (mpy (unsigned-byte 1)) (a (unsigned-byte 128)) (b (unsigned-byte 128)))
  (let* ((an (qu-neg a)) (bn (qu-neg b)) (x (logxor an bn))
         (pnan (if (= size 32) +xq32-pos-nan+ +xq16-pos-nan+)) (nnan (if (= size 32) +xq32-neg-nan+ +xq16-neg-nan+))
         (pinf (if (= size 32) +xq32-pos-inf+ +xq16-pos-inf+)) (ninf (if (= size 32) +xq32-neg-inf+ +xq16-neg-inf+))
         (nan (or (= (qu-nan a) 1) (= (qu-nan b) 1)))
         (s (cond
              ((= mpy 1)
               (cond ((or nan (= (qu-zero a) 1) (= (qu-zero b) 1)) (if (= x 1) nnan pnan))   ; 0 * inf: a NaN
                     (t (if (= x 1) ninf pinf))))
              ;; +NaN first
              (nan (if (or (and (= an 0) (= (qu-nan a) 1)) (and (= bn 0) (= (qu-nan b) 1))) pnan nnan))
              ;; infinities of opposite signs: +NaN
              ((and (= (qu-inf a) 1) (= (qu-inf b) 1) (= x 1)) pnan)
              ((or (and (= an 1) (= (qu-inf a) 1)) (and (= bn 1) (= (qu-inf b) 1))) ninf)
              (t pinf))))
    (declare (type (unsigned-byte 64) pnan nnan pinf ninf s))
    ;; the element is the pattern >> 4 (a qf16's too), its bits the pattern's low ones
    (if (= size 32)
        s
        (logior (ash (wrap 16 (ash s -4)) 4) (logand s 3)))))

(defmacro qu-special-p (u) `(or (= (qu-inf ,u) 1) (= (qu-nan ,u) 1)))

;; fQFADD's extended arm: the exponent the larger operand's, the sum's own when it is larger (less one
;; for a difference), a zero operand's the other's; the deferred sign both operands' signs
(defhexfn (qf-ext-add (unsigned-byte 64)) ((size (unsigned-byte 8)) (a (unsigned-byte 128)) (b (unsigned-byte 128)))
  (let* ((pa (qu-parts a)) (pb (qu-parts b)) (sub (logxor (qp-sign pa) (qp-sign pb)))
         (rexp (cond ((= (qp-cls pa) +qc-zero+) (qu-exp b))
                     ((= (qp-cls pb) +qc-zero+) (qu-exp a))
                     ((> (qu-exp a) (qu-exp b)) (max (- (qp-exp pa) sub) (qu-exp b)))
                     (t (max (- (qp-exp pb) sub) (qu-exp a))))))
    (declare (type (signed-byte 32) rexp))
    (mcall qf-round-ext size (mcall qf-addsub pa pb) rexp (logand (qu-sign a) (qu-sign b)))))

;; fQFMPY's extended arm: the exponent the operands' sum; the deferred sign their signs and their
;; parts' signs, and both parts negative
(defhexfn (qf-ext-mpy (unsigned-byte 64)) ((size (unsigned-byte 8)) (a (unsigned-byte 128)) (b (unsigned-byte 128)))
  (let ((defer (logxor (qu-sign a) (qu-sign b) (qp-sign a) (qp-sign b) (logand (qp-sign a) (qp-sign b)))))
    (mcall qf-round-ext size (mcall qf-mul (qu-parts a) (qu-parts b)) (+ (qu-exp a) (qu-exp b)) defer)))

;;; ---- the operations ----------------------------------------------------------------------------

;; legacy_qf_add: the exponent is the larger operand's, at least the other's significand's
(defhexfn (qf-legacy-add (unsigned-byte 32)) ((size (unsigned-byte 8)) (a (unsigned-byte 128)) (b (unsigned-byte 128)))
  (let* ((r (mcall qf-addsub (qu-parts a) (qu-parts b)))
         (exp (if (> (qu-exp a) (qu-exp b)) (max (qp-exp a) (qu-exp b)) (max (qp-exp b) (qu-exp a)))))
    (mcall qf-rnd-sat size exp r)))

;; legacy_qf_mpy: the exponent is the operands' sum
(defhexfn (qf-legacy-mpy (unsigned-byte 32)) ((size (unsigned-byte 8)) (a (unsigned-byte 128)) (b (unsigned-byte 128)))
  (mcall qf-rnd-sat size (+ (qu-exp a) (qu-exp b)) (mcall qf-mul (qu-parts a) (qu-parts b))))

;; fQFADD, fQFMPY: a result R (the element << 4, its extension bits below), by the model's format
(defhexfn (qf-add (unsigned-byte 64)) ((size (unsigned-byte 8)) (a (unsigned-byte 128)) (b (unsigned-byte 128)))
  (cond ((< (hex-version) 79) (ash (mcall qf-legacy-add size a b) 4))
        ((or (qu-special-p a) (qu-special-p b)) (mcall qf-ext-special size 0 a b))
        (t (mcall qf-ext-add size a b))))
(defhexfn (qf-mpy (unsigned-byte 64)) ((size (unsigned-byte 8)) (a (unsigned-byte 128)) (b (unsigned-byte 128)))
  (cond ((< (hex-version) 79) (ash (mcall qf-legacy-mpy size a b) 4))
        ((or (qu-special-p a) (qu-special-p b)) (mcall qf-ext-special size 1 a b))
        (t (mcall qf-ext-mpy size a b))))

;; fCONVERT_QF32_TO_SF, _QF32_TO_HF, _QF16_TO_HF (legacy_conv_*): the value rounded to nearest even
(defmacro qf-conv (to u)
  (let ((v (gensym "U")))
    `(let ((,v ,u))
       (fround-parts ,to :rne (qu-sign ,v) (- (qp-exp ,v) 63) (qp-frac ,v)))))

;; qfloat_apply_inexact: a normal value whose R and Q differ moves by half its last bit: up (its frac's
;; bit 0 set) when positive, down when negative
(defmacro qf-apply-inexact (p ext)
  `(let ((p ,p) (l ,ext))
     (declare (type (unsigned-byte 128) p))
     (if (or (/= (qp-cls p) +qc-normal+) (= (ldb (byte 1 2) l) (ldb (byte 1 0) l)))
         p
         (if (= (qp-sign p) 0)
             (qp-make +qc-normal+ 0 (qp-exp p) (logior (qp-frac p) 1))
             (let ((f (- (qp-frac p) 1)))
               (if (< f #x8000000000000000)
                   (qp-make +qc-normal+ 1 (- (qp-exp p) 1) (wrap 64 (logior (ash f 1) 1)))
                   (qp-make +qc-normal+ 1 (qp-exp p) f)))))))

;; conv_sf_extqf32, conv_hf_extqf32, conv_hf_extqf16, conv_qf32_to_bf: a pattern's NaN or infinity (the
;; sign of the pattern), else the parts (moved when INEXACT) rounded to nearest even into TO
(defmacro qf-ext-conv (to size a ext inexact nan inf sbit)
  `(let* ((e (logand ,ext ,(if (= size 32) 15 3))) (raw (logior (ash ,a 4) e)))
     (declare (type (unsigned-byte 64) raw))
     (cond (,(if (= size 32) '(xq32-nan-p raw) '(xq16-nan-p raw))
            (if ,(if (= size 32) '(or (= raw +xq32-neg-nan+) (= raw +xq32-neg-nan-inexact+)) '(= raw +xq16-neg-nan+))
                ,(logior nan sbit) ,nan))
           (,(if (= size 32) '(xq32-inf-p raw) '(xq16-inf-p raw))
            (if ,(if (= size 32) '(or (= raw +xq32-neg-inf+) (= raw +xq32-neg-inf-inexact+)) '(= raw +xq16-neg-inf+))
                ,(logior inf sbit) ,inf))
           (t (let ((p (mcall qf-unpack-ext ,size ,a e)))
                (declare (type (unsigned-byte 128) p))
                ,@(when inexact '((setq p (qf-apply-inexact p e))))
                (if (= (qp-cls p) +qc-zero+)
                    0
                    (fround-parts ,to :rne (qp-sign p) (- (qp-exp p) 63) (qp-frac p))))))))

(defhexfn qf32-to-sf ((a (unsigned-byte 32)) (ext (unsigned-byte 8)))
  (if (< (hex-version) 79)
      (qf-conv :f32 (mcall qf-parse-qf32 a))
      (qf-ext-conv :f32 32 a ext t #x7FFFFFFF #x7F800000 #x80000000)))
(defhexfn qf32-to-hf ((a (unsigned-byte 32)) (ext (unsigned-byte 8)))
  (if (< (hex-version) 79)
      (qf-conv :f16 (mcall qf-parse-qf32 a))
      (qf-ext-conv :f16 32 a ext t #x7FFF #x7C00 #x8000)))
(defhexfn qf16-to-hf ((a (unsigned-byte 32)) (ext (unsigned-byte 8)))
  (let ((h (wrap 16 a)))
    (if (< (hex-version) 79)
        (qf-conv :f16 (mcall qf-parse-qf16 h))
        (qf-ext-conv :f16 16 h ext nil #x7FFF #x7C00 #x8000))))
;; V81's vconv_bf_qf32: always the extended format
(defhexfn qf32-to-bf ((a (unsigned-byte 32)) (ext (unsigned-byte 8)))
  (qf-ext-conv :bf16 32 a ext t #x7FFF #x7F80 #x8000))

;; qf_vilog2: the exponent of the parts (an element with its bits, or an sf or hf parsed), or the codes
;; of a zero, a NaN, an infinity. A qf16 element comes in as C's int16_t passed as uint32_t: sign-
;; extended, so (A << 4) of a negative one is never a pattern (QEMU's, as it compiles)
(defhexfn qf-ilog2-ext32 ((a (unsigned-byte 32)) (ext (unsigned-byte 8)))
  (let ((raw (logior (ash a 4) (logand ext 15))))
    (declare (type (unsigned-byte 64) raw))
    (cond ((xq32-nan-p raw) #x7FFFFFFF)
          ((xq32-inf-p raw) #x7FFFFFFE)
          (t (let ((p (mcall qf-unpack-ext 32 a ext)))
               (if (= (qp-cls p) +qc-zero+) #x80000000 (wrap 32 (qp-exp p))))))))
(defhexfn qf-ilog2-ext16 ((a (unsigned-byte 32)) (ext (unsigned-byte 8)))
  (let ((raw (wrap 32 (logior (ash a 4) (logand ext 3)))))
    (declare (type (unsigned-byte 32) raw))
    (cond ((xq16-nan-p raw) #x7FFF)
          ((xq16-inf-p raw) #x7FFE)
          (t (let ((p (mcall qf-unpack-ext 16 a ext)))
               (if (= (qp-cls p) +qc-zero+) #x8000 (wrap 32 (qp-exp p))))))))
(defhexfn qf-ilog2-ieee ((size (unsigned-byte 8)) (a (unsigned-byte 32)))
  (let ((u (if (= size 32) (mcall qf-parse-sf a) (mcall qf-parse-hf (wrap 16 a)))))
    (declare (type (unsigned-byte 128) u))
    (cond ((= (qu-zero u) 1) (if (= size 32) #x80000000 #x8000))
          ((= (qu-nan u) 1) (if (= size 32) #x7FFFFFFF #x7FFF))
          ((= (qu-inf u) 1) (if (= size 32) #x7FFFFFFE #x7FFE))
          (t (wrap 32 (qp-exp u))))))

;; parse_sf_daz: from V81 with USR.FPDAZ (bit 17, is_daz_mode) a subnormal reads as a zero (its
;; unfloat's exponent and sign kept)
(defhexfn (qf-parse-sf-daz (unsigned-byte 128)) ((a (unsigned-byte 32)))
  (let ((u (mcall qf-parse-sf a)))
    (if (and (>= (hex-version) 81) (logbitp 17 (aref (hex-c cpu) +c-usr+))
             (= (ldb (byte 8 23) a) 0) (/= (ldb (byte 23 0) a) 0))
        (qu-make (qp-make +qc-zero+ 0 0 0) (qu-exp u) (qu-inf u) (qu-nan u) (qu-sign u) 1)
        u)))

;; qf_max_sf, qf_min_sf, qf_max_hf, qf_min_hf (hvx_ieee_fp.c): +NaN above +inf, -NaN below -inf (the
;; NaN operand itself), else the IEEE maximum or minimum (hvxfp.lisp)
(defmacro qf-minmax (fmt a b max)
  `(let ((pa (and (fnan-p ,fmt ,a) (= (fsign ,fmt ,a) 0))) (na (and (fnan-p ,fmt ,a) (= (fsign ,fmt ,a) 1)))
          (pb (and (fnan-p ,fmt ,b) (= (fsign ,fmt ,b) 0))) (nb (and (fnan-p ,fmt ,b) (= (fsign ,fmt ,b) 1))))
      (cond ((or pa nb) ,(if max a b))
            ((or pb na) ,(if max b a))
            (t ,(if max `(fmax ,fmt ,a ,b) `(fmin ,fmt ,a ,b))))))
(defhexfn qf-max-sf ((a (unsigned-byte 32)) (b (unsigned-byte 32))) (qf-minmax :f32 a b t))
(defhexfn qf-min-sf ((a (unsigned-byte 32)) (b (unsigned-byte 32))) (qf-minmax :f32 a b nil))
(defhexfn qf-max-hf ((a (unsigned-byte 32)) (b (unsigned-byte 32)))
  (let ((a (wrap 16 a)) (b (wrap 16 b))) (qf-minmax :f16 a b t)))
(defhexfn qf-min-hf ((a (unsigned-byte 32)) (b (unsigned-byte 32)))
  (let ((a (wrap 16 a)) (b (wrap 16 b))) (qf-minmax :f16 a b nil)))

;;; ---- the semantics' f-macros ----------------------------------------------------------------------
;;;
;;; An unfloat local (`unfloat u = fPARSEHF(...)`) is a variable of the type :unfloat (csem.lisp), its
;;; members sign and exp places (qu-sign, qu-exp); the element types qf16 and qf32 are csem's
;;; *cs-vec-members*. The extension bits (GET_VEXT, SET_VEXT, fGETQFEXT_BIT, ...) are the vector's
;;; vext (hex-vext-get, hex-vext-put); a model before V79 has the legacy format and never reads them.

;; fPARSEQF_EXT: element I of the vector at BASE, with its bits from V79
(defmacro hex-qf-parse (size base i &environment env)
  (let ((b (gensym "B")) (k (gensym "I")))
    `(let ((,b ,base) (,k ,i))
       ,(if (hex-qfext-model-p env)
            `(mcall ,(if (= size 32) 'qf-parse-ext32 'qf-parse-ext16) (hex-velt ,b ,size ,k 31) (hex-vext-get ,b ,size ,k))
            `(mcall ,(if (= size 32) 'qf-parse-qf32 'qf-parse-qf16) (hex-velt ,b ,size ,k 31))))))

;; fQFADD, fQFMPY's write: element I of the vector at BASE <- the result R's element, its bits from V79
(defmacro hex-qf-put (size base i r &environment env)
  (let ((b (gensym "B")) (k (gensym "I")) (v (gensym "R")))
    `(let ((,b ,base) (,k ,i) (,v ,r))
       (declare (type (unsigned-byte 64) ,v))
       (setf (hex-velt ,b ,size ,k 31) (wrap ,size (ash ,v -4)))
       ,@(when (hex-qfext-model-p env) `((hex-vext-put ,b ,size ,k (logand ,v 15))))
       0)))

(defcprim fPARSEHF (a) (values `(mcall qf-parse-hf (wrap 16 ,(cs-expr a))) :unfloat))
(defcprim fPARSESF (a) (values `(mcall qf-parse-sf-daz (wrap 32 ,(cs-expr a))) :unfloat))
(defcprim fPARSEQF_EXT (size v idx)
  (unless (member size '(16 32)) (cfail "fPARSEQF_EXT of ~S" size))
  (values `(hex-qf-parse ,size ,(hex-vec-arg v "fPARSEQF_EXT") ,(cs-expr idx)) :unfloat))
(defcprim is_unfloat_neg (u) (values `(qu-neg ,(cs-expr u)) :s32))
(defcprim hex_unfloat_zero () (values 0 :unfloat))
(defcrw INIT_UNFLOAT (u) `(:decl :unfloat ,u (hex_unfloat_zero)))
(defcprim E_MIN_EXTQF16 () (values -15 :s32))
(defcprim E_MIN_EXTQF32 () (values -255 :s32))

;; fQFADD(SIZE, V, A, B), fQFMPY: V's element i (the loop's) and its bits <- the rounded sum or product
(defcprim fQFADD (size v a b)
  (values `(hex-qf-put ,size ,(hex-vec-arg v "fQFADD") ,(cs-expr 'i) (mcall qf-add ,size ,(cs-expr a) ,(cs-expr b))) :void))
(defcprim fQFMPY (size v a b)
  (values `(hex-qf-put ,size ,(hex-vec-arg v "fQFMPY") ,(cs-expr 'i) (mcall qf-mpy ,size ,(cs-expr a) ,(cs-expr b))) :void))

(defcprim fCONVERT_QF32_TO_SF (a aext)
  (values `(mcall qf32-to-sf (wrap 32 ,(cs-expr a)) (wrap 8 ,(cs-expr aext))) :u32))
(defcprim fCONVERT_QF32_TO_HF (a aext)
  (values `(mcall qf32-to-hf (wrap 32 ,(cs-expr a)) (wrap 8 ,(cs-expr aext))) :u16))
(defcprim fCONVERT_QF16_TO_HF (a aext)
  (values `(mcall qf16-to-hf (wrap 32 ,(cs-expr a)) (wrap 8 ,(cs-expr aext))) :u16))
(defcprim fCONVERT_QF32_TO_BF (a aext)
  (values `(mcall qf32-to-bf (wrap 32 ,(cs-expr a)) (wrap 8 ,(cs-expr aext))) :u16))

;; fQF_VILOG2(TYPE, A, AEXT)
(defcprim fQF_VILOG2 (type a aext)
  (let ((ty (symbol-name type)) (af (cs-expr a)) (ef (cs-expr aext)))
    (values (cond ((string= ty "EXTQF32") `(mcall qf-ilog2-ext32 (wrap 32 ,af) (wrap 8 ,ef)))
                  ((string= ty "EXTQF16") `(mcall qf-ilog2-ext16 (wrap 32 (sext 16 ,af)) (wrap 8 ,ef)))
                  ((string= ty "SF") `(mcall qf-ilog2-ieee 32 (wrap 32 ,af)))
                  ((string= ty "HF") `(mcall qf-ilog2-ieee 16 (wrap 16 ,af)))
                  (t (cfail "fQF_VILOG2 of ~A" ty)))
            :s32)))

;; the extension bits: GET_VEXT(V, I, SIZE), GET_VEXT_PAIR(VV, K, I, SIZE), SET_VEXT(V, I, SIZE, VAL);
;; fGETQFEXT_BIT(V, N), fSETQFEXT_BIT(V, N, VAL) the vector's 128 bits one at a time
(defcprim GET_VEXT (v i size)
  (values `(hex-vext-get ,(hex-vec-arg v "GET_VEXT") ,size ,(cs-expr i)) :u8))
(defcprim GET_VEXT_PAIR (vv k i size)
  (values `(hex-vext-get ,(hex-vec-arg `(:index (:member ,vv v) ,k) "GET_VEXT_PAIR") ,size ,(cs-expr i)) :u8))
(defcprim SET_VEXT (v i size val)
  (values `(progn (hex-vext-put ,(hex-vec-arg v "SET_VEXT") ,size ,(cs-expr i) ,(cs-expr val)) 0) :void))
(defcprim fGETQFEXT_BIT (v n)
  (values `(hex-vext-bit ,(hex-vec-arg v "fGETQFEXT_BIT") ,(cs-expr n)) :s32))
(defcprim fSETQFEXT_BIT (v n val)
  (values `(let ((k ,(cs-expr n)) (b ,(hex-vec-arg v "fSETQFEXT_BIT")))
             (setf (aref (hex-vext cpu) (+ b (logand (ash k -2) 31)))
                   (logior (logand (aref (hex-vext cpu) (+ b (logand (ash k -2) 31))) (logxor 15 (ash 1 (logand k 3))))
                           (ash (logand ,(cs-expr val) 1) (logand k 3))))
             0)
          :void))

;; fCONVERT_F8_TO_QF16(V, A) (V81's vconv_qf16_f8): the FP8 NaN to the negative qf16 NaN pattern, any
;; other through hf (bias 7: twice the value) plus a zero of the least exponent, as vconv_qf16_hf
(defcprim hex_xq16_neg_nan_elt () (values (ash +xq16-neg-nan+ -4) :s32))
(defcrw fCONVERT_F8_TO_QF16 (v a)
  `(:if (:eq ,a 128)
        (progn (:= (:index (:member ,v qf16) i) (hex_xq16_neg_nan_elt))
               (SET_VEXT ,v i 16 ,(logand +xq16-neg-nan+ 3)))
        (progn (:decl :unfloat hex_f8u (fPARSEHF (f8_bias7_to_f16 ,a)))
               (INIT_UNFLOAT hex_f8v)
               (:= (:member hex_f8v exp) E_MIN_EXTQF16)
               (:= (:member hex_f8v sign) 1)
               (fQFADD 16 ,v hex_f8u hex_f8v))))

(defcprim qf_max_sf (a b &rest ignore) (declare (ignore ignore)) (values `(mcall qf-max-sf (wrap 32 ,(cs-expr a)) (wrap 32 ,(cs-expr b))) :u32))
(defcprim qf_min_sf (a b &rest ignore) (declare (ignore ignore)) (values `(mcall qf-min-sf (wrap 32 ,(cs-expr a)) (wrap 32 ,(cs-expr b))) :u32))
(defcprim qf_max_hf (a b &rest ignore) (declare (ignore ignore)) (values `(mcall qf-max-hf (wrap 32 ,(cs-expr a)) (wrap 32 ,(cs-expr b))) :u16))
(defcprim qf_min_hf (a b &rest ignore) (declare (ignore ignore)) (values `(mcall qf-min-hf (wrap 32 ,(cs-expr a)) (wrap 32 ,(cs-expr b))) :u16))
