;;;; dfp.lisp - decimal floating point: the densely packed decimal formats and the arithmetic on them.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [IEEE754] (2019) 3.5.2, table 3.3 and 3.4 (the DPD declets), and [ZPOP] chapter 20: the formats 20-3 to 20-7, the
;;;; preferred quantum 20-10, rounding and range 20-11 to 20-14, each instruction's figure; chapter 9 for the rounding
;;;; methods (9-13) and the exceptions (9-18 to 9-22). A format is its code of TEST DATA CLASS's family: 2 short, 3 long,
;;;; 4 extended, of P = 7, 16 or 34 digits.
;;;;
;;;; A finite number is (-1)^S C 10^Q, C an integer of at most P digits and Q the "right-units-view" exponent: the
;;;; quantum is 10^Q, and the numbers of one value with different quanta are its cohort. The exact result of an operation
;;;; is an integer of at most 76 digits, 256 bits, and a sticky bit for what lies below it; DFP-ROUND-TO rounds it once.
;;;;
;;;; A function gives a word as bfp128.lisp's do, value and exceptions, with 128 more for the quantum exception's
;;;; condition (9-21). The rounding codes are the FPC's DFP rounding modes: 0 nearest, ties to even; 1 toward zero; 2 up;
;;;; 3 down; 4 nearest, ties away from zero; 5 nearest, ties toward zero; 6 away from zero; 7 to prepare for shorter
;;;; precision. To these a caller adds 8 for an enabled overflow trap and 16 for an enabled underflow trap.

(in-package :isa.s390)

(defmacro dfp-digits (fmt) `(bfp-by ,fmt 7 16 34))
(defmacro dfp-qmin (fmt) `(bfp-by ,fmt -101 -398 -6176))
(defmacro dfp-qmax (fmt) `(bfp-by ,fmt 90 369 6111))
(defmacro dfp-trailing (fmt) "the declets after the leftmost digit" `(bfp-by ,fmt 2 5 11))
(defmacro dfp-cont (fmt) "the bits of the exponent after the first two" `(bfp-by ,fmt 6 8 12))
(defmacro s390-u256 (form) `(the (unsigned-byte 256) ,form))

;;; ---- Declets ----------------------------------------------------------------

(defun dpd-decode (d)
  "the number 0 to 999 of a declet, canonical or not"
  (declare (type (unsigned-byte 10) d))
  (let* ((hi (bit-field d 7 3)) (mid (bit-field d 4 3)) (lo (bit-field d 0 3)) (r (logand hi 1)) (u (logand mid 1))
         (y (logand lo 1)) (pq (logand hi 6)) (st (logand mid 6)) (wx (ash lo -1)) (a hi) (b mid) (c lo))
    (declare (type u8 a b c))
    (when (= (bit-at d 3) 1)
      (cond ((= wx 0) (setq c (+ 8 y)))
            ((= wx 1) (setq b (+ 8 u) c (+ st y)))
            ((= wx 2) (setq a (+ 8 r) c (+ pq y)))
            ((= st 0) (setq a (+ 8 r) b (+ 8 u) c (+ pq y)))
            ((= st 2) (setq a (+ 8 r) b (+ pq u) c (+ 8 y)))
            ((= st 4) (setq b (+ 8 u) c (+ 8 y)))
            (t (setq a (+ 8 r) b (+ 8 u) c (+ 8 y)))))
    (wrap 10 (+ (* 100 a) (* 10 b) c))))

(defun dpd-encode (n)
  "the canonical declet of 0 to 999"
  (declare (type (unsigned-byte 10) n))
  (let* ((a (floor n 100)) (b (rem (floor n 10) 10)) (c (rem n 10)) (a0 (logand a 1)) (b0 (logand b 1)) (c0 (logand c 1))
         (al (logand a 6)) (bl (logand b 6)) (cl (logand c 6)) (big (logior (ash (ash a -3) 2) (ash (ash b -3) 1) (ash c -3))))
    (declare (type u8 a b c a0 b0 c0 al bl cl big))
    (wrap 10
          (case big
            (0 (logior (ash a 7) (ash b 4) c))
            (1 (logior (ash a 7) (ash b 4) 8 c0))
            (2 (logior (ash a 7) (ash cl 4) (ash b0 4) 10 c0))
            (4 (logior (ash cl 7) (ash a0 7) (ash b 4) 12 c0))
            (6 (logior (ash cl 7) (ash a0 7) (ash b0 4) 14 c0))
            (5 (logior (ash bl 7) (ash a0 7) #x20 (ash b0 4) 14 c0))
            (3 (logior (ash a 7) #x40 (ash b0 4) 14 c0))
            (t (logior (ash a0 7) #x60 (ash b0 4) 14 c0))))))

;;; ---- The fields -------------------------------------------------------------

(defmacro def-dfp (name (&rest args) type doc &body body)
  "NAME, a function of a format and an operand of 128 bits"
  `(defun ,name (fmt ,@args)
     ,doc
     (declare (type u4 fmt) (type u128 ,@args) (ignorable fmt))
     (the ,type (progn ,@body))))

(def-dfp dfp-comb (x) u5 "bits 1-5 of the format" (wrap 5 (ash x (- 5 (bfp-sign-pos fmt)))))
(def-dfp dfp-class (x) u2 "0 a finite number, 1 an infinity, 2 a quiet and 3 a signalling NaN"
  (let ((g (dfp-comb fmt x)))
    (cond ((< g 30) 0) ((= g 30) 1) (t (+ 2 (wrap 1 (ash x (- 6 (bfp-sign-pos fmt)))))))))
(def-dfp dfp-coef (x) u128 "the integer of the digits; an infinity's or a NaN's leftmost digit is a zero"
  (let ((g (dfp-comb fmt x)) (n (dfp-trailing fmt)) (v 0))
    (declare (type u128 v) (type u8 n))
    (setq v (cond ((>= g 30) 0) ((>= g 24) (+ 8 (logand g 1))) (t (logand g 7))))
    (dotimes (k n)
      (setq v (wrap 128 (+ (* v 1000) (dpd-decode (wrap 10 (ash x (* -10 (- (- n 1) k)))))))))
    v))
(def-dfp dfp-biased (x) (unsigned-byte 14) "a finite number's biased exponent"
  (let* ((g (dfp-comb fmt x)) (n (dfp-cont fmt)) (top (if (>= g 24) (logand (ash g -1) 3) (ash g -3))))
    (declare (type u8 n))
    (wrap 14 (logior (ash top n) (logand (wrap 14 (ash x (* -10 (dfp-trailing fmt)))) (- (ash 1 n) 1))))))
(def-dfp dfp-q (x) s32 "a finite number's exponent Q" (+ (dfp-biased fmt x) (dfp-qmin fmt)))

(defun dfp-tail (fmt c)
  "the declets of the rightmost P-1 digits of C"
  (declare (type u4 fmt) (type u128 c))
  (let ((r 0) (x c))
    (declare (type u128 r x))
    (dotimes (k (dfp-trailing fmt))
      (setq r (logior r (wrap 128 (ash (dpd-encode (wrap 10 (rem x 1000))) (* 10 k)))) x (floor x 1000)))
    r))
(defun dfp-special (fmt sign class c)
  "an infinity or a NaN with the rightmost P-1 digits of C after it"
  (declare (type u4 fmt) (type u1 sign) (type u2 class) (type u128 c))
  (let ((top (bfp-sign-pos fmt)))
    (bfp-signed fmt sign
                (logior (ash (case class (1 #x78) (2 #x7C) (t #x7E)) (- top 7)) (dfp-tail fmt c)))))
(defun dfp-number (fmt sign biased c)
  "the canonical number of C, at most P digits, and the biased exponent"
  (declare (type u4 fmt) (type u1 sign) (type (unsigned-byte 14) biased) (type u128 c))
  (let* ((n (dfp-cont fmt)) (lead (wrap 4 (floor c (s390-pow10 (- (dfp-digits fmt) 1))))) (top (ash biased (- n)))
         (g (if (>= lead 8) (logior 24 (ash top 1) (logand lead 1)) (logior (ash top 3) lead))))
    (declare (type u8 n g))
    (bfp-signed fmt sign
                (logior (wrap 128 (ash g (- (bfp-sign-pos fmt) 5)))
                        (wrap 128 (ash (logand biased (- (ash 1 n) 1)) (* 10 (dfp-trailing fmt))))
                        (dfp-tail fmt c)))))

(defmacro dfp-invalid (fmt) "the default quiet NaN, invalid" `(bfp-word (dfp-special ,fmt 0 2 0) 1))
(defmacro dfp-infinity (fmt sign) `(dfp-special ,fmt ,sign 1 0))
(defmacro dfp-zero-p (fmt x) `(b2i (and (= (dfp-class ,fmt ,x) 0) (= (dfp-coef ,fmt ,x) 0))))

;;; ---- Integers of 76 digits --------------------------------------------------

(defun pow10w (k)
  "10^K, K at most 76"
  (declare (type u8 k))
  (let ((p 1))
    (declare (type (unsigned-byte 256) p))
    (dotimes (i k) (setq p (wrap 256 (* p 10))))
    p))
(defun digits-of (n)
  "the number of decimal digits of N, 0 for zero"
  (declare (type (unsigned-byte 256) n))
  (if (= n 0)
      0
      (let ((d (ash (* (integer-length n) 1233) -12)))       ; log10(2) from below, to the digit or one less
        (declare (type s32 d))
        (if (>= n (pow10w (wrap 8 d))) (+ d 1) d))))

(defun dfp-increment (mode sign last part)
  "1 when a magnitude whose last digit is LAST moves up: PART of its unit was lost, 0 none, 1 less than half, 2 half, 3
   more"
  (declare (type u3 mode) (type u1 sign) (type u8 last) (type u2 part))
  (if (= part 0)
      0
      (b2i (case mode
             (0 (or (= part 3) (and (= part 2) (= (logand last 1) 1))))
             (1 nil)
             (2 (= sign 0))
             (3 (= sign 1))
             (4 (>= part 2))
             (5 (= part 3))
             (6 t)
             (t (or (= last 0) (= last 5)))))))

(defun dfp-drop (mode sign n k sticky)
  "bits 3 up: N (and a little more with STICKY) without its last K digits, rounded; bit 2 whether it moved up, bits 0-1
   the part lost"
  (declare (type u3 mode) (type u1 sign sticky) (type (unsigned-byte 256) n) (type s32 k))
  (if (> k (digits-of n))
      ;; less than a tenth of the unit
      (let* ((part (if (or (/= n 0) (= sticky 1)) 1 0)) (up (dfp-increment mode sign 0 part)))
        (wrap 256 (logior (ash up 3) (ash up 2) part)))
      (let* ((u (pow10w (wrap 8 k))) (m (floor n u)) (r (wrap 256 (- n (wrap 256 (* m u))))) (twice (wrap 256 (* 2 r)))
             (part (cond ((and (= r 0) (= sticky 0)) 0) ((< twice u) 1) ((and (= twice u) (= sticky 0)) 2) (t 3)))
             (up (dfp-increment mode sign (wrap 8 (rem m 10)) part)))
        (declare (type (unsigned-byte 256) u m r twice) (type u2 part))
        (wrap 256 (logior (ash (wrap 253 (+ m up)) 3) (ash up 2) part)))))

;;; ---- Rounding to a format ---------------------------------------------------

(defun dfp-clamp (fmt q)
  (declare (type u4 fmt) (type s32 q))
  (max (dfp-qmin fmt) (min q (dfp-qmax fmt))))
(defun dfp-zero (fmt sign want)
  "the word of a zero with the exponent nearest to WANT"
  (declare (type u4 fmt) (type u1 sign) (type s32 want))
  (let ((q (dfp-clamp fmt want)))
    (bfp-word (dfp-number fmt sign (wrap 14 (- q (dfp-qmin fmt))) 0) (if (= q want) 0 128))))

(defun dfp-toward (m q want digits)
  "the member of M 10^Q's cohort, of at most DIGITS digits, with the exponent nearest to WANT: its integer. The exponent
   is Q and what DFP-MOVED says"
  (declare (type u128 m) (type s32 q want) (type u8 digits))
  (let ((c m) (e q) (limit (s390-pow10 (- digits 1))))
    (declare (type u128 c limit) (type s32 e))
    (loop while (and (< e want) (= (rem c 10) 0)) do (setq c (floor c 10) e (+ e 1)))
    (loop while (and (> e want) (< c limit)) do (setq c (wrap 128 (* c 10)) e (- e 1)))
    c))
(defmacro dfp-moved (m c) "the digits that DFP-TOWARD took from M to C, less than zero for those it added"
  `(- (digits-of ,m) (digits-of ,c)))

(defun dfp-scale (fmt holder)
  "the exponent by which a trapped result is scaled: the format's own, or for LOAD ROUNDED the source's (20-12)"
  (declare (type u4 fmt holder))
  (cond ((/= fmt holder) (if (= holder 3) 192 3072)) ((= fmt 3) 576) (t 9216)))

(defun dfp-round-to (fmt holder rm sign q n sticky want)
  "the word of (-1)^SIGN N 10^Q, N not zero, in the format; with STICKY one the value is a little greater, and N then has
   two digits more than the format. WANT is the preferred exponent of an exact result; an inexact one gets the smallest.
   HOLDER is the format of a trapped overflow's or underflow's scaled number"
  (declare (type u4 fmt holder) (type u5 rm) (type u1 sign sticky) (type s32 q want) (type (unsigned-byte 256) n))
  (let* ((mode (wrap 3 rm)) (p (dfp-digits fmt)) (qmin (dfp-qmin fmt)) (qmax (dfp-qmax fmt)) (len (digits-of n))
         (tiny (b2i (< (+ len q) (+ p qmin)))) (below (logand tiny (bit-at rm 4)))       ; an underflow that traps
         (k (max 0 (- len p) (if (and (= tiny 1) (= below 0)) (- qmin q) 0)))
         (r (dfp-drop mode sign n k sticky)) (m (wrap 128 (ash r -3))) (part (wrap 2 r)) (up (bit-at r 2)) (e (+ q k))
         (c 0) (over 0) (flags 0))
    (declare (type u8 p) (type s32 qmin qmax len k e) (type u1 tiny below up over) (type (unsigned-byte 256) r)
             (type u128 m c) (type u2 part) (type u8 flags))
    (when (= m (s390-pow10 p)) (setq m (floor m 10) e (+ e 1)))
    (setq over (b2i (> (+ (digits-of m) e) (+ p qmax))) c m
          flags (logior (if (/= part 0) 144 0) (ash (logand tiny (b2i (/= part 0))) 3) (ash tiny 5) (ash up 6)))
    (cond ((or (= below 1) (and (= over 1) (= (bit-at rm 3) 1)))
           (when (= part 0) (setq c (dfp-toward m e want p) e (+ e (dfp-moved m c))))
           (let ((s (dfp-scale fmt holder)))
             (declare (type s32 s))
             (setq e (if (= over 1) (- e s) (+ e s))))
           (bfp-word (dfp-number holder sign (wrap 14 (- e (dfp-qmin holder))) c) (logior flags (ash over 2))))
          ((= over 1)
           (if (or (= mode 1) (= mode 7) (and (= mode 2) (= sign 1)) (and (= mode 3) (= sign 0)))
               (bfp-word (dfp-number fmt sign (wrap 14 (- qmax qmin)) (- (s390-pow10 p) 1)) 148)
               (bfp-word (dfp-infinity fmt sign) 212)))
          (t (when (= part 0)
               (setq c (dfp-toward m e (dfp-clamp fmt want) p) e (+ e (dfp-moved m c)))
               (when (/= e want) (setq flags (logior flags 128))))
             (bfp-word (dfp-number fmt sign (wrap 14 (- e qmin)) c) flags)))))

;;; ---- Arithmetic -------------------------------------------------------------

(defun dfp-nan (fmt a b)
  "the word for two operands of which one is a NaN (figure 20-11): the first signalling one, else the first, canonical
   and quiet; zero when neither is"
  (declare (type u4 fmt) (type u128 a b))
  (let* ((ka (dfp-class fmt a)) (kb (dfp-class fmt b)) (x (if (or (= ka 3) (and (= ka 2) (/= kb 3))) a b)))
    (declare (type u128 x))
    (if (and (< ka 2) (< kb 2))
        0
        (bfp-word (dfp-special fmt (bfp-sign fmt x) 2 (dfp-coef fmt x)) (b2i (= (dfp-class fmt x) 3))))))

(defun dfp-add (fmt rm a b)
  (declare (type u4 fmt) (type u5 rm) (type u128 a b))
  (let ((nan (dfp-nan fmt a b)) (sa (bfp-sign fmt a)) (sb (bfp-sign fmt b)) (ka (dfp-class fmt a)) (kb (dfp-class fmt b)))
    (declare (type (unsigned-byte 256) nan) (type u1 sa sb) (type u2 ka kb))
    (cond
      ((/= nan 0) nan)
      ((= ka 1) (if (and (= kb 1) (/= sa sb)) (dfp-invalid fmt) (bfp-word (dfp-infinity fmt sa) 0)))
      ((= kb 1) (bfp-word (dfp-infinity fmt sb) 0))
      (t
       (let* ((swap (b2i (< (dfp-q fmt a) (dfp-q fmt b)))) (x (if (= swap 1) b a)) (y (if (= swap 1) a b))
              (sx (bfp-sign fmt x)) (sy (bfp-sign fmt y)) (qx (dfp-q fmt x)) (qy (dfp-q fmt y)) (d (- qx qy))
              (cx (dfp-coef fmt x)) (cy (dfp-coef fmt y)) (zero (if (= sa sb) sa (b2i (= (wrap 3 rm) 3)))))
         (declare (type u1 swap sx sy zero) (type s32 qx qy d) (type u128 x y cx cy))
         (cond
           ((and (= cx 0) (= cy 0)) (dfp-zero fmt zero qy))
           ((= cx 0) (dfp-round-to fmt fmt rm sy qy cy 0 qy))
           ((= cy 0) (dfp-round-to fmt fmt rm sx qx cx 0 qy))
           (t
            ;; X, of the larger exponent, takes at most 40 digits of zero; what of Y then lies below them is a sticky bit
            (let* ((up (min d 40)) (mx (wrap 256 (* cx (pow10w (wrap 8 up))))) (r (dfp-drop 1 0 cy (- d up) 0))
                   (my (ash r -3)) (low (b2i (/= (wrap 2 r) 0))) (e (- qx up)))
              (declare (type s32 up e) (type (unsigned-byte 256) mx r my) (type u1 low))
              (cond ((= sx sy) (dfp-round-to fmt fmt rm sx e (wrap 256 (+ mx my)) low qy))
                    ((and (= mx my) (= low 0)) (dfp-zero fmt zero qy))
                    ((> mx my) (dfp-round-to fmt fmt rm sx e (wrap 256 (- mx my low)) low qy))
                    (t (dfp-round-to fmt fmt rm sy e (- my mx) low qy)))))))))))

(defun dfp-minus (fmt x)
  "the operand subtracted: its sign inverted, when it is a number"
  (declare (type u4 fmt) (type u128 x))
  (if (>= (dfp-class fmt x) 2) x (logxor x (ash 1 (bfp-sign-pos fmt)))))

(defun dfp-mul (fmt rm a b)
  (declare (type u4 fmt) (type u5 rm) (type u128 a b))
  (let ((nan (dfp-nan fmt a b)) (s (logxor (bfp-sign fmt a) (bfp-sign fmt b))) (ka (dfp-class fmt a)) (kb (dfp-class fmt b)))
    (declare (type (unsigned-byte 256) nan) (type u1 s) (type u2 ka kb))
    (cond ((/= nan 0) nan)
          ((or (= ka 1) (= kb 1))
           (if (or (= (dfp-zero-p fmt a) 1) (= (dfp-zero-p fmt b) 1)) (dfp-invalid fmt) (bfp-word (dfp-infinity fmt s) 0)))
          (t (let ((n (wrap 256 (* (dfp-coef fmt a) (dfp-coef fmt b)))) (q (+ (dfp-q fmt a) (dfp-q fmt b))))
               (declare (type (unsigned-byte 256) n) (type s32 q))
               (if (= n 0) (dfp-zero fmt s q) (dfp-round-to fmt fmt rm s q n 0 q)))))))

(defun dfp-div (fmt rm a b)
  (declare (type u4 fmt) (type u5 rm) (type u128 a b))
  (let ((nan (dfp-nan fmt a b)) (s (logxor (bfp-sign fmt a) (bfp-sign fmt b))) (ka (dfp-class fmt a)) (kb (dfp-class fmt b))
        (ca (dfp-coef fmt a)) (cb (dfp-coef fmt b)))
    (declare (type (unsigned-byte 256) nan) (type u1 s) (type u2 ka kb) (type u128 ca cb))
    (cond ((/= nan 0) nan)
          ((= ka 1) (if (= kb 1) (dfp-invalid fmt) (bfp-word (dfp-infinity fmt s) 0)))
          ((= kb 1) (bfp-word (dfp-number fmt s 0 0) 128))
          ((= cb 0) (if (= ca 0) (dfp-invalid fmt) (bfp-word (dfp-infinity fmt s) 2)))
          (t
           (let* ((want (- (dfp-q fmt a) (dfp-q fmt b))) (k (- 76 (digits-of ca))) (n (wrap 256 (* ca (pow10w (wrap 8 k)))))
                  (c (floor n cb)) (rest (b2i (/= n (wrap 256 (* c cb)))))
                  (w (if (= ca 0) (dfp-zero fmt s want) (dfp-round-to fmt fmt rm s (- want k) c rest want)))
                  (r (wrap 128 w)))
             (declare (type s32 want k) (type (unsigned-byte 256) n c w) (type u1 rest) (type u128 r))
             ;; of the exact quotients only those at an end of the exponents' range have the quantum condition (9-21)
             (if (or (= (bit-at w 132) 1) (= (dfp-class fmt r) 1)
                     (and (= (dfp-q fmt r) (dfp-qmax fmt)) (/= want (dfp-qmax fmt)) (= (rem (dfp-coef fmt r) 10) 0))
                     (and (= (dfp-q fmt r) (dfp-qmin fmt)) (< want (dfp-qmin fmt))))
                 w
                 (bfp-word r (logand (bit-field w 128 8) 127))))))))

(defun dfp-order (fmt a b)
  "A against B: 0 equal, 1 low, 2 high, 3 unordered"
  (declare (type u4 fmt) (type u128 a b))
  (let* ((ka (dfp-class fmt a)) (kb (dfp-class fmt b)) (za (dfp-zero-p fmt a)) (zb (dfp-zero-p fmt b)) (sa (bfp-sign fmt a))
         (sb (bfp-sign fmt b)) (na (digits-of (dfp-coef fmt a))) (nb (digits-of (dfp-coef fmt b))) (qa 0) (qb 0) (o 0))
    (declare (type u2 ka kb o) (type u1 za zb sa sb) (type s32 na nb qa qb))
    (cond ((or (>= ka 2) (>= kb 2)) 3)
          ((and (= za 1) (= zb 1)) 0)
          ((= za 1) (if (= sb 1) 2 1))
          ((= zb 1) (if (= sa 1) 1 2))
          ((/= sa sb) (if (= sa 1) 1 2))
          (t
           ;; the magnitudes: O 2 when A's is the greater
           (setq qa (if (= ka 1) 0 (dfp-q fmt a)) qb (if (= kb 1) 0 (dfp-q fmt b)))
           (cond ((or (= ka 1) (= kb 1)) (setq o (cond ((= ka kb) 0) ((= ka 1) 2) (t 1))))
                 ((/= (+ na qa) (+ nb qb)) (setq o (if (> (+ na qa) (+ nb qb)) 2 1)))
                 ;; the same leading place: the exponents are at most 33 apart
                 (t (let ((x (wrap 256 (* (dfp-coef fmt a) (pow10w (wrap 8 (max 0 (- qa qb)))))))
                          (y (wrap 256 (* (dfp-coef fmt b) (pow10w (wrap 8 (max 0 (- qb qa))))))))
                      (declare (type (unsigned-byte 256) x y))
                      (setq o (cond ((= x y) 0) ((> x y) 2) (t 1))))))
           (if (and (= sa 1) (/= o 0)) (- 3 o) o)))))

;;; ---- Rounding inside a format -----------------------------------------------

(defun dfp-integral (fmt rm x)
  "LOAD FP INTEGER (figure 20-25): a quantum below one becomes one"
  (declare (type u4 fmt) (type u5 rm) (type u128 x))
  (let ((s (bfp-sign fmt x)) (q (if (= (dfp-class fmt x) 0) (dfp-q fmt x) 0)))
    (declare (type u1 s) (type s32 q))
    (cond ((>= (dfp-class fmt x) 2) (dfp-nan fmt x x))
          ((= (dfp-class fmt x) 1) (bfp-word (dfp-infinity fmt s) 0))
          ((>= q 0) (bfp-word (dfp-number fmt s (dfp-biased fmt x) (dfp-coef fmt x)) 0))
          (t (let ((r (dfp-drop (wrap 3 rm) s (dfp-coef fmt x) (- q) 0)))
               (declare (type (unsigned-byte 256) r))
               (bfp-word (dfp-number fmt s (wrap 14 (- (dfp-qmin fmt))) (wrap 128 (ash r -3)))
                         (logior 128 (if (= (wrap 2 r) 0) 0 16) (ash (bit-at r 2) 6))))))))

(defun dfp-quantize (fmt rm b c)
  "C with the quantum of B (figures 20-27, 20-28)"
  (declare (type u4 fmt) (type u5 rm) (type u128 b c))
  (let ((nan (dfp-nan fmt b c)) (kb (dfp-class fmt b)) (kc (dfp-class fmt c)) (s (bfp-sign fmt c)) (n (dfp-coef fmt c)))
    (declare (type (unsigned-byte 256) nan) (type u2 kb kc) (type u1 s) (type u128 n))
    (cond ((/= nan 0) nan)
          ((and (= kb 1) (= kc 1)) (bfp-word (dfp-infinity fmt s) 0))
          ((or (= kb 1) (= kc 1)) (dfp-invalid fmt))
          (t (let ((d (- (dfp-q fmt c) (dfp-q fmt b))) (e (dfp-biased fmt b)))
               (declare (type s32 d) (type (unsigned-byte 14) e))
               (cond ((= n 0) (bfp-word (dfp-number fmt s e 0) (if (= d 0) 0 128)))
                     ((and (> d 0) (> (+ d (digits-of n)) (dfp-digits fmt))) (dfp-invalid fmt))
                     ((>= d 0) (bfp-word (dfp-number fmt s e (wrap 128 (* n (s390-pow10 (wrap 8 d))))) (if (= d 0) 0 128)))
                     (t (let ((r (dfp-drop (wrap 3 rm) s n (- d) 0)))
                          (declare (type (unsigned-byte 256) r))
                          (bfp-word (dfp-number fmt s e (wrap 128 (ash r -3)))
                                    (logior 128 (if (= (wrap 2 r) 0) 0 16) (ash (bit-at r 2) 6)))))))))))

(defun dfp-reround (fmt rm k c)
  "C rounded to K significant digits, when it has more (figure 20-29)"
  (declare (type u4 fmt) (type u5 rm) (type u8 k) (type u128 c))
  (let* ((kc (dfp-class fmt c)) (s (bfp-sign fmt c)) (n (dfp-coef fmt c)) (drop (- (digits-of n) k)))
    (declare (type u2 kc) (type u1 s) (type u128 n) (type s32 drop))
    (cond ((>= kc 2) (dfp-nan fmt c c))
          ((= kc 1) (bfp-word (dfp-infinity fmt s) 0))
          ((or (= k 0) (<= drop 0)) (bfp-word (dfp-number fmt s (dfp-biased fmt c) n) 0))
          (t (let* ((r (dfp-drop (wrap 3 rm) s n drop 0)) (m (wrap 128 (ash r -3))) (e (+ (dfp-q fmt c) drop)))
               (declare (type (unsigned-byte 256) r) (type u128 m) (type s32 e))
               (when (= m (s390-pow10 k)) (setq m (floor m 10) e (+ e 1)))
               (if (> e (dfp-qmax fmt))
                   (dfp-invalid fmt)
                   (bfp-word (dfp-number fmt s (wrap 14 (- e (dfp-qmin fmt))) m)
                             (logior 128 (if (= (wrap 2 r) 0) 0 16) (ash (bit-at r 2) 6)))))))))

;;; ---- Between formats, and integers ------------------------------------------

(defun dfp-convert (to fmt rm x quiet)
  "X of the format FMT in the format TO, longer or shorter. A special keeps its rightmost digits; with QUIET (the XiC
   control) one an infinity keeps them too, and a signalling NaN stays one and is no exception (figure 20-24)"
  (declare (type u4 to fmt) (type u5 rm) (type u128 x) (type u1 quiet))
  (let ((k (dfp-class fmt x)) (s (bfp-sign fmt x)) (n (dfp-coef fmt x)))
    (declare (type u2 k) (type u1 s) (type u128 n))
    (cond ((= k 1) (bfp-word (dfp-special to s 1 (if (= quiet 1) n 0)) 0))
          ((and (= k 3) (= quiet 0)) (bfp-word (dfp-special to s 2 n) 1))
          ((>= k 2) (bfp-word (dfp-special to s k n) 0))
          ((= n 0) (dfp-zero to s (dfp-q fmt x)))
          (t (dfp-round-to to fmt rm s (dfp-q fmt x) n 0 (dfp-q fmt x))))))

(defun dfp-from-int (fmt rm sign mag)
  "the word of an integer: the preferred quantum is one"
  (declare (type u4 fmt) (type u5 rm) (type u1 sign) (type u64 mag))
  (if (= mag 0) (dfp-zero fmt 0 0) (dfp-round-to fmt fmt rm sign 0 mag 0 0)))

(defun dfp-to-int (fmt rm bits signed x)
  "the word of X as an integer of BITS, the condition code in bits 64-65; one out of range, or a NaN, is invalid, and not
   inexact as in BFP (figures 20-18 and 20-19)"
  (declare (type u4 fmt) (type u5 rm) (type u8 bits) (type u1 signed) (type u128 x))
  (let* ((s (bfp-sign fmt x)) (k (dfp-class fmt x)) (n (dfp-coef fmt x)) (q (if (= k 0) (dfp-q fmt x) 0))
         (big (b2i (or (/= k 0) (and (/= n 0) (> (+ (digits-of n) q) 21)))))
         (r (cond ((or (= big 1) (= n 0)) 0) ((>= q 0) (wrap 256 (ash (* n (pow10w (wrap 8 q))) 3)))
                  (t (dfp-drop (wrap 3 rm) s n (- q) 0))))
         (m (wrap 128 (ash r -3))) (least (if (= signed 1) (wrap 128 (ash 1 (- bits 1))) 0)) (most (low-ones (- bits signed))))
    (declare (type u1 s big) (type u2 k) (type s32 q) (type (unsigned-byte 256) r) (type u128 n m least most))
    (if (or (= big 1) (> m (if (= s 1) least most)))
        (bfp-word (logior (ash 3 64) (if (or (>= k 2) (= s 1)) least most)) 1)
        (bfp-word (logior (ash (cond ((= n 0) 0) ((= s 1) 1) (t 2)) 64)
                          (logand (if (= s 1) (wrap 128 (- m)) m) (low-ones bits)))
                  (logior (if (= (wrap 2 r) 0) 0 16) (ash (bit-at r 2) 6))))))
