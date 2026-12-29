;;;; bfp.lisp - IEEE 754 binary floating point: the arithmetic with its flags, traps, NaNs and three formats.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [ZPOP] chapter 9 (the FPC, rounding, the IEEE exceptions and their traps) and chapter 19 (the instructions).
;;;; [QEMU] target/s390x/tcg/fpu_helper.c (LGPL-2.1-or-later) was read as the second source.
;;;;
;;;; A format is 0 short, 1 long or 2 extended. The short and long results come from core's IEEE operations (FADD ...,
;;;; core/float.lisp) when the program has no trap enabled, no operand is a NaN and the rounding is one of IEEE 754's
;;;; directions. The rest is this file's own arithmetic on integers, the same operation written out, because core has
;;;; no extended format, no rounding "to prepare for shorter precision", and no scaled result for a trap:
;;;;
;;;;   a number is a sign, an exponent E and a significand SIG of 113 bits, leading bit 112 one: SIG x 2^(E-112);
;;;;   an intermediate result has 128 bits of significand, SIG x 2^(E-127), its lowest bit also standing for every
;;;;   one bit below it ("sticky"); BFP-ROUND makes the result of it.
;;;;
;;;; What the operation found goes to the FPC's flags, or, when the mask of the exception is one, into FEV, the
;;;; data-exception code of the trap: the DXC and the byte of flags have the same bits, 80 invalid, 40 divide by zero,
;;;; 20 overflow, 10 underflow, 08 inexact ([ZPOP] 6-17), and 04 in a DXC says "incremented". Invalid and divide by
;;;; zero suppress the instruction; the other three complete it first.
;;;;
;;;; Rounding codes are core's 0 nearest even, 1 nearest away from zero, 2 toward zero, 3 up, 4 down, and 5: to
;;;; prepare for shorter precision (an inexact result gets the last bit one).

(in-package :isa.s390)

(defun bfp-prec (f) (declare (type u8 f)) (cond ((= f 0) 24) ((= f 1) 53) (t 113)))
(defun bfp-bias (f) (declare (type u8 f)) (cond ((= f 0) 127) ((= f 1) 1023) (t 16383)))
(defun bfp-top (f) "the sign's bit number" (declare (type u8 f)) (cond ((= f 0) 31) ((= f 1) 63) (t 127)))

(defmacro bfp-low (n) "a mask of N ones" `(wrap 128 (- (ash 1 ,n) 1)))

(defun bfp-sign (f x) (declare (type u8 f) (type u128 x)) (wrap 1 (ash x (- (bfp-top f)))))
(defun bfp-biased (f x)
  (declare (type u8 f) (type u128 x))
  (wrap 16 (logand (ash x (- 1 (bfp-prec f))) (+ (* 2 (bfp-bias f)) 1))))
(defun bfp-frac (f x) (declare (type u8 f) (type u128 x)) (logand x (bfp-low (- (bfp-prec f) 1))))

(defun bfp-nan-p (f x)
  (declare (type u8 f) (type u128 x))
  (and (= (bfp-biased f x) (+ (* 2 (bfp-bias f)) 1)) (/= (bfp-frac f x) 0)))
(defun bfp-snan-p (f x)
  (declare (type u8 f) (type u128 x))
  (and (bfp-nan-p f x) (= (logand (ash x (- 2 (bfp-prec f))) 1) 0)))
(defun bfp-inf-p (f x)
  (declare (type u8 f) (type u128 x))
  (and (= (bfp-biased f x) (+ (* 2 (bfp-bias f)) 1)) (= (bfp-frac f x) 0)))
(defun bfp-zero-p (f x)
  (declare (type u8 f) (type u128 x))
  (= (logand x (bfp-low (bfp-top f))) 0))

(defun bfp-inf (f sign)
  (declare (type u8 f) (type u1 sign))
  (wrap 128 (logior (ash sign (bfp-top f)) (ash (+ (* 2 (bfp-bias f)) 1) (- (bfp-prec f) 1)))))
(defun bfp-dnan (f)
  "the default NaN: quiet, plus"
  (declare (type u8 f))
  (wrap 128 (logior (bfp-inf f 0) (ash 1 (- (bfp-prec f) 2)))))
(defun bfp-max (f sign)
  "the largest finite number"
  (declare (type u8 f) (type u1 sign))
  (wrap 128 (- (bfp-inf f sign) 1)))
(defun bfp-zero (f sign)
  (declare (type u8 f) (type u1 sign))
  (wrap 128 (ash sign (bfp-top f))))

(defun bfp-sig (f x)
  "the significand of a number not zero, its leading one at bit 112"
  (declare (type u8 f) (type u128 x))
  (let ((m (wrap 128 (ash (logior (bfp-frac f x) (if (= (bfp-biased f x) 0) 0 (ash 1 (- (bfp-prec f) 1))))
                          (- 113 (bfp-prec f))))))
    (declare (type u128 m))
    (wrap 128 (ash m (- 113 (integer-length m))))))
(defun bfp-exp (f x)
  (declare (type u8 f) (type u128 x))
  (let ((e (bfp-biased f x)))
    (if (= e 0)
        (- (+ 1 (integer-length (bfp-frac f x))) (bfp-bias f) (bfp-prec f))
        (- e (bfp-bias f)))))

;; CC of a result: 0 zero, 1 below, 2 above, 3 a NaN
(defun bfp-cc (f x)
  (declare (type u8 f) (type u128 x))
  (cond ((bfp-nan-p f x) 3) ((bfp-zero-p f x) 0) ((= (bfp-sign f x) 1) 1) (t 2)))

;;; ---- Exceptions -------------------------------------------------------------

(defun bfp-event (cpu code)
  "the exception with bit CODE: trapped (FEV) when its mask is one, else its flag set"
  (declare (type s390 cpu) (type u8 code))
  (if (/= (logand (ash (s390-fpc cpu) -24) code) 0)
      (setf (s390-fev cpu) code)
      (setf (s390-fpc cpu) (logior (s390-fpc cpu) (ash code 16))))
  0)

(defun bfp-quiet (cpu f x)
  "a NaN as a result: a signalling one is an invalid operation and becomes quiet"
  (declare (type s390 cpu) (type u8 f) (type u128 x))
  (when (bfp-snan-p f x) (bfp-event cpu #x80))
  (wrap 128 (logior x (ash 1 (- (bfp-prec f) 2)))))

(defun bfp-nan2 (cpu f a b)
  "the result of two operands of which one is a NaN: the first signalling one, else the first ([ZPOP] figure 19-)"
  (declare (type s390 cpu) (type u8 f) (type u128 a b))
  (bfp-quiet cpu f (cond ((bfp-snan-p f a) a) ((bfp-snan-p f b) b) ((bfp-nan-p f a) a) (t b))))

(defun bfp-invalid (cpu f)
  (declare (type s390 cpu) (type u8 f))
  (bfp-event cpu #x80)
  (bfp-dnan f))

;;; ---- Rounding ---------------------------------------------------------------

(defun bfp-rm (cpu m3)
  "the rounding code of the modifier M3, 0 meaning the FPC's BFP rounding mode"
  (declare (type s390 cpu) (type u4 m3))
  (cond ((= m3 0) (let ((m (logand (s390-fpc cpu) 7))) (cond ((= m 0) 0) ((< m 4) (+ m 1)) (t 5))))
        ((= m3 1) 1) ((= m3 3) 5) ((= m3 4) 0) (t (- m3 3))))

(defun bfp-inc (rm sign lsb half sticky)
  "1 when a magnitude with last bit LSB, the bit HALF after it and ones below that (STICKY) is rounded up"
  (declare (type u8 rm) (type u1 sign lsb half sticky))
  (cond ((= rm 0) (logand half (logior lsb sticky)))
        ((= rm 1) half)
        ((= rm 2) 0)
        ((= rm 3) (logand (logxor sign 1) (logior half sticky)))
        ((= rm 4) (logand sign (logior half sticky)))
        (t (logand (logxor lsb 1) (logior half sticky)))))

(defun bfp-jam (x n)
  "X shifted right by N, a one shifted out kept in the last bit"
  (declare (type u128 x) (type s32 n))
  (cond ((<= n 0) x)
        ((> n 127) (if (= x 0) 0 1))
        (t (logior (ash x (- n)) (if (= (logand x (bfp-low n)) 0) 0 1)))))

(defun bfp-pack (f sign e mant)
  "the image of MANT x 2^(E - precision + 1), MANT of the full precision"
  (declare (type u8 f) (type u1 sign) (type s32 e) (type u128 mant))
  (wrap 128 (logior (ash sign (bfp-top f)) (ash (+ e (bfp-bias f)) (- (bfp-prec f) 1))
                    (logand mant (bfp-low (- (bfp-prec f) 1))))))

(defun bfp-round (cpu f rm sign exp sig holder xxc)
  "the intermediate result SIGN, EXP, SIG rounded to format F. HOLDER is the format of a trapped overflow's or
   underflow's scaled result: F's own, but the source's in LOAD ROUNDED. XXC 1 leaves an inexact result unreported"
  (declare (type s390 cpu) (type u8 f rm holder) (type u1 sign xxc) (type s32 exp) (type u128 sig))
  (let* ((p (bfp-prec f)) (drop (- 128 p)) (emin (- 1 (bfp-bias f))) (masks (bit-field (s390-fpc cpu) 24 8))
         (tiny (< exp emin)) (utrap (and tiny (/= (logand masks #x10) 0))) (sub (and tiny (not utrap)))
         (s (if sub (bfp-jam sig (- emin exp)) sig)) (e exp)
         (half (bit-at s (- drop 1))) (sticky (if (= (logand s (bfp-low (- drop 1))) 0) 0 1))
         (mant (ash s (- drop))) (inc (bfp-inc rm sign (bit-at mant 0) half sticky))
         (inexact (/= (logior half sticky) 0)) (dxc (if inexact (+ 8 (* 4 inc)) 0))
         (scale (cond ((/= holder f) (if (= holder 1) 512 8192)) ((= f 0) 192) ((= f 1) 1536) (t 24576)))
         (r 0))
    (declare (type u128 s mant r) (type s32 e emin drop scale) (type u8 p dxc masks) (type u1 half sticky inc))
    (setq mant (wrap 128 (+ mant inc)))
    (when (and (not sub) (/= (ash mant (- p)) 0)) (setq mant (ash mant -1) e (+ e 1)))
    (cond (utrap
           (setf (s390-fev cpu) (logior #x10 dxc))
           (return-from bfp-round
             (bfp-pack holder sign (+ e scale) (wrap 128 (ash mant (- (bfp-prec holder) p))))))
          (sub
           (when inexact (setf (s390-fpc cpu) (logior (s390-fpc cpu) #x100000)))
           (setq r (logior (bfp-zero f sign) mant)))
          ((<= e (bfp-bias f)) (setq r (bfp-pack f sign e mant)))
          ((/= (logand masks #x20) 0)
           (setf (s390-fev cpu) (logior #x20 dxc))
           (return-from bfp-round
             (bfp-pack holder sign (- e scale) (wrap 128 (ash mant (- (bfp-prec holder) p))))))
          (t
           (setf (s390-fpc cpu) (logior (s390-fpc cpu) #x200000))
           (setq inexact t dxc #x0C)
           ;; an infinity when the rounding goes away from zero, else the largest number
           (if (or (< rm 2) (and (= rm 3) (= sign 0)) (and (= rm 4) (= sign 1)))
               (setq r (bfp-inf f sign))
               (setq r (bfp-max f sign) dxc #x08))))
    (when (and inexact (= xxc 0))
      (if (/= (logand masks 8) 0)
          (setf (s390-fev cpu) dxc)
          (setf (s390-fpc cpu) (logior (s390-fpc cpu) #x080000))))
    r))

(defun bfp-norm (cpu f rm sign exp sig)
  "BFP-ROUND of a significand not zero whose leading one may be below bit 127"
  (declare (type s390 cpu) (type u8 f rm) (type u1 sign) (type s32 exp) (type u128 sig))
  (let ((n (- 128 (integer-length sig))))
    (declare (type s32 n))
    (bfp-round cpu f rm sign (- exp n) (wrap 128 (ash sig n)) f 0)))

;;; ---- Arithmetic -------------------------------------------------------------

(defun bfp-sum (cpu f rm sa ea ma sb eb mb)
  "the rounded sum of two numbers not zero, each a sign, an exponent and 113 bits"
  (declare (type s390 cpu) (type u8 f rm) (type u1 sa sb) (type s32 ea eb) (type u128 ma mb))
  (let ((a (wrap 128 (ash ma 14))) (b (wrap 128 (ash mb 14))) (e ea) (sign sa) (r 0))
    (declare (type u128 a b r) (type s32 e) (type u1 sign))
    (if (>= ea eb)
        (setq b (bfp-jam b (- ea eb)))
        (setq a (bfp-jam a (- eb ea)) e eb))
    (cond ((= sa sb) (setq r (wrap 128 (+ a b))))
          ((>= a b) (setq r (wrap 128 (- a b))))
          (t (setq r (wrap 128 (- b a)) sign sb)))
    (if (= r 0)
        (bfp-zero f (if (= rm 4) 1 0))
        (bfp-norm cpu f rm sign (+ e 1) r))))

(defun bfp-add (cpu f rm a b sub)
  (declare (type s390 cpu) (type u8 f rm) (type u128 a b) (type u1 sub))
  (let ((sa (bfp-sign f a)) (sb (logxor (bfp-sign f b) sub)))
    (declare (type u1 sa sb))
    (cond ((or (bfp-nan-p f a) (bfp-nan-p f b)) (bfp-nan2 cpu f a b))
          ((bfp-inf-p f a) (if (and (bfp-inf-p f b) (/= sa sb)) (bfp-invalid cpu f) a))
          ((bfp-inf-p f b) (bfp-inf f sb))
          ((and (bfp-zero-p f a) (bfp-zero-p f b)) (bfp-zero f (if (= sa sb) sa (if (= rm 4) 1 0))))
          ;; a zero adds nothing, but the other operand may still be tiny
          ((bfp-zero-p f a) (bfp-round cpu f rm sb (bfp-exp f b) (wrap 128 (ash (bfp-sig f b) 15)) f 0))
          ((bfp-zero-p f b) (bfp-round cpu f rm sa (bfp-exp f a) (wrap 128 (ash (bfp-sig f a) 15)) f 0))
          (t (bfp-sum cpu f rm sa (bfp-exp f a) (bfp-sig f a) sb (bfp-exp f b) (bfp-sig f b))))))

(defun bfp-product (a b)
  "the leftmost 128 of the 226 bits of the product of two significands, with the sticky bit"
  (declare (type u128 a b))
  (let* ((ah (ash a -56)) (al (logand a (bfp-low 56))) (bh (ash b -56)) (bl (logand b (bfp-low 56)))
         (ll (wrap 128 (* al bl))) (m (wrap 128 (+ (* ah bl) (* al bh) (ash ll -56))))
         (hi (wrap 128 (+ (ash (* ah bh) 14) (ash m -42)))))
    (declare (type u128 ah al bh bl ll m hi))
    (logior hi (if (and (= (logand m (bfp-low 42)) 0) (= (logand ll (bfp-low 56)) 0)) 0 1))))

(defun bfp-widen (cpu f g x)
  "the operand X of format G in the wider format F: exact, a signalling NaN is invalid and becomes quiet"
  (declare (type s390 cpu) (type u8 f g) (type u128 x))
  (let ((s (bfp-sign g x)) (up (- (bfp-prec f) (bfp-prec g))))
    (cond ((bfp-nan-p g x)
           (logior (bfp-inf f s) (wrap 128 (ash (bfp-frac g (bfp-quiet cpu g x)) up))))
          ((bfp-inf-p g x) (bfp-inf f s))
          ((bfp-zero-p g x) (bfp-zero f s))
          (t (bfp-pack f s (bfp-exp g x) (ash (bfp-sig g x) (- (bfp-prec f) 113)))))))

(defun bfp-mul (cpu f g rm a b)
  "the product in format F of two operands of format G, F or a narrower one"
  (declare (type s390 cpu) (type u8 f g rm) (type u128 a b))
  (let ((s (logxor (bfp-sign g a) (bfp-sign g b))))
    (declare (type u1 s))
    (cond ((or (bfp-nan-p g a) (bfp-nan-p g b))
           (let ((n (bfp-nan2 cpu g a b))) (if (= f g) n (bfp-widen cpu f g n))))
          ((or (bfp-inf-p g a) (bfp-inf-p g b))
           (if (or (bfp-zero-p g a) (bfp-zero-p g b)) (bfp-invalid cpu f) (bfp-inf f s)))
          ((or (bfp-zero-p g a) (bfp-zero-p g b)) (bfp-zero f s))
          (t (bfp-norm cpu f rm s (+ (bfp-exp g a) (bfp-exp g b) 1)
                       (bfp-product (bfp-sig g a) (bfp-sig g b)))))))

(defun bfp-div (cpu f rm a b)
  (declare (type s390 cpu) (type u8 f rm) (type u128 a b))
  (let ((s (logxor (bfp-sign f a) (bfp-sign f b))))
    (declare (type u1 s))
    (cond ((or (bfp-nan-p f a) (bfp-nan-p f b)) (bfp-nan2 cpu f a b))
          ((bfp-inf-p f a) (if (bfp-inf-p f b) (bfp-invalid cpu f) (bfp-inf f s)))
          ((bfp-inf-p f b) (bfp-zero f s))
          ((bfp-zero-p f b)
           (if (bfp-zero-p f a) (bfp-invalid cpu f) (progn (bfp-event cpu #x40) (bfp-inf f s))))
          ((bfp-zero-p f a) (bfp-zero f s))
          (t (let ((r (bfp-sig f a)) (d (bfp-sig f b)) (q 0) (e (- (bfp-exp f a) (bfp-exp f b))))
               (declare (type u128 r d q) (type s32 e))
               (when (< r d) (setq r (wrap 128 (ash r 1)) e (- e 1)))
               (dotimes (k 128)
                 (setq q (wrap 128 (ash q 1)))
                 (when (>= r d) (setq r (wrap 128 (- r d)) q (logior q 1)))
                 (setq r (wrap 128 (ash r 1))))
               (bfp-round cpu f rm s e (if (= r 0) q (logior q 1)) f 0))))))

(defun bfp-sqrt (cpu f rm a)
  (declare (type s390 cpu) (type u8 f rm) (type u128 a))
  (cond ((bfp-nan-p f a) (bfp-quiet cpu f a))
        ((bfp-zero-p f a) a)
        ((= (bfp-sign f a) 1) (bfp-invalid cpu f))
        ((bfp-inf-p f a) a)
        (t (let* ((e (bfp-exp f a)) (odd (logand e 1)) (m (wrap 128 (ash (bfp-sig f a) odd))) (root 0) (r 0))
             (declare (type s32 e) (type u1 odd) (type u128 m root r))
             ;; two bits of the radicand for each bit of the root
             (dotimes (k 116)
               (setq r (wrap 128 (logior (ash r 2) (if (< k 57) (logand (ash m (- (* 2 k) 112)) 3) 0))))
               (let ((try (logior (wrap 128 (ash root 2)) 1)))
                 (declare (type u128 try))
                 (setq root (wrap 128 (ash root 1)))
                 (when (>= r try) (setq r (wrap 128 (- r try)) root (logior root 1)))))
             (bfp-round cpu f rm 0 (ash (- e odd) -1) (logior (wrap 128 (ash root 12)) (if (= r 0) 0 1)) f 0)))))

(defun bfp-fma (cpu f rm a b c sub)
  "A x B + C, or - C with SUB 1, rounded once; short and long, whose products are exact in 113 bits. The NaN chosen
   is the first signalling one of A, B, C, then the first quiet one"
  (declare (type s390 cpu) (type u8 f rm) (type u128 a b c) (type u1 sub))
  (let ((sp (logxor (bfp-sign f a) (bfp-sign f b))) (sc (logxor (bfp-sign f c) sub)))
    (declare (type u1 sp sc))
    (cond ((or (bfp-nan-p f a) (bfp-nan-p f b) (bfp-nan-p f c))
           (cond ((or (bfp-snan-p f a) (bfp-snan-p f b)) (bfp-nan2 cpu f a b))
                 ((bfp-snan-p f c) (bfp-quiet cpu f c))
                 ((or (bfp-nan-p f a) (bfp-nan-p f b)) (bfp-nan2 cpu f a b))
                 ;; infinity times zero is invalid whatever is added to it
                 ((or (and (bfp-inf-p f a) (bfp-zero-p f b)) (and (bfp-zero-p f a) (bfp-inf-p f b))) (bfp-invalid cpu f))
                 (t c)))
          ((or (bfp-inf-p f a) (bfp-inf-p f b))
           (if (or (bfp-zero-p f a) (bfp-zero-p f b) (and (bfp-inf-p f c) (/= sp sc)))
               (bfp-invalid cpu f)
               (bfp-inf f sp)))
          ((bfp-inf-p f c) (bfp-inf f sc))
          ((or (bfp-zero-p f a) (bfp-zero-p f b))
           (cond ((bfp-zero-p f c) (bfp-zero f (if (= sp sc) sp (if (= rm 4) 1 0))))
                 (t (bfp-round cpu f rm sc (bfp-exp f c) (wrap 128 (ash (bfp-sig f c) 15)) f 0))))
          (t (let* ((p (wrap 128 (* (ash (bfp-sig f a) -60) (ash (bfp-sig f b) -60)))) (n (- 113 (integer-length p)))
                    ;; the product has its point after bit 104
                    (e (- (+ (bfp-exp f a) (bfp-exp f b) 8) n)))
               (declare (type u128 p) (type s32 n e))
               (setq p (wrap 128 (ash p n)))
               (if (bfp-zero-p f c)
                   (bfp-round cpu f rm sp e (wrap 128 (ash p 15)) f 0)
                   (bfp-sum cpu f rm sp e p sc (bfp-exp f c) (bfp-sig f c))))))))

(defun bfp-narrow (cpu f g rm x xxc)
  "LOAD ROUNDED: X of format G to the narrower F"
  (declare (type s390 cpu) (type u8 f g rm) (type u128 x) (type u1 xxc))
  (let ((s (bfp-sign g x)))
    (cond ((bfp-nan-p g x)
           (logior (bfp-inf f s) (ash (bfp-frac g (bfp-quiet cpu g x)) (- (bfp-prec f) (bfp-prec g)))))
          ((bfp-inf-p g x) (bfp-inf f s))
          ((bfp-zero-p g x) (bfp-zero f s))
          (t (bfp-round cpu f rm s (bfp-exp g x) (wrap 128 (ash (bfp-sig g x) 15)) g xxc)))))

;;; ---- Integers ---------------------------------------------------------------

(defun bfp-inexact (cpu inc xxc)
  (declare (type s390 cpu) (type u1 inc xxc))
  (when (= xxc 0)
    (if (/= (logand (s390-fpc cpu) #x08000000) 0)
        (setf (s390-fev cpu) (+ 8 (* 4 inc)))
        (setf (s390-fpc cpu) (logior (s390-fpc cpu) #x080000))))
  0)

(defun bfp-integer (f rm x)
  "the magnitude of the finite X, of an exponent below 113, rounded to an integer; bit 127 says that it was inexact,
   bit 126 that it was incremented"
  (declare (type u8 f rm) (type u128 x))
  (if (bfp-zero-p f x)
      0
      (let* ((e (bfp-exp f x)) (s (bfp-jam (wrap 128 (ash (bfp-sig f x) 2)) (- 112 e)))
             (m (ash s -2)) (h (bit-at s 1)) (st (bit-at s 0)) (inc (bfp-inc rm (bfp-sign f x) (bit-at m 0) h st)))
        (declare (type s32 e) (type u128 s m) (type u1 h st inc))
        (logior (wrap 126 (+ m inc)) (if (= (logior h st) 0) 0 (ash 1 127)) (ash inc 126)))))

(defun bfp-rint (cpu f rm x xxc)
  "LOAD FP INTEGER"
  (declare (type s390 cpu) (type u8 f rm) (type u128 x) (type u1 xxc))
  (cond ((bfp-nan-p f x) (bfp-quiet cpu f x))
        ((or (bfp-inf-p f x) (bfp-zero-p f x) (>= (bfp-exp f x) (- (bfp-prec f) 1))) x)
        (t (let* ((r (bfp-integer f rm x)) (m (wrap 126 r)) (n (integer-length m)))
             (declare (type u128 r m) (type u8 n))
             (when (= (bit-at r 127) 1) (bfp-inexact cpu (bit-at r 126) xxc))
             (if (= m 0)
                 (bfp-zero f (bfp-sign f x))
                 (bfp-pack f (bfp-sign f x) (- n 1) (wrap 128 (ash m (- (bfp-prec f) n)))))))))

(defun bfp-to-int (cpu f rm x bits signed xxc)
  "CONVERT TO FIXED (SIGNED 1) or LOGICAL of BITS 32 or 64: the condition code in bits 64-65 over the result. A value
   out of range or a NaN is invalid: the nearest number, zero or the least one for a NaN, and condition code 3"
  (declare (type s390 cpu) (type u8 f rm bits) (type u128 x) (type u1 signed xxc))
  (let* ((s (bfp-sign f x)) (nan (bfp-nan-p f x)) (big (or nan (bfp-inf-p f x) (and (not (bfp-zero-p f x)) (> (bfp-exp f x) 65))))
         (r (if big 0 (bfp-integer f rm x))) (m (wrap 126 r))
         (least (if (= signed 1) (wrap 128 (ash 1 (- bits 1))) 0))                 ; the magnitude of the least number
         (most (wrap 128 (- (ash 1 (- bits signed)) 1))))
    (declare (type u1 s) (type u128 r m least most))
    (if (or big (> m (if (= s 1) least most)))
        (progn (bfp-event cpu #x80)
               ;; the result is inexact too, when the invalid operation does not trap
               (when (= (s390-fev cpu) 0) (bfp-inexact cpu 0 xxc))
               (logior (ash 3 64) (if (or nan (= s 1)) least most)))
        (progn (when (= (bit-at r 127) 1) (bfp-inexact cpu (bit-at r 126) xxc))
               (logior (ash (cond ((bfp-zero-p f x) 0) ((= s 1) 1) (t 2)) 64)
                       (logand (if (= s 1) (wrap 128 (- m)) m) (bfp-low bits)))))))

(defun bfp-from-int (cpu f rm sign mag xxc)
  "CONVERT FROM FIXED and LOGICAL of a 64-bit magnitude"
  (declare (type s390 cpu) (type u8 f rm) (type u1 sign xxc) (type u64 mag))
  (if (= mag 0)
      0
      (let ((n (integer-length mag)))
        (declare (type u8 n))
        (bfp-round cpu f rm sign (- n 1) (wrap 128 (ash mag (- 128 n))) f xxc))))

;;; ---- Comparison -------------------------------------------------------------

(defun bfp-compare (cpu f a b signal)
  "the condition code: 0 equal, 1 low, 2 high, 3 unordered. SIGNAL 1: a quiet NaN is invalid as well"
  (declare (type s390 cpu) (type u8 f) (type u128 a b) (type u1 signal))
  (cond ((or (bfp-nan-p f a) (bfp-nan-p f b))
         (when (or (= signal 1) (bfp-snan-p f a) (bfp-snan-p f b)) (bfp-event cpu #x80))
         3)
        ((and (bfp-zero-p f a) (bfp-zero-p f b)) 0)
        ((= a b) 0)
        ((/= (bfp-sign f a) (bfp-sign f b)) (if (= (bfp-sign f a) 1) 1 2))
        ((< a b) (if (= (bfp-sign f a) 1) 2 1))
        (t (if (= (bfp-sign f a) 1) 1 2))))

(defun bfp-data-class (f x)
  "the bit of TEST DATA CLASS's mask for X: 11 +zero, 10 -zero, 9 8 normal, 7 6 subnormal, 5 4 infinity, 3 2 quiet NaN,
   1 0 signalling NaN"
  (declare (type u8 f) (type u128 x))
  (- (cond ((bfp-snan-p f x) 1) ((bfp-nan-p f x) 3) ((bfp-inf-p f x) 5) ((bfp-zero-p f x) 11)
           ((= (bfp-biased f x) 0) 7) (t 9))
     (bfp-sign f x)))

;;; ---- The instructions' frame ------------------------------------------------

(defmacro bf-reg (f r) "the operand of format F at FPR R, an extended one from R and R+2"
  (ecase f
    (0 `(f32 ,r))
    (1 `(f64 ,r))
    (2 `(wrap 128 (logior (ash (f64 ,r) 64) (f64 (logior ,r 2)))))))
(defmacro set-bf (f r v)
  (ecase f
    (0 `(set-f32 ,r (wrap 32 ,v)))
    (1 `(set-f64 ,r (wrap 64 ,v)))
    (2 `(let ((w ,v)) (declare (type u128 w)) (set-f64 ,r (bit-field w 64 64)) (set-f64 (logior ,r 2) (wrap 64 w))))))
(defmacro bf-mem (f a) `(mem ,(ecase f (0 32) (1 64)) ,a))

(defmacro bfp-begin (&rest extended)
  "what every BFP instruction starts with: the AFP registers must be on (DXC 2), the registers EXTENDED must name a
   pair, no exception is found yet"
  `(progn
     (unless (afp-on) (data-exception 2))
     ,@(when extended `((when (/= (logand (logior ,@extended) 2) 0) (raise :specification))))
     (setf (s390-fev cpu) 0)))

(defmacro bfp-end (value store)
  "VALUE computed; the trap that suppresses, then STORE, which sees the value as RES, then the trap that completes"
  `(let ((res ,value))
     (when (>= (s390-fev cpu) #x40) (data-exception (s390-fev cpu)))
     ,store
     (when (/= (s390-fev cpu) 0) (data-exception (s390-fev cpu)))))

(defmacro bfp-core-flags (flags)
  "core's exception bits (invalid 1, divide by zero 2, overflow 4, underflow 8, inexact 16) into the FPC's flags"
  `(let ((x ,flags))
     (setf (s390-fpc cpu)
           (logior (s390-fpc cpu)
                   (ash (logior (ash (bit-at x 0) 4) (ash (bit-at x 1) 3) (ash (bit-at x 2) 2) (ash (bit-at x 3) 1)
                                (bit-at x 4))
                        19)))))

(defmacro bfp-core-or (f operands core slow)
  "CORE, an operation of core on format F's OPERANDS with the rounding RM, and its flags, when nothing there needs
   more than IEEE 754's defaults; else SLOW, the same operation above"
  (if (= f 2)
      slow
      (let ((fmt (if (= f 0) :f32 :f64)))
        `(if (or (/= (bit-field (s390-fpc cpu) 24 8) 0) (= rm 5) ,@(loop for o in operands collect `(fnan-p ,fmt ,o)))
             ,slow
             (progn (bfp-core-flags (fflags ,(car core) ,fmt rm ,@(cdr core) :tiny :before))
                    (wrap 128 (,(car core) ,fmt rm ,@(cdr core))))))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun bfp-forms (names)
    "NAMES (short long extended short-from-storage long-from-storage): (name format register-p) of each"
    (loop for n in names for i from 0 when n collect (list n (if (< i 3) i (- i 3)) (< i 3))))
  (defun bfp-doc (doc f reg) (format nil "~A (~A BFP~A)" doc (nth f '("short" "long" "extended")) (if reg "" ", storage"))))

(defmacro def-bfp (names doc (a b) value &key store core)
  "a two-operand instruction in the forms of NAMES: A is R1, B is R2 or the storage operand, in VALUE with the format F;
   STORE puts RES, by default into R1"
  `(progn
     ,@(loop for (name f reg) in (bfp-forms names)
             for sub = (list (cons 'f f))
             collect
             `(defs390 ,name (:since :esa390) (:doc ,(bfp-doc doc f reg))
                (bfp-begin ,@(when (= f 2) '(r1 r2)))
                (let ((,a (bf-reg ,f r1)) (,b ,(if reg `(bf-reg ,f r2) `(bf-mem ,f (ea-xbd x2 b1 d1)))) (rm (bfp-rm cpu 0)))
                  (declare (ignorable ,a ,b rm))
                  (bfp-end ,(let ((v (sublis sub value))) (if core `(bfp-core-or ,f (,a ,b) ,core ,v) v))
                           ,(sublis sub (or store '(set-bf f r1 res)))))))))

(def-bfp (aebr adbr axbr aeb adb) "Add" (a b) (bfp-add cpu f rm a b 0)
  :core (fadd a b) :store (progn (set-bf f r1 res) (set-cc (bfp-cc f res))))
(def-bfp (sebr sdbr sxbr seb sdb) "Subtract" (a b) (bfp-add cpu f rm a b 1)
  :core (fsub a b) :store (progn (set-bf f r1 res) (set-cc (bfp-cc f res))))
(def-bfp (meebr mdbr mxbr meeb mdb) "Multiply" (a b) (bfp-mul cpu f f rm a b) :core (fmul a b))
(def-bfp (debr ddbr dxbr deb ddb) "Divide" (a b) (bfp-div cpu f rm a b) :core (fdiv a b))
(def-bfp (sqebr sqdbr sqxbr sqeb sqdb) "Square Root" (a b) (bfp-sqrt cpu f rm b) :core (fsqrt b))
(def-bfp (cebr cdbr cxbr ceb cdb) "Compare" (a b) (bfp-compare cpu f a b 0) :store (set-cc res))
(def-bfp (kebr kdbr kxbr keb kdb) "Compare and Signal" (a b) (bfp-compare cpu f a b 1) :store (set-cc res))
(def-bfp (ltebr ltdbr ltxbr) "Load and Test" (a b) (if (bfp-nan-p f b) (bfp-quiet cpu f b) b)
  :store (progn (set-bf f r1 res) (set-cc (bfp-cc f res))))
;; the sign alone: no exception, a NaN of any kind stays as it is
(def-bfp (lcebr lcdbr lcxbr) "Load Complement" (a b) (logxor b (bfp-zero f 1))
  :store (progn (set-bf f r1 res) (set-cc (bfp-cc f res))))
(def-bfp (lnebr lndbr lnxbr) "Load Negative" (a b) (logior b (bfp-zero f 1))
  :store (progn (set-bf f r1 res) (set-cc (bfp-cc f res))))
(def-bfp (lpebr lpdbr lpxbr) "Load Positive" (a b) (logand b (bfp-low (bfp-top f)))
  :store (progn (set-bf f r1 res) (set-cc (bfp-cc f res))))

(defmacro def-bfp-class (&rest names)
  `(progn ,@(loop for name in names for f from 0 collect
                  `(defs390 ,name (:since :esa390) (:doc ,(bfp-doc "Test Data Class" f t))
                     (bfp-begin ,@(when (= f 2) '(r1)))
                     (set-cc (bit-at (ea-xbd x2 b1 d1) (bfp-data-class ,f (bf-reg ,f r1))))))))
(def-bfp-class tceb tcdb tcxb)

;; operands of a narrower format G: a longer product, always exact, and LOAD LENGTHENED
(defmacro def-bfp-wide (name doc f g reg value)
  `(defs390 ,name (:since :esa390) (:doc ,doc)
     (bfp-begin ,@(when (= f 2) '(r1)))
     (let ((a (bf-reg ,g r1)) (b ,(if reg `(bf-reg ,g r2) `(bf-mem ,g (ea-xbd x2 b1 d1)))))
       (declare (ignorable a))
       (bfp-end ,value (set-bf ,f r1 res)))))
(def-bfp-wide mdebr "Multiply (short to long BFP)"                1 0 t   (bfp-mul cpu 1 0 0 a b))
(def-bfp-wide mdeb  "Multiply (short to long BFP, storage)"       1 0 nil (bfp-mul cpu 1 0 0 a b))
(def-bfp-wide mxdbr "Multiply (long to extended BFP)"             2 1 t   (bfp-mul cpu 2 1 0 a b))
(def-bfp-wide mxdb  "Multiply (long to extended BFP, storage)"    2 1 nil (bfp-mul cpu 2 1 0 a b))
(def-bfp-wide ldebr "Load Lengthened (short to long BFP)"          1 0 t   (bfp-widen cpu 1 0 b))
(def-bfp-wide ldeb  "Load Lengthened (short to long BFP, storage)" 1 0 nil (bfp-widen cpu 1 0 b))
(def-bfp-wide lxebr "Load Lengthened (short to extended BFP)"      2 0 t   (bfp-widen cpu 2 0 b))
(def-bfp-wide lxeb  "Load Lengthened (short to extended BFP, storage)" 2 0 nil (bfp-widen cpu 2 0 b))
(def-bfp-wide lxdbr "Load Lengthened (long to extended BFP)"       2 1 t   (bfp-widen cpu 2 1 b))
(def-bfp-wide lxdb  "Load Lengthened (long to extended BFP, storage)"  2 1 nil (bfp-widen cpu 2 1 b))

;; the target is the first operand, the field r3 (r4 in the form with storage); the field r1 is the architecture's R3
(defmacro def-bfp-fma (reg mem doc f sub)
  `(progn
     ,@(loop for (name target b) in `((,reg r3 (bf-reg ,f r2)) (,mem r4 (bf-mem ,f (ea-xbd x2 b1 d1))))
             collect
             `(defs390 ,name (:since :esa390) (:doc ,(bfp-doc doc f (eq name reg)))
                (bfp-begin)
                (let ((a (bf-reg ,f r1)) (b ,b) (c (bf-reg ,f ,target)) (rm (bfp-rm cpu 0)))
                  (bfp-end (bfp-core-or ,f (a b c)
                             (ffma a b ,(if (= sub 1) `(fneg ,(if (= f 0) :f32 :f64) c) 'c))
                             (bfp-fma cpu ,f rm a b c ,sub))
                           (set-bf ,f ,target res)))))))
(def-bfp-fma maebr maeb "Multiply and Add" 0 0)
(def-bfp-fma madbr madb "Multiply and Add" 1 0)
(def-bfp-fma msebr mseb "Multiply and Subtract" 0 1)
(def-bfp-fma msdbr msdb "Multiply and Subtract" 1 1)

;;; ---- Conversions ------------------------------------------------------------

(defmacro bfp-modifiers (since-fpx)
  "RM from the field M3 and XXC, the inexact-exception control, from M4. SINCE-FPX: the two fields came with the
   floating-point-extension facility (z196), and before it, as on the ESA/390 model, the rounding was the FPC's; else M3
   is as old as the instruction, and only its code 3 is new"
  `(progn
     (feature-case
       (:zarch (when (or (= m3 2) (> m3 7)) (raise :specification)))
       (t ,(if since-fpx nil '(when (or (= m3 2) (= m3 3) (> m3 7)) (raise :specification)))))
     nil))
(defmacro bfp-rm-of (since-fpx)
  `(feature-case (:zarch (bfp-rm cpu m3)) (t ,(if since-fpx '(bfp-rm cpu 0) '(bfp-rm cpu m3)))))
(defmacro bfp-xxc () '(feature-case (:zarch (bit-at m4 2)) (t 0)))

(defmacro def-bfp-narrow (name doc f g)
  ;; an overflow or underflow that traps gives a number of the source's format
  `(defs390 ,name (:since :esa390) (:doc ,doc)
     (bfp-begin ,@(when (= g 2) '(r1 r2)))
     (bfp-modifiers t)
     (bfp-end (bfp-narrow cpu ,f ,g (bfp-rm-of t) (bf-reg ,g r2) (bfp-xxc))
              (if (/= (logand (s390-fev cpu) #x30) 0) (set-bf ,g r1 res) (set-bf ,f r1 res)))))
(def-bfp-narrow ledbra "Load Rounded (long to short BFP)" 0 1)
(def-bfp-narrow lexbra "Load Rounded (extended to short BFP)" 0 2)
(def-bfp-narrow ldxbra "Load Rounded (extended to long BFP)" 1 2)

(defmacro def-bfp-rint (&rest names)
  `(progn ,@(loop for name in names for f from 0 collect
                  `(defs390 ,name (:since :esa390) (:doc ,(bfp-doc "Load FP Integer" f t))
                     (bfp-begin ,@(when (= f 2) '(r1 r2)))
                     (bfp-modifiers nil)
                     (bfp-end (bfp-rint cpu ,f (bfp-rm-of nil) (bf-reg ,f r2) (bfp-xxc)) (set-bf ,f r1 res))))))
(def-bfp-rint fiebra fidbra fixbra)

(defmacro def-bfp-int (signed bits since from to)
  "CONVERT FROM and CONVERT TO an integer of BITS, for the short, long and extended format"
  `(progn
     ,@(loop for name in from for f from 0 collect
             `(defs390 ,name (:since ,since)
                (:doc ,(format nil "Convert from ~A (~D to ~A BFP)" (if signed "Fixed" "Logical") bits
                               (nth f '("short" "long" "extended"))))
                (bfp-begin ,@(when (= f 2) '(r1)))
                (bfp-modifiers t)
                (let* ((v ,(if (= bits 32) '(g32 r2) '(g64 r2))) (s ,(if signed `(bit-at v ,(- bits 1)) 0)))
                  (bfp-end (bfp-from-int cpu ,f (bfp-rm-of t) s (if (= s 1) (wrap ,bits (- v)) v) (bfp-xxc))
                           (set-bf ,f r1 res)))))
     ,@(loop for name in to for f from 0 collect
             `(defs390 ,name (:since ,since)
                (:doc ,(format nil "Convert to ~A (~A BFP to ~D)" (if signed "Fixed" "Logical")
                               (nth f '("short" "long" "extended")) bits))
                (bfp-begin ,@(when (= f 2) '(r2)))
                (bfp-modifiers nil)
                (bfp-end (bfp-to-int cpu ,f (bfp-rm-of nil) (bf-reg ,f r2) ,bits ,(if signed 1 0) (bfp-xxc))
                         (progn ,(if (= bits 32) '(set-g32 r1 (wrap 32 res)) '(set-g64 r1 (wrap 64 res)))
                                (set-cc (bit-field res 64 2))))))))
(def-bfp-int t   32 :esa390 (cefbra cdfbra cxfbra) (cfebra cfdbra cfxbra))
(def-bfp-int t   64 :zarch  (cegbra cdgbra cxgbra) (cgebra cgdbra cgxbra))
(def-bfp-int nil 32 :zarch  (celfbr cdlfbr cxlfbr) (clfebr clfdbr clfxbr))
(def-bfp-int nil 64 :zarch  (celgbr cdlgbr cxlgbr) (clgebr clgdbr clgxbr))

;;; ---- DIVIDE TO INTEGER ------------------------------------------------------

;; The quotient N is an integer: a whole one when it is below 2^precision, rounded as M4 says, and R1 the exact
;; remainder (the FPC's rounding when it is not a number of the format); else its first digits, toward zero, and R1 what
;; is left to divide, for the program to go on ([ZPOP] 19-23 to 19-28). The remainder's bits are what restoring
;; division leaves over.
(defmacro def-bfp-divint (name f doc)
  `(defs390 ,name (:since :esa390) (:doc ,doc)
     (bfp-begin)
     (when (or (= r1 r2) (= r1 r3) (= r2 r3)) (raise :specification))
     (when (or (= m4 2) (> m4 7) ,@'((feature-case (:zarch nil) (t (= m4 3))))) (raise :specification))
     (let* ((a (bf-reg ,f r1)) (b (bf-reg ,f r2)) (sa (bfp-sign ,f a)) (sb (bfp-sign ,f b)) (sq (logxor sa sb))
            (rm (bfp-rm cpu 0)) (rem 0) (quo 0) (cc 0))
       (declare (type u128 a b rem quo) (type u1 sa sb sq) (type u8 rm cc))
       (cond
         ((or (bfp-nan-p ,f a) (bfp-nan-p ,f b)) (setq rem (bfp-nan2 cpu ,f a b) quo rem cc 1))
         ((or (bfp-inf-p ,f a) (bfp-zero-p ,f b)) (setq rem (bfp-invalid cpu ,f) quo rem cc 1))
         ((or (bfp-inf-p ,f b) (bfp-zero-p ,f a))
          (setq quo (bfp-zero ,f sq) rem a))
         (t
          (let* ((p (bfp-prec ,f)) (ea (bfp-exp ,f a)) (eb (bfp-exp ,f b)) (r (bfp-sig ,f a)) (d (bfp-sig ,f b))
                 (e (- ea eb)) (q 0) (left 0) (inc 0))
            (declare (type s32 ea eb e left) (type u128 r d q) (type u8 p) (type u1 inc))
            (when (< r d) (setq r (wrap 128 (ash r 1)) e (- e 1)))
            ;; E is the quotient's exponent and R/D is 1 to 2: E + 1 bits of quotient, but no more than the precision
            (when (>= e 0)
              (dotimes (k (min (+ e 1) p))
                (when (> k 0) (setq r (wrap 128 (ash r 1)) q (wrap 128 (ash q 1))))
                (when (>= r d) (setq r (wrap 128 (- r d)) q (logior q 1))))
              (setq left (max 0 (- e (- p 1)))))
            (cond
              ((and (> left 0) (/= r 0)) (setq cc 2))
              ((and (= left 0) (>= e -1))
               ;; twice the remainder against the divisor; for E -1 the remainder is all of A, halved
               (let* ((r2x (if (= e -1) r (wrap 128 (ash r 1)))))
                 (declare (type u128 r2x))
                 (setq inc (bfp-inc (bfp-rm cpu m4) sq (bit-at q 0) (if (>= r2x d) 1 0) (if (or (= r2x 0) (= r2x d)) 0 1)))))
              ((= left 0) (setq inc (bfp-inc (bfp-rm cpu m4) sq 0 0 1))))
            ;; the remainder: of the exact quotient digits, or A less one more divisor
            (cond
              ((and (= inc 1) (< e 0)) (setq rem (bfp-sum cpu ,f rm sa ea (bfp-sig ,f a) (logxor sa 1) eb d)))
              ((< e 0) (setq rem (bfp-round cpu ,f rm sa ea (wrap 128 (ash (bfp-sig ,f a) 15)) ,f 0)))
              ((and (= r 0) (= inc 0)) (setq rem (bfp-zero ,f sa)))
              ((= inc 1) (setq rem (bfp-norm cpu ,f rm (logxor sa 1) (+ eb 15) (wrap 128 (- d r)))))
              (t (setq rem (bfp-norm cpu ,f rm sa (+ eb left 15) r))))
            (setq q (wrap 128 (+ q inc)))
            (if (= q 0)
                (setq quo (bfp-zero ,f sq))
                (let* ((n (integer-length q)) (en (+ left n -1)))
                  (declare (type s32 n en))
                  ;; too large a quotient is given divided by 2^192 or 2^1536
                  (when (> en (bfp-bias ,f)) (setq en (- en ,(if (= f 0) 192 1536)) cc (+ cc 1)))
                  (setq quo (bfp-pack ,f sq en (if (> n p) (ash q -1) (wrap 128 (ash q (- p n)))))))))))
       (bfp-end rem (progn (set-bf ,f r1 res) (set-bf ,f r3 quo) (set-cc cc))))))
(def-bfp-divint diebr 0 "Divide to Integer (short BFP)")
(def-bfp-divint didbr 1 "Divide to Integer (long BFP)")

;;; ---- The FPC ----------------------------------------------------------------

(defun fpc-valid-p (v)
  "no bit set that is not assigned, and a BFP rounding mode that is one ([ZPOP] 9-10)"
  (declare (type u32 v))
  (and (= (logand v #x03030088) 0) (not (and (>= (logand v 7) 4) (<= (logand v 7) 6)))))
(defmacro fpc-check (v)
  "V for the FPC, or a specification exception; without the floating-point-extension facility bit 29 is no mode bit"
  `(let ((v ,v))
     (unless (feature-case (:zarch (fpc-valid-p v)) (t (= (logand v #x070700FC) 0))) (raise :specification))
     v))

(defs390 efpc  (:since :esa390) (:doc "Extract FPC") (bfp-begin) (set-g32 r1 (s390-fpc cpu)))
(defs390 stfpc (:since :esa390) (:doc "Store FPC")   (bfp-begin) (set-mem 32 (ea-bd b1 d1) (s390-fpc cpu)))
(defs390 sfpc  (:since :esa390) (:doc "Set FPC")     (bfp-begin) (setf (s390-fpc cpu) (fpc-check (g32 r1))))
(defs390 lfpc  (:since :esa390) (:doc "Load FPC")    (bfp-begin) (setf (s390-fpc cpu) (fpc-check (mem 32 (ea-bd b1 d1)))))
(defs390 srnm  (:since :esa390) (:doc "Set BFP Rounding Mode (2 bits)")
  (bfp-begin)
  (setf (s390-fpc cpu) (logior (logand (s390-fpc cpu) #xFFFFFFF8) (logand (ea-bd b1 d1) 3))))
(defs390 srnmb (:since :zarch) (:doc "Set BFP Rounding Mode (3 bits)")
  (bfp-begin)
  (let ((m (wrap 8 (ea-bd b1 d1))))
    (when (and (> m 3) (/= m 7)) (raise :specification))
    (setf (s390-fpc cpu) (logior (logand (s390-fpc cpu) #xFFFFFFF8) m))))

;; LOAD FPC AND SIGNAL, SET FPC AND SIGNAL: the old flags stay on, and one of them that the new masks enable signals: a
;; data exception with a code of its own after the FPC is loaded ([ZPOP] 9-12, 20-37)
(defmacro fpc-signal (source)
  `(let* ((new (fpc-check ,source)) (flags (bit-field (s390-fpc cpu) 16 8)) (hit (logand flags (bit-field new 24 8)))
          (w (ash (bit-at flags 3) 3)))
     (setf (s390-fpc cpu) (logior new (ash flags 16)))
     (when (/= (logand hit #xFC) 0)
       (data-exception (cond ((= (bit-at hit 7) 1) #x83) ((= (bit-at hit 6) 1) #x43)
                             ((= (bit-at hit 5) 1) (logior #x23 w)) ((= (bit-at hit 4) 1) (logior #x13 w))
                             ((= (bit-at hit 3) 1) #x0B) (t #x07))))))
(defs390 lfas  (:since :zarch) (:doc "Load FPC and Signal")
  (unless (afp-on) (data-exception 3))
  (fpc-signal (mem 32 (ea-bd b1 d1))))
(defs390 sfasr (:since :zarch) (:doc "Set FPC and Signal")
  (unless (afp-on) (data-exception 3))
  (fpc-signal (g32 r1)))

;;; ---- Registers of any contents ----------------------------------------------

(defs390 lzxr (:since :esa390) (:doc "Load Zero (extended)") (hfp-xreg r1) (set-bf 2 r1 0))
(defs390 lxr  (:since :esa390) (:doc "Load (extended)") (hfp-xreg r1) (hfp-xreg r2) (set-bf 2 r1 (bf-reg 2 r2)))
(defs390 lpdfr (:since :zarch) (:doc "Load Positive (no CC)") (hfp-reg r1) (hfp-reg r2) (set-f64 r1 (bit-field (f64 r2) 0 63)))
(defs390 lndfr (:since :zarch) (:doc "Load Negative (no CC)") (hfp-reg r1) (hfp-reg r2)
  (set-f64 r1 (logior (f64 r2) #x8000000000000000)))
(defs390 lcdfr (:since :zarch) (:doc "Load Complement (no CC)") (hfp-reg r1) (hfp-reg r2)
  (set-f64 r1 (logxor (f64 r2) #x8000000000000000)))
(defs390 cpsdr (:since :zarch) (:doc "Copy Sign") (hfp-reg r1) (hfp-reg r2) (hfp-reg r3)
  (set-f64 r1 (logior (logand (f64 r3) #x8000000000000000) (bit-field (f64 r2) 0 63))))

;;; ---- BFP and HFP ------------------------------------------------------------

;; CONVERT BFP TO HFP: to a long HFP number, truncated after its 56 bits; what is too large, an infinity and a NaN become
;; the largest number (a NaN keeps its sign), too small a number a zero, and none of these is an exception: condition
;; code 3 for the first, the sign's for the others ([ZPOP] 9-25)
(defmacro def-bfp-hfp (name f doc)
  `(defs390 ,name (:since :esa390) (:doc ,doc)
     (bfp-begin)
     (let* ((x (bf-reg ,f r2)) (s (bfp-sign ,f x)) (cc (if (= s 1) 1 2)) (r 0))
       (declare (type u64 r) (type u8 cc))
       (cond ((bfp-zero-p ,f x) (setq cc 0))
             ((or (bfp-nan-p ,f x) (bfp-inf-p ,f x)) (setq cc 3 r #x7FFFFFFFFFFFFFFF))
             (t ;; 16^c with the leading digit not zero: e + 1 = 4 c - n, n 0 to 3 zero bits before the leading one
              (let* ((e (+ (bfp-exp ,f x) 1)) (c (ash (+ e 3) -2)) (n (- (* 4 c) e)))
                (declare (type s32 e c n))
                (cond ((> c 63) (setq cc 3 r #x7FFFFFFFFFFFFFFF))
                      ((< c -64) (setq r 0))
                      (t (setq r (wrap 64 (logior (ash (+ c 64) 56) (ash (bfp-sig ,f x) (- -57 n))))))))))
       (set-f64 r1 (logior (ash s 63) r))
       (set-cc cc))))
(def-bfp-hfp thder 0 "Convert BFP to HFP (short to long)")
(def-bfp-hfp thdr  1 "Convert BFP to HFP (long)")

;; CONVERT HFP TO BFP: M3 0 truncates; no IEEE exception: an underflow is a subnormal or a zero, an overflow the infinity
;; or the largest number that the rounding gives, and condition code 3
(defmacro def-hfp-bfp (name f doc)
  `(defs390 ,name (:since :esa390) (:doc ,doc)
     (bfp-begin)
     (when (or (= m3 2) (> m3 7) (feature-case (:zarch nil) (t (= m3 3)))) (raise :specification))
     (let* ((x (f64 r2)) (s (bit-at x 63)) (frac (bit-field x 0 56)) (fpc (s390-fpc cpu)) (r 0) (cc 0))
       (declare (type u128 r) (type u32 fpc))
       (if (= frac 0)
           (setq r (bfp-zero ,f s))
           (let ((n (integer-length frac)))
             ;; the arithmetic without the program's masks and flags
             (setf (s390-fpc cpu) 0)
             (setq r (bfp-round cpu ,f (if (= m3 0) 2 (bfp-rm cpu m3)) s
                                (+ (* 4 (- (bit-field x 56 7) 64)) (- n 57)) (wrap 128 (ash frac (- 128 n))) ,f 1)
                   cc (if (= (bit-at (s390-fpc cpu) 21) 1) 3 (if (= s 1) 1 2)))
             (setf (s390-fpc cpu) fpc)))
       (set-bf ,f r1 r)
       (set-cc cc))))
(def-hfp-bfp tbedr 0 "Convert HFP to BFP (long to short)")
(def-hfp-bfp tbdr  1 "Convert HFP to BFP (long)")
