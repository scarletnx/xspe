;;;; float.lisp - the CDC 60-bit floating point: sum, product, quotient (plain, rounded, double), normalize, pack, unpack.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The format [C170HR] 5-9 to 5-12 (figure 5-4, table 5-1): bit 59 the
;;;; coefficient's sign, bits 58-48 the exponent biased by complementing its
;;;; sign (2000 is +0), bits 47-0 the integer coefficient; a negative number
;;;; is the one's complement of the whole word. So the magnitude form of V
;;;; is V xor its sign spread over 60 bits, and its exponent field e (0 to
;;;; 3777) is the exponent e - 2000 when e >= 2000, e - 1777 below (the
;;;; one's complement exponent: UNBIAS). 3777 is the infinite (overflow),
;;;; 1777 the indefinite, 0 the underflow (tables 5-2 to 5-5 the results of
;;;; those operands).
;;;;
;;;; The algorithms are the manual's descriptions (4-18 to 4-26): the sum
;;;; aligns the coefficient of the smaller exponent right by the difference
;;;; and adds in a 96-bit (here 98-bit, with two guard bits of sign) one's
;;;; complement adder, the upper 48 bits the single result and the lower 48
;;;; with the exponent less 48 the double one, a carry out of the
;;;; coefficient a right shift of one; the rounded forms put a half in the
;;;; bit below each coefficient (when both are normalized or the signs
;;;; differ); the product's coefficient is the upper (or lower, double) 48
;;;; bits of the 96-bit product, shifted left one when both operands are
;;;; normalized and its top bit is clear, the rounded product a half of the
;;;; lower bits' top (bit 46) added; both coefficients with zero exponents
;;;; and not both normalized are an integer product (the lower half,
;;;; [C170HR] 4-24 "DX ... integer multiply"); the quotient divides by
;;;; restoring division of the dividend's coefficient (shifted left one
;;;; when smaller than the divisor's) for 48 bits, the rounded one shifting
;;;; in the bits 0101... (a third of a unit). Where the manual's words leave
;;;; a bit open (which operand a tie of exponents aligns, the round bit's
;;;; place past a shift of 48, the out-of-range exponents' order) the
;;;; behaviour is [DTCYBER] float.c's, which runs NOS: a cross-check of
;;;; facts, the code our own. tests/isa/cdc60/fcheck.lisp compares every
;;;; function with float.c on many operands.
;;;;
;;;; Static-subset functions on 64-bit words.

(in-package :isa.cdc60)

(defconstant +m48+ #xFFFFFFFFFFFF)
(defconstant +m50+ #x3FFFFFFFFFFFF)
(defconstant +m60+ #xFFFFFFFFFFFFFFF)
(defconstant +ind+ (ash #o1777 48))

(declaim (inline f60-sign f60-ir f60-ovfl f60-unbias f60-bias))

(defun f60-sign (v)
  "V's sign spread over 60 bits: 0 or 77...7"
  (declare (type (unsigned-byte 64) v))
  (the (unsigned-byte 64) (if (logbitp 59 v) +m60+ 0)))

(defun f60-ir (e)
  "is exponent field E (12 bits of a magnitude form) in range: neither infinite nor indefinite"
  (declare (type (unsigned-byte 32) e))
  (/= (logand e #o1777) #o1777))

(defun f60-ovfl (s)
  "the infinite of sign S (0 or 77...7): 3777 or 4000 and a zero coefficient"
  (declare (type (unsigned-byte 64) s))
  (the (unsigned-byte 64) (ash (logxor #o3777 (ldb (byte 12 48) s)) 48)))

(defun f60-unbias (e)
  "the exponent of field E (0 to 3777): one's complement, 2000 is +0 and 1777 is -0"
  (declare (type (unsigned-byte 32) e))
  (let ((x (- e #o2000)))
    (declare (type (signed-byte 32) x))
    (the (signed-byte 32) (- x (ash x -11)))))

(defun f60-bias (x)
  "the field of exponent X, its one's complement form biased: the inverse of F60-UNBIAS"
  (declare (type (signed-byte 32) x))
  (the (signed-byte 32) (+ x #o2000 (ash x -11))))

;;; ---- the sum: 30 to 35 -------------------------------------------------------------

(defun cdc60-fadd (v1 v2 round double f175)
  "V1 + V2: ROUND 1 for RX (34), DOUBLE 1 for DX (32), F175 1 on a model with the 175's limits"
  (declare (type (unsigned-byte 64) v1 v2) (type (unsigned-byte 8) round double f175))
  (let* ((s1 (f60-sign v1)) (s2 (f60-sign v2))
         (u1 (logxor v1 s1)) (u2 (logxor v2 s2))
         (e1 (ldb (byte 12 48) u1)) (e2 (ldb (byte 12 48) u2)))
    (declare (type (unsigned-byte 64) s1 s2 u1 u2) (type (unsigned-byte 32) e1 e2))
    (cond
      ((not (f60-ir e1))
       (if (or (= e1 #o1777) (= e2 #o1777) (and (= e2 #o3777) (/= s1 s2))) +ind+ (f60-ovfl s1)))
      ((not (f60-ir e2)) (if (= e2 #o1777) +ind+ (f60-ovfl s2)))
      (t
       (let* ((x1 (f60-unbias e1)) (x2 (f60-unbias e2))
              ;; the round bits: bit 47 of both coefficients, or the signs differ
              (rb (logior (logand u1 u2) (logxor s1 s2)))
              (first (> x1 x2))
              (big (if first u1 u2)) (bigs (if first s1 s2))
              (small (logand (if first u2 u1) +m48+)) (sms (if first s2 s1))
              (exp (if first x1 x2))
              (shift (if first (- x1 x2) (- x2 x1)))
              (s50 (ash sms -10)) (s48 (ash sms -12))
              (upper (logxor (logand big +m48+) (ash bigs -10)))
              (lower (logxor (ash bigs -12) (if (= round 1) (ash 1 47) 0))))
         (declare (type (signed-byte 32) x1 x2 exp shift)
                  (type (unsigned-byte 64) rb big bigs small sms s50 s48 upper lower))
         (cond ((< shift 48)
                (setq upper (+ upper (logxor (ash small (- shift)) s50)))
                (setq lower (+ lower (logxor (logior (logand (ash small (- 48 shift)) +m48+)
                                                     (if (= round 1) (ash (logand rb (ash 1 47)) (- shift)) 0))
                                             s48))))
               ((< shift 96)
                (setq upper (+ upper s50))
                (setq lower (+ lower (logxor (ash small (- 48 shift)) s48))))
               (t (setq upper (+ upper s50) lower (+ lower s48))))
         ;; the 98-bit one's complement adder: carry into the upper half, the end-around carry
         (setq upper (+ upper (ash lower -48)) lower (logand lower +m48+))
         (setq lower (+ lower (ash (+ upper (ash (1+ lower) -48)) -50)))
         (setq upper (logand (+ upper (ash lower -48)) +m50+) lower (logand lower +m48+))
         (let ((rs (if (logbitp 49 upper) +m60+ 0)))
           (declare (type (unsigned-byte 64) rs))
           (setq upper (logxor upper (ash rs -10)) lower (logxor lower (ash rs -12)))
           (if (= double 1)
               (cond ((and (= f175 1) (< exp (- #o1717))) 0)
                     (t
                      (when (/= (ash upper -48) 0)
                        (setq lower (logior (ash (logand upper 1) 47) (ash lower -1)) exp (1+ exp)))
                      (if (< exp (- #o1717))
                          0
                          (logxor (logior (ash (f60-bias (- exp 48)) 48) (logand lower +m48+)) rs))))
               (progn
                 (when (/= (ash upper -48) 0)
                   (setq upper (ash upper -1) exp (1+ exp)))
                 (logand (logxor (logior (ash (f60-bias exp) 48) upper) rs) +m60+)))))))))

;;; ---- the product: 40 to 42 ---------------------------------------------------------

(defun cdc60-fmul (v1 v2 round double f175)
  "V1 * V2: ROUND 1 for RM (41), DOUBLE 1 for DM (42)"
  (declare (type (unsigned-byte 64) v1 v2) (type (unsigned-byte 8) round double f175))
  (let* ((s1 (f60-sign v1)) (s2 (f60-sign v2)) (s (logxor s1 s2))
         (u1 (logxor v1 s1)) (u2 (logxor v2 s2))
         (e1 (ldb (byte 12 48) u1)) (e2 (ldb (byte 12 48) u2)))
    (declare (type (unsigned-byte 64) s1 s2 s u1 u2) (type (unsigned-byte 32) e1 e2))
    (cond
      ((not (f60-ir e1)) (if (or (= e1 #o1777) (= e2 #o1777) (= e2 0)) +ind+ (f60-ovfl s)))
      ((not (f60-ir e2)) (if (or (= e2 #o1777) (= e1 0)) +ind+ (f60-ovfl s)))
      (t
       (let* ((c1 (logand u1 +m48+)) (c2 (logand u2 +m48+))
              (norm (logand (ash (logand c1 c2) -47) 1))
              (p (+ (* (the (unsigned-byte 128) c1) c2) (if (= round 1) (ash 1 46) 0)))
              (upper (ldb (byte 64 48) p)) (lower (ldb (byte 48 0) p)))
         (declare (type (unsigned-byte 64) c1 c2 norm upper lower) (type (unsigned-byte 128) p))
         (cond
           ((and (= norm 0) (= e1 0) (= e2 0)) (logxor (if (= double 1) lower upper) s))
           ((or (= e1 0) (= e2 0)) 0)
           (t
            (let ((x (+ (f60-unbias e1) (f60-unbias e2))))
              (declare (type (signed-byte 32) x))
              (if (= double 1)
                  (cond ((and (= f175 1) (> x #o1777)) (f60-ovfl s))
                        ((and (= f175 1) (<= x (- #o1777))) 0)
                        (t
                         (when (and (= norm 1) (= (ash upper -47) 0))
                           (setq lower (logand (ash lower 1) +m48+) x (1- x)))
                         (if (> x #o1777)
                             (f60-ovfl s)
                             (let ((b (f60-bias x)))
                               (if (< b 0) 0 (logxor (logior (ash b 48) lower) s))))))
                  (cond ((and (= f175 1) (> (+ x 48) #o1777)) (f60-ovfl s))
                        ((and (= f175 1) (<= (+ x 48) (- #o1777))) 0)
                        (t
                         (when (and (= norm 1) (= (ash upper -47) 0))
                           (setq upper (logior (ash upper 1) (logand (ash lower -47) 1)) x (1- x)))
                         (if (> x #o1717)
                             (f60-ovfl s)
                             (let ((b (f60-bias (+ x 48))))
                               (if (< b 0) 0 (logxor (logior (ash b 48) upper) s)))))))))))))))

;;; ---- the quotient: 44, 45 ----------------------------------------------------------

(defun cdc60-fdiv (v1 v2 round)
  "V1 / V2: ROUND 1 for RD (45)"
  (declare (type (unsigned-byte 64) v1 v2) (type (unsigned-byte 8) round))
  (let* ((s1 (f60-sign v1)) (s2 (f60-sign v2)) (s (logxor s1 s2))
         (u1 (logxor v1 s1)) (u2 (logxor v2 s2))
         (e1 (ldb (byte 12 48) u1)) (e2 (ldb (byte 12 48) u2)))
    (declare (type (unsigned-byte 64) s1 s2 s u1 u2) (type (unsigned-byte 32) e1 e2))
    (cond
      ((not (f60-ir e1)) (if (or (= e1 #o1777) (= e2 #o1777) (= e2 #o3777)) +ind+ (f60-ovfl s)))
      ((not (f60-ir e2)) (if (= e2 #o1777) +ind+ 0))
      ((or (= e1 0) (= e2 0)) (cond ((/= e1 0) (f60-ovfl s)) ((/= e2 0) 0) (t +ind+)))
      (t
       (let ((c1 (logand u1 +m48+)) (c2 (logand u2 +m48+)))
         (declare (type (unsigned-byte 64) c1 c2))
         (if (>= c1 (ash c2 1))
             +ind+
             (let ((x (- (f60-unbias e1) (f60-unbias e2))) (rb 0))
               (declare (type (signed-byte 32) x) (type (unsigned-byte 64) rb))
               (when (< c1 c2)
                 (setq c1 (ash c1 1) x (1- x))
                 (when (= round 1) (setq rb 1)))
               (if (> x #o2056)
                   (f60-ovfl s)
                   (let ((b (f60-bias (- x 47))) (q 0))
                     (declare (type (signed-byte 32) b) (type (unsigned-byte 64) q))
                     (if (< b 0)
                         0
                         (progn
                           (dotimes (n 48)
                             (setq q (ash q 1))
                             (when (>= c1 c2) (setq c1 (- c1 c2) q (1+ q)))
                             (if (= round 1)
                                 (setq c1 (logior (ash c1 1) rb) rb (- 1 rb))
                                 (setq c1 (ash c1 1))))
                           (logxor (logior (ash b 48) q) s))))))))))))

;;; ---- normalize, unpack, pack: 24 to 27 ---------------------------------------------

(defun cdc60-normalize (v round)
  "-> V normalized (ROUND 1: the round bit, the complement of the sign, enters with the first shift) and the shift count (0 for an infinite or indefinite V, 48 for a zero coefficient)"
  (declare (type (unsigned-byte 64) v) (type (unsigned-byte 8) round))
  (let* ((s (f60-sign v)) (u (logxor v s))
         (c (logand u +m48+)) (e (ldb (byte 12 48) u))
         (n (if (= c 0) 48 (- 47 (- (integer-length c) 1)))))
    (declare (type (unsigned-byte 64) s u c) (type (unsigned-byte 32) e n))
    (cond ((= (logand e #o1777) #o1777) (values v 0))
          ((and (= round 0) (= c 0)) (values 0 48))
          (t
           ;; the shift, the round bit entering first: a half below the
           ;; coefficient, worth 2^(n-1) after n shifts
           (let ((c (logand (logior (ash c n) (if (and (= round 1) (> n 0)) (ash 1 (1- n)) 0)) +m48+))
                 (b (f60-bias (- (f60-unbias e) n))))
             (declare (type (unsigned-byte 64) c) (type (signed-byte 32) b))
             (values (if (< b 0) 0 (logxor (logior (ash (logand b #o7777) 48) c) s)) n))))))

(defun cdc60-unpack (v)
  "-> V's coefficient sign-extended to 60 bits (UX's Xi), and its exponent as an 18-bit one's complement quantity (UX's Bj)"
  (declare (type (unsigned-byte 64) v))
  (let* ((s (f60-sign v)) (u (logxor v s)))
    (declare (type (unsigned-byte 64) s u))
    (values (logxor (logand u +m48+) s) (wrap 18 (- (ldb (byte 12 48) u) #o2000)))))

(defun cdc60-pack (c e)
  "the floating point word of coefficient C (60-bit signed) and exponent E (Bj's low 11 bits)"
  (declare (type (unsigned-byte 64) c) (type (unsigned-byte 32) e))
  (let* ((s (f60-sign c)) (u (logxor c s)))
    (declare (type (unsigned-byte 64) s u))
    (logxor (logior (ash (logand (logxor e #o2000) #o3777) 48) (logand u +m48+)) s)))
