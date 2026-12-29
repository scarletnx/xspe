;;;; floatprove.lisp - regression tests for formal IEEE 754 SAT bit-blasting (src/core/floatprove.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isel)

(let ((*print-pretty* nil)
      (*prove-build-mode* :lle)
      (passed 0)
      (failed 0))
  (labels
      ((check-proved (label a b &key fields assume)
         (let ((r (prove-same a b :fields fields :assume assume)))
           (if (and (eq (car r) :proved)
                    (eq (prove-proof-kind r) :proved)
                    (null (getf (cdr r) :exact)))
               (incf passed)
               (progn (incf failed)
                      (format t "FAIL (expected formal :proved): ~A -> ~S~%" label r)))))
       (check-refuted (label a b &key fields assume)
         (let ((r (prove-same a b :fields fields :assume assume)))
           (if (and (eq (car r) :refuted) (consp (second r)))
               (let* ((cex (second r))
                      (names (mapcar #'car fields))
                      (vals (mapcar (lambda (nm) (or (cdr (assoc nm cex)) 0)) names))
                      (fa (eval `(function (lambda ,names (declare (ignorable ,@names)) ,a))))
                      (fb (eval `(function (lambda ,names (declare (ignorable ,@names)) ,b))))
                      (va (apply fa vals))
                      (vb (apply fb vals))
                      (ok-assume (if assume
                                     (apply (eval `(function (lambda ,names (declare (ignorable ,@names)) ,assume))) vals)
                                     t)))
                 (if (and ok-assume (not (eql va vb)))
                     (incf passed)
                     (progn (incf failed)
                            (format t "FAIL (spurious counterexample): ~A cex=~S assume=~S va=~S vb=~S~%"
                                    label cex ok-assume va vb))))
               (progn (incf failed)
                      (format t "FAIL (expected :refuted with cex): ~A -> ~S~%" label r)))))
       (check-host-refuted (label a b &key fields assume)
         (let ((r (prove-same a b :fields fields :assume assume)))
           (if (and (eq (car r) :refuted) (consp (second r)))
               (incf passed)
               (progn (incf failed)
                      (format t "FAIL (expected host :refuted): ~A -> ~S~%" label r)))))
       (check-not-proved (label a b &key fields assume)
         (let ((r (prove-same a b :fields fields :assume assume)))
           (if (not (eq (car r) :proved))
               (incf passed)
               (progn (incf failed)
                      (format t "FAIL (must NOT be :proved): ~A -> ~S~%" label r))))))

    ;; 1. Bit/sign/canonicalization/flush & classification across all 4 formats
    (let ((*prove-host-ieee-nan* t))
      (dolist (spec '((:f16 16 #x8000 #x7C00 #x7E00 #x7C01)
                      (:bf16 16 #x8000 #x7F80 #x7FC0 #x7F81)
                      (:f32 32 #x80000000 #x7F800000 #x7FC00000 #x7F800001)
                      (:f64 64 #x8000000000000000 #x7FF0000000000000 #x7FF8000000000000 #x7FF0000000000001)))
        (destructuring-bind (fmt w sign-mask inf-bits dnan snan-ex) spec
          (declare (ignore inf-bits))
          (let ((fs1 (list (cons 'a w)))
                (fs2 (list (cons 'a w) (cons 'b w)))
                (no-nan `(and (not (fnan-p ,fmt a)) (not (fnan-p ,fmt b))))
                (no-num-nan `(and (not (fsnan-p ,fmt a)) (not (fsnan-p ,fmt b))
                                  (not (and (fnan-p ,fmt a) (fnan-p ,fmt b)))))
                (tag (symbol-name fmt)))
            (check-proved (format nil "~A fneg involution" tag)
                          `(fneg ,fmt (fneg ,fmt a)) 'a :fields fs1)
            (check-proved (format nil "~A fabs invariant under fneg" tag)
                          `(fabs ,fmt (fneg ,fmt a)) `(fabs ,fmt a) :fields fs1)
            (check-proved (format nil "~A fcopysign bit def" tag)
                          `(fcopysign ,fmt a b) `(logior (fabs ,fmt a) (ash (fsign ,fmt b) ,(1- w))) :fields fs2)
            (check-proved (format nil "~A fcopysign self" tag)
                          `(fcopysign ,fmt a a) 'a :fields fs1)
            (check-proved (format nil "~A fquiet idempotent" tag)
                          `(fquiet ,fmt (fquiet ,fmt a)) `(fquiet ,fmt a) :fields fs1)
            (check-proved (format nil "~A fdefault-nan is qNaN" tag)
                          `(b2i (and (fnan-p ,fmt (fdefault-nan ,fmt)) (not (fsnan-p ,fmt (fdefault-nan ,fmt)))))
                          1 :fields fs1)
            (check-proved (format nil "~A fcanon identity" tag)
                          `(fcanon ,fmt a) `(wrap ,w a) :fields fs1)
            (check-proved (format nil "~A fdaz == fftz and idempotent" tag)
                          `(fftz ,fmt (fdaz ,fmt a)) `(fdaz ,fmt a) :fields fs1)
            (check-proved (format nil "~A finfinity class" tag)
                          `(b2i (and (finf-p ,fmt (finfinity ,fmt (fsign ,fmt a)))
                                     (= (fsign ,fmt (finfinity ,fmt (fsign ,fmt a))) (fsign ,fmt a))))
                          1 :fields fs1)
            ;; Classification partition & implications
            (check-proved (format nil "~A fsnan implies fnan" tag)
                          `(b2i (or (not (fsnan-p ,fmt a)) (fnan-p ,fmt a))) 1 :fields fs1)
            (check-proved (format nil "~A classes mutually exclusive" tag)
                          `(+ (b2i (fzero-p ,fmt a)) (b2i (fsubnormal-p ,fmt a))
                              (b2i (finf-p ,fmt a)) (b2i (fnan-p ,fmt a)))
                          `(if (or (fzero-p ,fmt a) (fsubnormal-p ,fmt a) (finf-p ,fmt a) (fnan-p ,fmt a)) 1 0)
                          :fields fs1)
            ;; Comparisons & signaling flags
            (check-proved (format nil "~A feq symmetric" tag)
                          `(feq ,fmt a b) `(feq ,fmt b a) :fields fs2)
            (check-proved (format nil "~A fle == flt | feq" tag)
                          `(fle ,fmt a b) `(logior (flt ,fmt a b) (feq ,fmt a b)) :fields fs2)
            (check-proved (format nil "~A flt == !fle(b,a) & !unord" tag)
                          `(flt ,fmt a b) `(b2i (and (= (fle ,fmt b a) 0) (= (funord ,fmt a b) 0))) :fields fs2)
            (check-proved (format nil "~A fcmp-signals == funord" tag)
                          `(fcmp-signals ,fmt :lt a b) `(funord ,fmt a b) :fields fs2)
            (check-proved (format nil "~A -0 == +0 and not <" tag)
                          `(logior (feq ,fmt ,sign-mask 0) (ash (flt ,fmt ,sign-mask 0) 1) (ash (fle ,fmt ,sign-mask 0) 2))
                          5 :fields fs1)
            (check-proved (format nil "~A fflags feq == snan" tag)
                          `(fflags feq ,fmt a b) `(b2i (or (fsnan-p ,fmt a) (fsnan-p ,fmt b))) :fields fs2)
            ;; Min/Max & MinNum/MaxNum (non-NaN symmetry + guest canonical dnan)
            (check-proved (format nil "~A fmin symmetric" tag)
                          `(fmin ,fmt a b) `(fmin ,fmt b a) :fields fs2 :assume no-nan)
            (check-proved (format nil "~A fmax symmetric" tag)
                          `(fmax ,fmt a b) `(fmax ,fmt b a) :fields fs2 :assume no-nan)
            (check-proved (format nil "~A fminnum symmetric" tag)
                          `(fminnum ,fmt a b) `(fminnum ,fmt b a) :fields fs2 :assume no-num-nan)
            (check-proved (format nil "~A fmaxnum symmetric" tag)
                          `(fmaxnum ,fmt a b) `(fmaxnum ,fmt b a) :fields fs2 :assume no-num-nan)
            (check-proved (format nil "~A fmin/fmax -0 < +0" tag)
                          `(b2i (and (= (fmin ,fmt ,sign-mask 0) ,sign-mask) (= (fmax ,fmt ,sign-mask 0) 0)
                                     (= (fminnum ,fmt 0 ,sign-mask) ,sign-mask) (= (fmaxnum ,fmt 0 ,sign-mask) 0)))
                          1 :fields fs1)
            (check-proved (format nil "~A fminnum qNaN returns non-NaN" tag)
                          `(fminnum ,fmt ,dnan a) 'a :fields fs1 :assume `(not (fnan-p ,fmt a)))
            (check-proved (format nil "~A fminnum sNaN returns dnan" tag)
                          `(fminnum ,fmt ,snan-ex a) dnan :fields fs1)
            (check-proved (format nil "~A fneg/fmin/fmax duality" tag)
                          `(fneg ,fmt (fmin ,fmt a b)) `(fmax ,fmt (fneg ,fmt a) (fneg ,fmt b))
                          :fields fs2 :assume no-nan)
            ;; Subtle counterexamples caught by SAT (exact bit patterns verified against core/float)
            (check-refuted (format nil "~A fzero-p /= (= a 0) [-0.0]" tag)
                           `(b2i (fzero-p ,fmt a)) '(b2i (= a 0)) :fields fs1)
            (check-refuted (format nil "~A fdaz /= identity [subnormal]" tag)
                           `(fdaz ,fmt a) 'a :fields fs1)
            (check-refuted (format nil "~A feq /= bit-eq [-0/+0 or NaN]" tag)
                           `(feq ,fmt a b) '(b2i (= a b)) :fields fs2)
            (check-refuted (format nil "~A fnan /= fsnan [qNaN]" tag)
                           `(b2i (fnan-p ,fmt a)) `(b2i (fsnan-p ,fmt a)) :fields fs1)
            (check-refuted (format nil "~A fmin /= fminnum [qNaN]" tag)
                           `(fmin ,fmt a b) `(fminnum ,fmt a b) :fields fs2 :assume no-num-nan)
            (check-refuted (format nil "~A fmin /= flt-select [-0/+0 or NaN]" tag)
                           `(fmin ,fmt a b) `(if (= (flt ,fmt a b) 1) a b) :fields fs2)
            (check-refuted (format nil "~A fquiet /= fdefault-nan [payload]" tag)
                           `(fquiet ,fmt a) `(fdefault-nan ,fmt) :fields fs1 :assume `(fnan-p ,fmt a))))))

    ;; 2. Exact integer-in-float range proofs & overflow boundaries
    (check-proved "f32 exact signed <= 2^24 roundtrip"
                  '(fcvt-to-int :f32 :rtz (int-to-f :f32 :rne (sext 25 n)) -16777216 16777216)
                  '(sext 25 n) :fields '((n . 25)) :assume '(and (>= (sext 25 n) -16777216) (<= (sext 25 n) 16777216)))
    (check-proved "f32 exact <= 2^24 rounding-mode invariant"
                  '(int-to-f :f32 :rne (wrap 24 n)) '(int-to-f :f32 :rtz (wrap 24 n)) :fields '((n . 24)))
    (check-refuted "f32 25-bit unsigned loses precision at 2^24+1"
                   '(fcvt-to-int :f32 :rtz (int-to-f :f32 :rne n) 0 33554431) 'n :fields '((n . 25)))
    (check-proved "f16 exact <= 2^11 roundtrip"
                  '(fcvt-to-int :f16 :rtz (int-to-f :f16 :rne n) 0 2048) 'n
                  :fields '((n . 12)) :assume '(<= n 2048))
    (check-refuted "f16 loses precision at 2049"
                   '(fcvt-to-int :f16 :rtz (int-to-f :f16 :rne n) 0 4095) 'n :fields '((n . 12)))
    (check-proved "f16 int-to-f overflow boundary (65504 vs 65520)"
                  '(logior (int-to-f :f16 :rne 65504) (ash (int-to-f :f16 :rne 65520) 16)
                           (ash (int-to-f :f16 :rtz 65520) 32))
                  (logior #x7BFF (ash #x7C00 16) (ash #x7BFF 32)) :fields '((n . 8)))
    (check-proved "bf16 exact <= 2^8 roundtrip"
                  '(fcvt-to-int :bf16 :rtz (int-to-f :bf16 :rne n) 0 256) 'n
                  :fields '((n . 9)) :assume '(<= n 256))
    (check-refuted "bf16 loses precision at 257"
                   '(fcvt-to-int :bf16 :rtz (int-to-f :bf16 :rne n) 0 511) 'n :fields '((n . 9)))
    ;; Symbolic rounding mode in fround-int (zero case-split sampling)
    (check-proved "f32 fround-int symbolic rounding mode"
                  '(fround-int :f32 rm x)
                  '(if (= rm 0) (fround-int :f32 :rne x)
                       (if (= rm 1) (fround-int :f32 :rna x)
                           (if (= rm 2) (fround-int :f32 :rtz x)
                               (if (= rm 3) (fround-int :f32 :rup x)
                                   (fround-int :f32 :rdn x)))))
                  :fields '((x . 32) (rm . 3)) :assume '(and (<= rm 4) (not (fnan-p :f32 x))))

    ;; 3. Exact bit-blasted fcvt (and fflags fcvt) across formats
    (check-proved "f32 -> f64 -> f32 roundtrip"
                  '(fcvt :f32 :f64 :rne (fcvt :f64 :f32 :rne x)) 'x
                  :fields '((x . 32)) :assume '(not (fnan-p :f32 x)))
    (check-proved "f16 -> f32 -> f16 roundtrip"
                  '(fcvt :f16 :f32 :rne (fcvt :f32 :f16 :rne x)) 'x
                  :fields '((x . 16)) :assume '(not (fnan-p :f16 x)))
    (check-proved "bf16 -> f32 -> bf16 roundtrip"
                  '(fcvt :bf16 :f32 :rne (fcvt :f32 :bf16 :rne x)) 'x
                  :fields '((x . 16)) :assume '(not (fnan-p :bf16 x)))
    (check-proved "bf16 -> f32 exact bit shift"
                  '(fcvt :f32 :bf16 :rne x) '(ash x 16)
                  :fields '((x . 16)) :assume '(not (fnan-p :bf16 x)))
    (check-proved "f16 -> f32 widening rounding-mode invariant"
                  '(fcvt :f32 :f16 :rne x) '(fcvt :f32 :f16 :rdn x)
                  :fields '((x . 16)) :assume '(not (fnan-p :f16 x)))
    (check-refuted "f32 -> f16 narrowing :rne /= :rtz"
                   '(fcvt :f16 :f32 :rne x) '(fcvt :f16 :f32 :rtz x)
                   :fields '((x . 32)) :assume '(not (fnan-p :f32 x)))
    (check-proved "fcvt :f32 :f64 :rne inexact flag == (:rup /= :rdn and not both zero)"
                  '(b2i (/= (logand (fflags fcvt :f32 :f64 :rne d) 16) 0))
                  '(b2i (and (/= (fcvt :f32 :f64 :rup d) (fcvt :f32 :f64 :rdn d))
                             (not (and (fzero-p :f32 (fcvt :f32 :f64 :rup d))
                                       (fzero-p :f32 (fcvt :f32 :f64 :rdn d))))))
                  :fields '((d . 64)) :assume '(not (fnan-p :f64 d)))

    ;; 4. Full bit-blasted IEEE 754 arithmetic for :bf16 and :f16
    (dolist (spec '((:bf16 #x3F80 #x4000 #x8000) (:f16 #x3C00 #x4000 #x8000)))
      (destructuring-bind (fmt one two mzero) spec
        (let ((fs1 '((a . 16))) (fs2 '((a . 16) (b . 16)))
              (tag (symbol-name fmt))
              (no-inf-cancel `(and (not (fnan-p ,fmt a)) (not (fnan-p ,fmt b))
                                   (not (and (finf-p ,fmt a) (finf-p ,fmt b)))))
              (no-zero-inf `(and (not (fnan-p ,fmt a)) (not (fnan-p ,fmt b))
                                 (not (and (finf-p ,fmt a) (fzero-p ,fmt b)))
                                 (not (and (fzero-p ,fmt a) (finf-p ,fmt b))))))
          (check-proved (format nil "~A fadd commutative" tag)
                        `(fadd ,fmt :rne a b) `(fadd ,fmt :rne b a)
                        :fields fs2 :assume no-inf-cancel)
          (check-proved (format nil "~A fmul commutative" tag)
                        `(fmul ,fmt :rne a b) `(fmul ,fmt :rne b a)
                        :fields fs2 :assume no-zero-inf)
          (check-proved (format nil "~A fsub == fadd(a, fneg(b))" tag)
                        `(fsub ,fmt :rne a b) `(fadd ,fmt :rne a (fneg ,fmt b))
                        :fields fs2 :assume no-inf-cancel)
          (check-proved (format nil "~A x * 1.0 == x" tag)
                        `(fmul ,fmt :rne a ,one) 'a :fields fs1 :assume `(not (fnan-p ,fmt a)))
          (check-proved (format nil "~A x / 1.0 == x" tag)
                        `(fdiv ,fmt :rne a ,one) 'a :fields fs1 :assume `(not (fnan-p ,fmt a)))
          (check-proved (format nil "~A x * 2.0 == x + x (all non-NaN incl subnormals/overflow)" tag)
                        `(fmul ,fmt :rne a ,two) `(fadd ,fmt :rne a a)
                        :fields fs1 :assume `(not (fnan-p ,fmt a)))
          (check-proved (format nil "~A x + (-0.0) == x in :rne" tag)
                        `(fadd ,fmt :rne a ,mzero) 'a :fields fs1 :assume `(not (fnan-p ,fmt a)))
          (check-refuted (format nil "~A x + (+0.0) /= x [-0.0]" tag)
                         `(fadd ,fmt :rne a 0) 'a :fields fs1 :assume `(not (fnan-p ,fmt a)))
          (check-proved (format nil "~A ffma(a, 1.0, b) == fadd(a, b)" tag)
                        `(ffma ,fmt :rne a ,one b) `(fadd ,fmt :rne a b)
                        :fields fs2 :assume no-inf-cancel)
          (check-proved (format nil "~A ffma(a, b, -0.0) == fmul(a, b) in :rne" tag)
                        `(ffma ,fmt :rne a b ,mzero) `(fmul ,fmt :rne a b)
                        :fields fs2 :assume no-zero-inf)
          ;; Host NaN payload mismatch on invalid op (+inf + -inf) is caught as :refuted
          (let ((r (prove-same `(fadd ,fmt :rne a b) `(fadd ,fmt :rne b a)
                               :fields fs2 :assume `(and (not (fnan-p ,fmt a)) (not (fnan-p ,fmt b))))))
            (if (eq (car r) :refuted) (incf passed)
                (progn (incf failed) (format t "FAIL (expected host NaN :refuted): ~A fadd +inf/-inf -> ~S~%" tag r))))
          (check-proved (format nil "~A fsqrt(a) == fsqrt(a) non-neg" tag)
                        `(fsqrt ,fmt :rne a) `(fsqrt ,fmt :rne a)
                        :fields fs1 :assume `(and (not (fnan-p ,fmt a)) (= (fsign ,fmt a) 0)))
          (check-refuted (format nil "~A fadd :rne /= :rna [tie-to-even]" tag)
                         `(fadd ,fmt :rne a b) `(fadd ,fmt :rna a b)
                         :fields fs2 :assume no-inf-cancel))))
    ;; Regression: ffma invalid flag is 0 when any operand is qNaN (even -inf * qNaN + -inf)
    (check-proved "f64 ffma(-inf, qNaN, -inf) invalid flag is 0"
                  '(b2i (/= (logand (fflags ffma :f64 :rne #xFFF0000000000000 b #xFFF0000000000000) 1) 0))
                  '(b2i (fsnan-p :f64 b))
                  :fields '((b . 64)) :assume '(fnan-p :f64 b))
    ;; bf16 sqrt(x * x) == |x| in non-overflow/non-underflow normal range, refuted globally
    (check-proved "bf16 sqrt(x*x) == |x| in [2^-32, 2^32]"
                  '(fsqrt :bf16 :rne (fmul :bf16 :rne a a)) '(fabs :bf16 a)
                  :fields '((a . 16)) :assume '(and (>= (bit-field a 7 8) 95) (<= (bit-field a 7 8) 159)))
    (check-refuted "bf16 sqrt(x*x) /= |x| globally [overflow/underflow]"
                   '(fsqrt :bf16 :rne (fmul :bf16 :rne a a)) '(fabs :bf16 a)
                   :fields '((a . 16)) :assume '(not (fnan-p :bf16 a)))

    ;; 5. Exact :f32/:f64 scaling, sign-symmetry, and zero-identity SAT proofs (zero sampling)
    (check-proved "f32 x * 2.0 == x / 0.5 (exact scaleB)"
                  '(fmul :f32 :rne a #x40000000) '(fdiv :f32 :rne a #x3F000000)
                  :fields '((a . 32)) :assume '(not (fnan-p :f32 a)))
    (check-proved "f64 x * 1.0 == x (exact scaleB)"
                  '(fmul :f64 :rne d #x3FF0000000000000) 'd
                  :fields '((d . 64)) :assume '(not (fnan-p :f64 d)))
    (check-proved "f32 (-a) * b == -(a * b) in :rne"
                  '(fmul :f32 :rne (fneg :f32 a) b) '(fneg :f32 (fmul :f32 :rne a b))
                  :fields '((a . 32) (b . 32))
                  :assume '(and (/= (bit-field a 23 8) 255) (/= (bit-field b 23 8) 255)))
    (check-proved "f64 ffma(-a, -b, c) == ffma(a, b, c)"
                  '(ffma :f64 :rne (fneg :f64 a) (fneg :f64 b) c) '(ffma :f64 :rne a b c)
                  :fields '((a . 64) (b . 64) (c . 64))
                  :assume '(and (/= (bit-field a 52 11) 2047) (/= (bit-field b 52 11) 2047) (/= (bit-field c 52 11) 2047)))
    (check-proved "f64 sign(fdiv(1.0, fsqrt(|x|))) == 0"
                  '(fsign :f64 (fdiv :f64 :rne #x3FF0000000000000 (fsqrt :f64 :rne (fabs :f64 d)))) 0
                  :fields '((d . 64)) :assume '(not (fnan-p :f64 d)))
    (check-proved "f64 sign(a * b) == sign(a) xor sign(b)"
                  '(fsign :f64 (fmul :f64 :rne a b)) '(logxor (fsign :f64 a) (fsign :f64 b))
                  :fields '((a . 64) (b . 64))
                  :assume '(and (/= (bit-field a 52 11) 2047) (/= (bit-field b 52 11) 2047)))
    (check-proved "f64 ffma(0.0, finite, 1.0) == 1.0"
                  '(ffma :f64 :rne 0 d #x3FF0000000000000) #x3FF0000000000000
                  :fields '((d . 64)) :assume '(/= (bit-field d 52 11) 2047))

    ;; 5b. Soundness regressions: out-of-range symbolic RM, dynamic/integer RM across all
    ;;     arith ops, fflags fcvt :before/:after, fp-bv-scale subnormal rounding, host
    ;;     fmin/fmax/fminnum/fmaxnum self-identity, :f16/:bf16 directed zero/overflow,
    ;;     expr-trivial-same-p on frem/fdaz/fquiet, host NaN caching, and run-fcvt host NaN.
    (let ((no-zero-inf32 '(and (not (fnan-p :f32 a)) (not (fnan-p :f32 b))
                               (not (and (finf-p :f32 a) (fzero-p :f32 b)))
                               (not (and (fzero-p :f32 a) (finf-p :f32 b)))))
          (no-div-inv32 '(and (not (fnan-p :f32 a)) (not (fnan-p :f32 b))
                              (not (and (fzero-p :f32 a) (fzero-p :f32 b)))
                              (not (and (finf-p :f32 a) (finf-p :f32 b)))))
          (no-add-inv32 '(and (not (fnan-p :f32 a)) (not (fnan-p :f32 b))
                              (not (and (finf-p :f32 a) (finf-p :f32 b)))))
          (no-fma-inv32 '(and (not (fnan-p :f32 a)) (not (fnan-p :f32 b)) (not (fnan-p :f32 c))
                              (not (finf-p :f32 a)) (not (finf-p :f32 b)) (not (finf-p :f32 c)))))
      ;; Out-of-range symbolic RM must NOT truncate to 3 bits (m vs (logand m 7) / (+ m 8) / signed)
      (check-not-proved "f32 fround-int out-of-range symbolic rm m vs (logand m 7)"
                        '(fround-int :f32 m x) '(fround-int :f32 (logand m 7) x)
                        :fields '((x . 32) (m . 4)) :assume '(not (fnan-p :f32 x)))
      (check-not-proved "f32 fround-int out-of-range symbolic rm m vs (+ m 8)"
                        '(fround-int :f32 m x) '(fround-int :f32 (+ m 8) x)
                        :fields '((x . 32) (m . 3)) :assume '(and (<= m 4) (not (fnan-p :f32 x))))
      (check-not-proved "f32 fround-int negative symbolic rm (sext 4 m) vs (logand m 7)"
                        '(fround-int :f32 (sext 4 m) x) '(fround-int :f32 (logand m 7) x)
                        :fields '((x . 32) (m . 4)) :assume '(not (fnan-p :f32 x)))
      (check-not-proved "fcvt out-of-range symbolic rm m vs (logand m 7)"
                        '(fcvt :f32 :f64 m d) '(fcvt :f32 :f64 (logand m 7) d)
                        :fields '((d . 64) (m . 4)) :assume '(not (fnan-p :f64 d)))
      (check-not-proved "fcvt-to-int out-of-range symbolic rm m vs (logand m 7)"
                        '(fcvt-to-int :f32 m x -100 100) '(fcvt-to-int :f32 (logand m 7) x -100 100)
                        :fields '((x . 32) (m . 4)))
      (check-not-proved "int-to-f out-of-range symbolic rm m vs (logand m 7)"
                        '(int-to-f :f32 m n) '(int-to-f :f32 (logand m 7) n)
                        :fields '((n . 32) (m . 4)))
      (check-not-proved "fflags fcvt out-of-range symbolic rm m vs (logand m 7)"
                        '(fflags fcvt :f32 :f64 m d) '(fflags fcvt :f32 :f64 (logand m 7) d)
                        :fields '((d . 64) (m . 4)))
      (check-not-proved "f16 fadd out-of-range symbolic rm m vs (logand m 7)"
                        '(fadd :f16 m a b) '(fadd :f16 (logand m 7) a b)
                        :fields '((a . 16) (b . 16) (m . 4))
                        :assume '(and (not (fnan-p :f16 a)) (not (fnan-p :f16 b))
                                      (not (and (finf-p :f16 a) (finf-p :f16 b)))))
      (check-not-proved "fp-bv-scale out-of-range symbolic rm m vs (logand m 7)"
                        '(fmul :f32 m x #x3F000000) '(fmul :f32 (logand m 7) x #x3F000000)
                        :fields '((x . 32) (m . 4)) :assume '(not (fnan-p :f32 x)))
      (check-not-proved "fp-bv-scale out-of-range symbolic rm m vs (+ m 8)"
                        '(fmul :f32 m x #x3F000000) '(fmul :f32 (+ m 8) x #x3F000000)
                        :fields '((x . 32) (m . 3)) :assume '(and (<= m 4) (not (fnan-p :f32 x))))
      ;; Symbolic RM in prove-host-nan-val must hit cache across identical host calls
      (check-proved "f32 host fround-int symbolic rm NaN cache hit"
                    0 '(logxor (fround-int :f32 rm x) (fround-int :f32 rm x))
                    :fields '((x . 32) (rm . 3)) :assume '(<= rm 4))
      ;; Invalid RM keywords and fcmp-signals predicates must be refused
      (check-not-proved "invalid rm keyword on fadd refused"
                        '(fadd :f32 :bogus a b) '(fadd :f32 :bogus a b)
                        :fields '((a . 32) (b . 32)) :assume no-add-inv32)
      (check-not-proved "invalid rm keyword on int-to-f refused"
                        '(int-to-f :f32 :bogus n) '(int-to-f :f32 :bogus n)
                        :fields '((n . 32)))
      (check-not-proved "invalid pred on fcmp-signals refused"
                        '(fcmp-signals :f32 :bogus a b) '(funord :f32 a b)
                        :fields '((a . 32) (b . 32)))
      ;; Integer and dynamic rounding modes on uninterpreted fmul/fdiv/fadd/fsub/fsqrt/ffma
      (check-not-proved "f32 fmul int rm 0 /= 2"
                        '(fmul :f32 0 a b) '(fmul :f32 2 a b)
                        :fields '((a . 32) (b . 32)) :assume no-zero-inf32)
      (check-not-proved "f32 fdiv int rm 0 /= 2"
                        '(fdiv :f32 0 a b) '(fdiv :f32 2 a b)
                        :fields '((a . 32) (b . 32)) :assume no-div-inv32)
      (check-not-proved "f32 fadd int rm 0 /= 2"
                        '(fadd :f32 0 a b) '(fadd :f32 2 a b)
                        :fields '((a . 32) (b . 32)) :assume no-add-inv32)
      (check-not-proved "f32 fsub int rm 0 /= 2"
                        '(fsub :f32 0 a b) '(fsub :f32 2 a b)
                        :fields '((a . 32) (b . 32)) :assume no-add-inv32)
      (check-not-proved "f32 fsqrt int rm 0 /= 2"
                        '(fsqrt :f32 0 a) '(fsqrt :f32 2 a)
                        :fields '((a . 32)) :assume '(and (not (fnan-p :f32 a)) (= (fsign :f32 a) 0)))
      (check-not-proved "f32 ffma int rm 0 /= 2"
                        '(ffma :f32 0 a b c) '(ffma :f32 2 a b c)
                        :fields '((a . 32) (b . 32) (c . 32)) :assume no-fma-inv32)
      (check-not-proved "f32 fmul dynamic rm m1 /= m2 (5-bit)"
                        '(fmul :f32 m1 a b) '(fmul :f32 m2 a b)
                        :fields '((a . 32) (b . 32) (m1 . 5) (m2 . 5))
                        :assume `(and (<= m1 4) (<= m2 4) ,no-zero-inf32))
      (check-not-proved "f32 fdiv dynamic rm m1 /= m2 (5-bit)"
                        '(fdiv :f32 m1 a b) '(fdiv :f32 m2 a b)
                        :fields '((a . 32) (b . 32) (m1 . 5) (m2 . 5))
                        :assume `(and (<= m1 4) (<= m2 4) ,no-div-inv32))
      (check-not-proved "f32 fadd dynamic rm m1 /= m2 (5-bit)"
                        '(fadd :f32 m1 a b) '(fadd :f32 m2 a b)
                        :fields '((a . 32) (b . 32) (m1 . 5) (m2 . 5))
                        :assume `(and (<= m1 4) (<= m2 4) ,no-add-inv32))
      (check-not-proved "f32 fsub dynamic rm m1 /= m2 (5-bit)"
                        '(fsub :f32 m1 a b) '(fsub :f32 m2 a b)
                        :fields '((a . 32) (b . 32) (m1 . 5) (m2 . 5))
                        :assume `(and (<= m1 4) (<= m2 4) ,no-add-inv32))
      (check-not-proved "f32 fsqrt dynamic rm m1 /= m2 (5-bit)"
                        '(fsqrt :f32 m1 a) '(fsqrt :f32 m2 a)
                        :fields '((a . 32) (m1 . 5) (m2 . 5))
                        :assume '(and (<= m1 4) (<= m2 4) (not (fnan-p :f32 a)) (= (fsign :f32 a) 0)))
      (check-not-proved "f32 ffma dynamic rm m1 /= m2 (5-bit)"
                        '(ffma :f32 m1 a b c) '(ffma :f32 m2 a b c)
                        :fields '((a . 32) (b . 32) (c . 32) (m1 . 5) (m2 . 5))
                        :assume `(and (<= m1 4) (<= m2 4) ,no-fma-inv32))
      (check-not-proved "f32 fmul dynamic rm m1 /= m2 (3-bit)"
                        '(fmul :f32 m1 a b) '(fmul :f32 m2 a b)
                        :fields '((a . 32) (b . 32) (m1 . 3) (m2 . 3))
                        :assume `(and (<= m1 4) (<= m2 4) ,no-zero-inf32))
      (check-not-proved "f32 fdiv dynamic rm m1 /= m2 (3-bit)"
                        '(fdiv :f32 m1 a b) '(fdiv :f32 m2 a b)
                        :fields '((a . 32) (b . 32) (m1 . 3) (m2 . 3))
                        :assume `(and (<= m1 4) (<= m2 4) ,no-div-inv32))
      ;; Dynamic rounding mode commutativity still holds (and does not swap m1 with a)
      (check-proved "f32 fmul dynamic rm commutative"
                    '(fmul :f32 m1 a b) '(fmul :f32 m1 b a)
                    :fields '((a . 32) (b . 32) (m1 . 5))
                    :assume `(and (<= m1 4) ,no-zero-inf32))
      (check-proved "f32 fadd dynamic rm commutative"
                    '(fadd :f32 m1 a b) '(fadd :f32 m1 b a)
                    :fields '((a . 32) (b . 32) (m1 . 5))
                    :assume `(and (<= m1 4) ,no-add-inv32))
      (check-proved "f32 ffma dynamic rm factor commutative"
                    '(ffma :f32 m1 a b c) '(ffma :f32 m1 b a c)
                    :fields '((a . 32) (b . 32) (c . 32) (m1 . 5))
                    :assume `(and (<= m1 4) ,no-fma-inv32))
      ;; fflags fcvt :before vs :after tininess boundary
      (check-refuted "fflags fcvt :f32 :f64 :rne :tiny :before /= :after"
                     '(fflags fcvt :f32 :f64 :rne d :tiny :before)
                     '(fflags fcvt :f32 :f64 :rne d :tiny :after)
                     :fields '((d . 64)) :assume '(not (fnan-p :f64 d)))
      (check-proved "fflags fcvt :f32 :f64 :rne boundary value :before=24, :after=16"
                    '(logior (fflags fcvt :f32 :f64 :rne #x380FFFFFF0000000 :tiny :before)
                             (ash (fflags fcvt :f32 :f64 :rne #x380FFFFFF0000000 :tiny :after) 8))
                    (logior 24 (ash 16 8)) :fields '((d . 8)))
      (check-refuted "fflags fcvt :f16 :f32 :rne :tiny :before /= :after"
                     '(fflags fcvt :f16 :f32 :rne x :tiny :before)
                     '(fflags fcvt :f16 :f32 :rne x :tiny :after)
                     :fields '((x . 32)) :assume '(not (fnan-p :f32 x)))
      ;; fp-bv-scale subnormal rounding
      (check-refuted "f32 fp-bv-scale * 0.5 :rne /= :rtz [subnormal]"
                     '(fmul :f32 :rne a #x3F000000) '(fmul :f32 :rtz a #x3F000000)
                     :fields '((a . 32)) :assume '(not (fnan-p :f32 a)))
      (check-refuted "f32 fp-bv-scale * 0.5 :rup /= :rdn [subnormal]"
                     '(fmul :f32 :rup a #x3F000000) '(fmul :f32 :rdn a #x3F000000)
                     :fields '((a . 32)) :assume '(not (fnan-p :f32 a)))
      (check-proved "f32 fp-bv-scale subnormal tie/directed rounding exact"
                    '(logior (fmul :f32 :rne #x00000003 #x3F000000)
                             (ash (fmul :f32 :rtz #x00000003 #x3F000000) 32)
                             (ash (fmul :f32 :rdn #x80000001 #x3F000000) 64)
                             (ash (fmul :f32 :rne #x80000001 #x3F000000) 96))
                    (logior #x00000002 (ash #x00000001 32) (ash #x80000001 64) (ash #x80000000 96))
                    :fields '((a . 8)))
      (check-proved "f32 fp-bv-scale x / 2.0 == x * 0.5 across all modes 0..4"
                    '(fdiv :f32 rm a #x40000000) '(fmul :f32 rm a #x3F000000)
                    :fields '((a . 32) (rm . 3)) :assume '(and (<= rm 4) (not (fnan-p :f32 a))))
      ;; :f16 / :bf16 directed-mode zero-sign & overflow edge cases
      (dolist (spec '((:f16 #x7BFF #x7C00 #xFBFF #xFC00 #x8000)
                      (:bf16 #x7F7F #x7F80 #xFF7F #xFF80 #x8000)))
        (destructuring-bind (fmt pmax pinf nmax ninf mzero) spec
          (let ((tag (symbol-name fmt)))
            (check-proved (format nil "~A directed cancellation zero sign (:rdn -> -0, :rne -> +0)" tag)
                          `(logior (fadd ,fmt :rdn a (fneg ,fmt a)) (ash (fadd ,fmt :rne a (fneg ,fmt a)) 16))
                          mzero :fields '((a . 16))
                          :assume `(and (not (fnan-p ,fmt a)) (not (finf-p ,fmt a))))
            (check-proved (format nil "~A -0 + +0 sign (:rdn -> -0, :rne -> +0)" tag)
                          `(logior (fadd ,fmt :rdn ,mzero 0) (ash (fadd ,fmt :rne ,mzero 0) 16))
                          mzero :fields '((a . 8)))
            (check-proved (format nil "~A positive overflow directed modes" tag)
                          `(logior (fadd ,fmt :rne ,pmax ,pmax)
                                   (ash (fadd ,fmt :rup ,pmax ,pmax) 16)
                                   (ash (fadd ,fmt :rtz ,pmax ,pmax) 32)
                                   (ash (fadd ,fmt :rdn ,pmax ,pmax) 48))
                          (logior pinf (ash pinf 16) (ash pmax 32) (ash pmax 48))
                          :fields '((a . 8)))
            (check-proved (format nil "~A negative overflow directed modes" tag)
                          `(logior (fadd ,fmt :rne ,nmax ,nmax)
                                   (ash (fadd ,fmt :rdn ,nmax ,nmax) 16)
                                   (ash (fadd ,fmt :rtz ,nmax ,nmax) 32)
                                   (ash (fadd ,fmt :rup ,nmax ,nmax) 48))
                          (logior ninf (ash ninf 16) (ash nmax 32) (ash nmax 48))
                          :fields '((a . 8))))))
      ;; Host fmin/fmax/fminnum/fmaxnum must not assume canonical fdefault-nan bits (self & swapped)
      (dolist (ieee-nan '(nil t))
        (let ((*prove-host-ieee-nan* ieee-nan))
          (dolist (op '(fmin fmax fminnum fmaxnum))
            (check-host-refuted (format nil "f32 host ~A self NaN not canonical (ieee-nan=~S)" op ieee-nan)
                                `(,op :f32 a b) `(,op :f32 a b)
                                :fields '((a . 32) (b . 32)))
            (check-host-refuted (format nil "f32 host ~A swapped NaN not canonical (ieee-nan=~S)" op ieee-nan)
                                `(,op :f32 a b) `(,op :f32 b a)
                                :fields '((a . 32) (b . 32))))
          ;; run-fcvt host NaN handling: must return :refuted, not :unknown
          (check-host-refuted (format nil "fcvt host NaN refuted not unknown (ieee-nan=~S)" ieee-nan)
                              '(fcvt :f32 :f64 :rne d) '(fcvt :f32 :f64 :rne d)
                              :fields '((d . 64)))))
      ;; Host feq/flt/fle on NaN must be unconstrained when *prove-host-ieee-nan* is nil
      (let ((*prove-host-ieee-nan* nil))
        (dolist (op '(feq flt fle))
          (check-host-refuted (format nil "f32 host ~A NaN unconstrained when *prove-host-ieee-nan*=nil" op)
                              `(,op :f32 a b) `(,op :f32 a b)
                              :fields '((a . 32) (b . 32))))
        ;; Self-equality (feq a a) is a NaN test of a's own bits, still proved even when *prove-host-ieee-nan*=nil
        (check-proved "f32 host feq(a, a) proved when *prove-host-ieee-nan*=nil"
                      '(feq :f32 a a) '(feq :f32 a a)
                      :fields '((a . 32))))
      ;; op-match-on binds *prove-host-ieee-nan* from host :fenv (:nan :preserve vs :fast)
      (let* ((tiles (list (list :op "fle" :rkind :bool :params '(x y) :okinds '(:u32 :u32) :body '(fle :f32 x y) :lanes 1)
                          (list :op "flt" :rkind :bool :params '(x y) :okinds '(:u32 :u32) :body '(flt :f32 x y) :lanes 1)
                          (list :op "and" :rkind :bool :params '(p q) :okinds '(:bool :bool) :body '(logand p q) :lanes 1)
                          (list :op "sel" :rkind :u32 :params '(c x y) :okinds '(:bool :u32 :u32) :body '(if (= c 1) x y) :lanes 1)
                          (list :op "f2u" :rkind :u32 :params '(x) :okinds '(:u32)
                                :body '(if (not (and (= (flt :f32 #xBF800000 x) 1) (= (flt :f32 x #x4F800000) 1)))
                                           (undefined-behavior)
                                           (fcvt-to-int :f32 :rtz x 0 4294967295))
                                :lanes 1)))
             (mk-host (lambda (nan-mode)
                        (list :tiles (lambda () tiles)
                              :leaf-p (lambda (e k ls)
                                        (or (and (eq k :u32) (or (member e ls) (and (integerp e) (<= 0 e #xFFFFFFFF))))
                                            (and (eq k :bool) (or (eql e 0) (eql e 1)))))
                              :cost (lambda (op k) (declare (ignore op k)) 1)
                              :operand (lambda (k x) (if (eq k :u32) `(wrap 32 ,x) x))
                              :alternatives (lambda (e k) (declare (ignore k)) (float-alternatives e))
                              :fenv (list :denorm :preserve :nan nan-mode)))))
        (let* ((h-pres (funcall mk-host :preserve))
               (h-fast (funcall mk-host :fast))
               (lam '(lambda (a) (fcvt-to-int :f32 :rtz a 0 4294967295))))
          (multiple-value-bind (c1 p1 st1) (op-match-on lam :u32 '(:u32) h-pres)
            (declare (ignore c1))
            (if (eq st1 :proved)
                (incf passed)
                (progn (incf failed) (format t "FAIL: op-match-on f2u :nan :preserve -> ~S plan=~S~%" st1 p1))))
          (multiple-value-bind (c2 p2 st2) (op-match-on lam :u32 '(:u32) h-fast)
            (declare (ignore c2))
            (if (eq st2 :unmatched)
                (incf passed)
                (progn (incf failed) (format t "FAIL: op-match-on f2u :nan :fast -> ~S plan=~S~%" st2 p2))))))
      ;; expr-trivial-same-p must not short-circuit frem / fdaz / fquiet (or any core/float op)
      (unless (and (not (core::expr-trivial-same-p '(frem :f32 a b) '(frem :f32 a b) #'identity))
                   (not (core::expr-trivial-same-p '(fdaz :ext80 a) '(fdaz :ext80 a) #'identity))
                   (not (core::expr-trivial-same-p '(fquiet :ext80 a) '(fquiet :ext80 a) #'identity)))
        (incf failed)
        (format t "FAIL: expr-trivial-same-p short-circuited float primitive~%"))
      (incf passed)
      (check-not-proved "frem must not short-circuit to :proved"
                        '(frem :f32 a b) '(frem :f32 a b) :fields '((a . 32) (b . 32)))
      (check-not-proved "fdaz :ext80 must not short-circuit to :proved"
                        '(fdaz :ext80 a) '(fdaz :ext80 a) :fields '((a . 80)))
      (check-not-proved "fquiet :ext80 must not short-circuit to :proved"
                        '(fquiet :ext80 a) '(fquiet :ext80 a) :fields '((a . 80))))

    ;; 5e. What the prover holds of a sum, a product and a fused one it does not blast (FP-BV-ARITH-FACTS), in the four modes: each fact holds
    ;; of the values computed, for every pair of the format's edges, and what follows from them is proved
    (dolist (fmt '(:f32 :f64))
      (multiple-value-bind (w we wm) (fp-format-spec fmt)
        (declare (ignore we))
        (let* ((sign (ash 1 (1- w))) (inf (logand (1- sign) (lognot (1- (ash 1 wm))))) (one (ash inf -1))
               (one (logand one (lognot (1- (ash 1 wm)))))
               (mags (list 0 1 2 (1- (ash 1 wm)) (ash 1 wm) (1+ (ash 1 wm)) (ash 3 (1- wm)) one (1+ one) (1- one)
                           (+ one (ash 1 (1- wm))) (- inf (ash 1 wm)) (1- inf) inf (logior inf (ash 1 (1- wm)))))
               (edges (append mags (mapcar (lambda (m) (logior sign m)) mags))))
          (dolist (rm '(:rne :rtz :rup :rdn))
            (dolist (op '(fadd fmul ffma))
              (let ((run (eval `(function (lambda (a b &optional c) (declare (ignorable c)) (,op ,fmt ,rm a b ,@(and (eq op 'ffma) '(c)))))))
                    (broken 0) (n 0) (pairs 0))
                (flet ((look (vs)
                         (incf pairs)
                         (dolist (f (fp-bv-arith-facts op fmt rm (mapcar #'core::fp-bv-const vs) (core::fp-bv-const (apply run vs))))
                           (incf n)
                           (unless (eql f 1) (incf broken)))))
                  (dolist (x edges)
                    (dolist (y edges)
                      (if (eq op 'ffma)
                          (dolist (z (list 0 sign 1 (logior sign one) (1- inf) inf)) (look (list x y z)))
                          (look (list x y))))))
                (if (and (= broken 0) (>= n (* 4 pairs)))
                    (incf passed)
                    (progn (incf failed) (format t "FAIL: ~D of ~D facts of ~A ~A ~A do not hold at the edges~%" broken n op fmt rm)))))
            (let ((fields `((a . ,w) (b . ,w))) (finite `(and (not (fnan-p ,fmt a)) (not (finf-p ,fmt a))))
                  (numbers `(and (not (fnan-p ,fmt a)) (not (fnan-p ,fmt b)))))
              (check-proved (format nil "~A ~A a number less itself is the mode's zero" fmt rm)
                            `(fadd ,fmt ,rm a (fneg ,fmt a)) (if (eq rm :rdn) sign 0) :fields fields :assume finite)
              (check-proved (format nil "~A ~A a sum is zero of zeros or of opposite numbers alone" fmt rm)
                            `(b2i (or (not (fzero-p ,fmt (fadd ,fmt ,rm a b))) (= a (fneg ,fmt b)) (and (fzero-p ,fmt a) (fzero-p ,fmt b))))
                            1 :fields fields :assume numbers)
              (check-proved (format nil "~A ~A a sum of one sign is no less than either" fmt rm)
                            `(b2i (and (>= (logand (fadd ,fmt ,rm a b) ,(1- sign)) (logand a ,(1- sign)))
                                       (>= (logand (fadd ,fmt ,rm a b) ,(1- sign)) (logand b ,(1- sign)))
                                       (= (logand (fadd ,fmt ,rm a b) ,sign) (logand a ,sign))))
                            1 :fields fields :assume `(and ,numbers (= (logand a ,sign) (logand b ,sign))))
              (check-proved (format nil "~A ~A a number times a zero is the zero of both signs" fmt rm)
                            `(fmul ,fmt ,rm a (logand b ,sign)) `(logand (logxor a b) ,sign) :fields fields :assume finite)
              (check-proved (format nil "~A ~A a zero product and a zero are the zero of their sum" fmt rm)
                            `(ffma ,fmt ,rm a 0 (logand b ,sign))
                            (if (eq rm :rdn) `(logand (logior a b) ,sign) `(logand (logand a b) ,sign)) :fields fields :assume finite)
              (check-not-proved (format nil "~A ~A a zero product and a zero, the other sign" fmt rm)
                                `(ffma ,fmt ,rm a 0 (logand b ,sign))
                                (if (eq rm :rdn) `(logand (logand a b) ,sign) `(logand (logior a b) ,sign)) :fields fields :assume finite)
              (check-not-proved (format nil "~A ~A the other zero" fmt rm)
                                `(fadd ,fmt ,rm a (fneg ,fmt a)) (if (eq rm :rdn) 0 sign) :fields fields :assume finite))))))

    ;; 5f. One operation toward zero in two formats (FP-BV-FORMAT-AXIOMS): the single is the double, cut
    (let* ((singles '(0 1 #x7FFFFF #x800000 #x800001 #x1A000000 #x3F800000 #x3F800001 #x3FFFFFFF #x4B800000 #x7F000000 #x7F7FFFFF))
           (singles (append singles (mapcar (lambda (x) (logior x #x80000000)) singles)))
           (wide (eval '(function (lambda (x) (fcvt :f64 :f32 :rtz x))))))
      (loop for (op . arity) in '((fadd . 2) (fsub . 2) (fmul . 2) (fdiv . 2) (fsqrt . 1) (ffma . 3))
            do (let* ((ps (subseq '(a b c) 0 arity)) (broken 0)
                      (s32 (eval `(function (lambda ,ps (,op :f32 :rtz ,@ps))))) (s64 (eval `(function (lambda ,ps (,op :f64 :rtz ,@ps))))))
                 (labels ((each (k xs)
                            (if (= k 0)
                                (let* ((ds (mapcar wide xs))
                                       (entry (lambda (fmt vs r) (list (list op fmt :rtz) (mapcar #'core::fp-bv-const vs) (core::fp-bv-const r)))))
                                  (unless (eql 1 (core::fp-bv-format-axioms (list (funcall entry :f32 xs (apply s32 xs)) (funcall entry :f64 ds (apply s64 ds)))))
                                    (incf broken)))
                                (dolist (x singles) (each (1- k) (cons x xs))))))
                   (each arity nil))
                 (if (= broken 0) (incf passed)
                     (progn (incf failed) (format t "FAIL: ~A toward zero, :f32 against :f64: ~D edges do not hold~%" op broken))))
               (let* ((ps (subseq '(a b c) 0 arity)) (fields (mapcar (lambda (p) (cons p 32)) ps))
                      (finite `(and ,@(mapcan (lambda (p) (list `(not (fnan-p :f32 ,p)) `(not (finf-p :f32 ,p)))) ps)))
                      (assume (case op (fsqrt `(and ,finite (< a #x80000000))) (fdiv `(and ,finite (not (fzero-p :f32 b)))) (t finite)))
                      (cut (lambda (rm rm2) `(fcvt :f32 :f64 ,rm2 (,op :f64 ,rm ,@(mapcar (lambda (p) `(fcvt :f64 :f32 :rtz ,p)) ps))))))
                 (check-proved (format nil "~A toward zero is the double's, cut" op)
                               `(,op :f32 :rtz ,@ps) (funcall cut :rtz :rtz) :fields fields :assume assume)
                 (check-not-proved (format nil "~A toward zero is not the double's, rounded to nearest" op)
                                   `(,op :f32 :rtz ,@ps) (funcall cut :rtz :rne) :fields fields :assume assume)
                 (check-not-proved (format nil "~A toward zero is not the nearest double, cut" op)
                                   `(,op :f32 :rtz ,@ps) (funcall cut :rne :rtz) :fields fields :assume assume))))

    ;; 6. PROVE-PROOF-KIND and PROVE-REPORT formal SAT vs sampled distinction
    (unless (and (eq (prove-proof-kind '(:proved)) :proved)
                 (eq (prove-proof-kind '(:proved :lemma "host float results no NaN")) :proved)
                 (eq (prove-proof-kind '(:proved :sampled t)) :sampled)
                 (eq (prove-proof-kind '(:proved :exact ("TwoSum step"))) :sampled)
                 (eq (prove-proof-kind '(:proved :sampled t :exact ("exact product"))) :sampled)
                 (eq (prove-proof-kind '(:refuted ((a . 1)))) :refuted))
      (incf failed)
      (format t "FAIL: prove-proof-kind mismatch~%"))
    (incf passed)
    ;; a conversion to an integer that is just past its range is inexact too, where both directed results are the
    ;; bound (FEXACT-INEXACT-TEST is not for it); on a constant and over the whole range below 2^31
    (check-proved "fcvt-to-int inexact just past the range"
                  '(b2i (/= (logand (fflags fcvt-to-int :f64 :rtz x -2147483648 2147483647) +fflag-inexact+) 0)) 1
                  :fields '((x . 64)) :assume '(= x #x41DFFFFFFFC00001))
    (check-proved "fcvt-to-int inexact where the integer as a number is another"
                  '(b2i (/= (logand (fflags fcvt-to-int :f64 :rtz x -2147483648 2147483647) +fflag-inexact+) 0))
                  '(b2i (/= (int-to-f :f64 :rne (sext 64 (wrap 64 (fcvt-to-int :f64 :rtz x -2147483648 2147483647)))) x))
                  :fields '((x . 64)) :assume '(and (< (bit-field x 52 11) 1054) (/= x #x8000000000000000)))
    ;; a flag's test in a word made of others is that flag's (FP-FLAG-COMPOSED), or left as it is: a mask of all bits but
    ;; one is no flag. The same in an ordinary case (FP-ORDINARY-FORM), whose tests that a word is 0 may be of any word
    (let ((read 0) (wrong 0) (word '(logior (b2i p) (ash (b2i q) 1))))
      (flet ((same (x y)
               (incf read)
               (dolist (p '(nil t))
                 (dolist (q '(nil t))
                   (let ((s (list (cons 'p p) (cons 'q q) (cons 'w (if p 6 5)) (cons 'a (if q #x3FF0000000000000 0)))))
                     (unless (equal (not (eval (sublis s x))) (not (eval (sublis s y)))) (incf wrong) (format t "FAIL: ~S read as ~S~%" x y)))))))
        (dolist (k '(1 2 3 -1 -2 -3 -5))
          (dolist (op '(/= =))
            (let* ((test `(,op (logand ,word ,k) 0)) (r (core::fp-flag-composed test)))
              (when r (same test r))
              (same `(= (b2i ,test) 1) `(= ,(core::fp-ordinary-form `(b2i ,test) 25 '(3 . 7)) 1)))))
        (dolist (c '((= (logand w 1) 0) (= (logand w 2) 0) (= (logand (logxor w 1) 1) 0)))
          (let ((x `(b2i (if ,c nil (/= a 0)))))
            (same `(= ,x 1) `(= ,(core::fp-ordinary-form x 25 '(3 . 7)) 1)))))
      (format t "a flag's test in a word made of others: ~D read, ~D wrong~%" read wrong)
      (if (= wrong 0) (incf passed) (incf failed)))
    ;; 7. one operation in two rounding modes (FP-BV-MODE-AXIOMS): its facts hold of core's own results, signed zeros,
    ;; overflows and the least numbers among them, and not of a result one unit off
    (let ((modes '(:rne :rna :rtz :rup :rdn)) (seed 20261228) (holds 0) (broken 0) (caught 0) (facts 0) (false 0))
      (labels ((next () (setq seed (mod (+ (* seed 6364136223846793005) 1442695040888963407) (ash 1 64))) (ash seed -7))
               (vec (x w) (core::fp-bv-low (core::fp-bv-const x) w))
               (entry (op fmt mode args w value) (list (list op fmt mode) (mapcar (lambda (a) (vec a w)) args) (vec value w) nil 0 0)))
        (dolist (spec '((:f32 32 23 (0 #x80000000 1 #x80000001 #x007FFFFF #x00800000 #x3F800000 #xBF800000 #x3F800001
                                     #x7F7FFFFF #xFF7FFFFF #x7F800000 #xFF800000 #x7FC00000))
                        (:f64 64 52 (0 #x8000000000000000 1 #x8000000000000001 #x000FFFFFFFFFFFFF #x0010000000000000
                                     #x3FF0000000000000 #xBFF0000000000000 #x3FF0000000000001 #x7FEFFFFFFFFFFFFF
                                     #xFFEFFFFFFFFFFFFF #x7FF0000000000000 #xFFF0000000000000 #x7FF8000000000000))))
          (destructuring-bind (fmt w wm values) spec
            (dolist (op '(fadd fsub fmul fdiv fsqrt ffma))
              (let ((n (case op (fsqrt 1) (ffma 3) (t 2))))
                (dotimes (k 120)
                  (let* ((args (loop for j below n
                                     collect (if (evenp (ash k (- j)))
                                                 (nth (mod (next) (length values)) values)
                                                 ;; near one another in size, so that sums are inexact
                                                 (logior (ash (mod (next) 2) (1- w))
                                                         (ash (+ (if (= w 32) 120 1016) (mod (next) 12)) wm) (mod (next) (ash 1 wm))))))
                         (entries (mapcar (lambda (m) (entry op fmt m args w (eval (list* op fmt m args)))) modes)))
                    (if (eql (fp-bv-mode-axioms entries) 1) (incf holds) (incf broken))
                    ;; and what is said of each result alone (FP-BV-ARITH-FACTS)
                    (loop for e in entries for m in modes
                          do (dolist (f (fp-bv-arith-facts op fmt m (second e) (third e))) (if (eql f 1) (incf facts) (incf false))))
                    ;; the result toward zero two units up: under no other mode's
                    (let ((z (eval (list* op fmt :rtz args))))
                      (when (< 2 (ldb (byte (1- w) 0) z) (ash (1- (ash 1 (- w wm 2))) (1+ wm)))
                        (when (eql (fp-bv-mode-axioms (list (entry op fmt :rtz args w (+ z 2)) (second entries) (first entries))) 0)
                          (incf caught)))))))))))
      (format t "one operation in two rounding modes: ~D sets of results hold, ~D do not; ~D of wrong ones refused~%" holds broken caught)
      (format t "one operation's result alone: ~D facts hold, ~D do not~%" facts false)
      (if (and (= broken 0) (= false 0) (> caught 500)) (incf passed) (incf failed)))
    (check-proved "a number over zero and an infinity over a number are infinite, a number over an infinity is zero"
                  '(if (or (fzero-p :f64 b) (finf-p :f64 a)) (b2i (finf-p :f64 (fdiv :f64 :rtz a b))) (b2i (fzero-p :f64 (fdiv :f64 :rtz a b)))) 1
                  :fields '((a . 64) (b . 64))
                  :assume '(and (not (fnan-p :f64 a)) (not (fnan-p :f64 b)) (or (fzero-p :f64 b) (finf-p :f64 a) (finf-p :f64 b))
                                (not (and (fzero-p :f64 a) (fzero-p :f64 b))) (not (and (finf-p :f64 a) (finf-p :f64 b)))))
    ;; a product and an addend of 24 digits each (FP-BV-ARITH-FACTS): what a sum of theirs leaves is a zero or no less than
    ;; the addend's power of two over 2^48; of 25 digits it may be less than that
    (flet ((left (keep low)
             (let ((r `(ffma :f64 :rtz ,@(mapcar (lambda (p) `(logand ,p ,keep)) '(a b c)))))
               `(b2i (or (fzero-p :f64 ,r) (>= (+ (bit-field ,r 52 11) ,low) (bit-field c 52 11)))))))
      (let ((fields '((a . 64) (b . 64) (c . 64)))
            (numbers `(and ,@(loop for p in '(a b c) collect `(< (bit-field ,p 52 11) 2047)))))
        (check-proved "a fused sum of 24 digits is a zero or a 2^48th of its addend" (left #xFFFFFFFFE0000000 48) 1 :fields fields :assume numbers)
        (check-not-proved "a fused sum of 24 digits, a 2^20th" (left #xFFFFFFFFE0000000 20) 1 :fields fields :assume numbers)
        (check-not-proved "a fused sum of 25 digits, a 2^48th" (left #xFFFFFFFFF0000000 48) 1 :fields fields :assume numbers)))
    ;; what follows from them: a sum that is one number rounded up and down (no NaN, no zero) is that
    ;; number to nearest
    (check-proved "an exact sum in every mode"
                          '(if (= (fadd :f64 :rup a b) (fadd :f64 :rdn a b)) (fadd :f64 :rne a b) 0)
                          '(if (= (fadd :f64 :rup a b) (fadd :f64 :rdn a b)) (fadd :f64 :rup a b) 0)
                          :fields '((a . 64) (b . 64))
                          :assume '(and (/= (logand (fadd :f64 :rup a b) #x7FFFFFFFFFFFFFFF) 0)
                                        (not (fnan-p :f64 (fadd :f64 :rup a b)))))
    (prove-report "floatprove summary"
                  (list (list "sat-op" '(:proved) 0)
                        (list "sampled-op" '(:proved :exact ("exact product")) 0)))

    (format t "isel_floatprove: ~D passed, ~D failed~%" passed failed)
    (unless (= failed 0) (error "isel_floatprove failed (~D failures)" failed))))
