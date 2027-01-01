;;;; bfp128.lisp - binary floating point in the three BFP formats, for the BFP and the vector instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; From [ZPOP] chapter 24 (figures 24-3 to 24-4 and each instruction's
;;;; results figure) and chapter 9 ("Floating-Point Overview": the formats,
;;;; rounding, tininess before rounding). A format is its M code: 2 short, 3
;;;; long, 4 extended. Short and long operations are core's IEEE primitives;
;;;; core has no format with a 113-bit significand, so the extended ones are
;;;; written here on exact 256-bit integers, rounded once by BFP-ROUND.
;;;;
;;;; A function gives a word: the result in bits 0-127 and above it the
;;;; exceptions, as core's FFLAGS has them (invalid 1, division by zero 2,
;;;; overflow 4, underflow 8, inexact 16), and 32 for a tiny result, which is
;;;; what an enabled underflow trap looks at (a tiny exact result traps and
;;;; sets no flag, 9-24). Rounding modes are core's codes, and 5 for "round to
;;;; prepare for shorter precision": truncate, and make the last place odd
;;;; when anything was lost.
;;;;
;;;; The BFP instructions (bfp.lisp) complete a trapped overflow, underflow or
;;;; inexact result, the vector ones do not. They add to the mode 8 for an
;;;; enabled overflow trap and 16 for an enabled underflow trap, whose result
;;;; is rounded with an exponent without bounds and scaled (9-21 to 9-24), and
;;;; 32 for the inexact trap; the word then has a 64 above its flags for a
;;;; magnitude that the rounding incremented. Core gives neither, so with any
;;;; of the three the extended functions do the short and long formats too.

(in-package :isa.s390)

(defmacro bfp-word (value flags) `(logior (wrap 256 (ash (wrap 256 ,flags) 128)) (wrap 128 ,value)))
(defmacro bfp-flags (word) `(bit-field ,word 128 6))
(defmacro bfp-moved (word) "1 for an incremented result" `(bit-at ,word 134))

;;; ---- The formats --------------------------------------------------------------

(defmacro bfp-by (fmt short long extended) "a constant of the format" `(case ,fmt (2 ,short) (3 ,long) (t ,extended)))
(defmacro bfp-sign-pos (fmt) `(bfp-by ,fmt 31 63 127))
(defmacro bfp-frac-bits (fmt) `(bfp-by ,fmt 23 52 112))
(defmacro bfp-inf (fmt) `(bfp-by ,fmt #x7F800000 #x7FF0000000000000 #x7FFF0000000000000000000000000000))
(defmacro bfp-qbit (fmt) "the bit that makes a NaN quiet" `(bfp-by ,fmt ,(ash 1 22) ,(ash 1 51) ,(ash 1 111)))
(defmacro bfp-min-unit (fmt) "the exponent of the last place of the smallest numbers" `(bfp-by ,fmt -149 -1074 -16494))

(defmacro def-bfp (name (&rest args) type doc &body body)
  "NAME, a function of a format and operands of 128 bits (ARGS after FMT; one named RM is a rounding mode)"
  `(defun ,name (fmt ,@args)
     ,doc
     (declare (type (unsigned-byte 4) fmt)
              ,@(loop for a in args
                      collect (if (string= (symbol-name a) "RM") `(type (unsigned-byte 3) ,a) `(type (unsigned-byte 128) ,a)))
              (ignorable fmt))
     (the ,type (progn ,@body))))

(def-bfp bfp-sign (a) (unsigned-byte 1) "the sign" (b2i (/= 0 (logand a (ash 1 (bfp-sign-pos fmt))))))
(def-bfp bfp-mag (a) (unsigned-byte 128) "A without its sign"
  (logand a (bfp-by fmt #x7FFFFFFF #x7FFFFFFFFFFFFFFF #x7FFFFFFFFFFFFFFFFFFFFFFFFFFFFFFF)))
(def-bfp bfp-nan (a) (unsigned-byte 1) "1 for a NaN" (b2i (> (bfp-mag fmt a) (bfp-inf fmt))))
(def-bfp bfp-snan (a) (unsigned-byte 1) "1 for a signalling NaN"
  (b2i (and (= (bfp-nan fmt a) 1) (= (logand a (bfp-qbit fmt)) 0))))
(def-bfp bfp-quiet (a) (unsigned-byte 128) "the NaN A made quiet (the manual's a*)" (logior a (bfp-qbit fmt)))
(def-bfp bfp-signed (sign mag) (unsigned-byte 128) "MAG with the sign SIGN"
  (if (= sign 0) mag (logior mag (ash 1 (bfp-sign-pos fmt)))))
(def-bfp bfp-expf (a) (unsigned-byte 15) "the biased exponent field"
  (wrap 15 (ash (bfp-mag fmt a) (- (bfp-frac-bits fmt)))))
(def-bfp bfp-sig (a) (unsigned-byte 128) "the significand of the finite A, an integer"
  (let ((f (logand a (- (ash 1 (bfp-frac-bits fmt)) 1))))
    (declare (type (unsigned-byte 128) f))
    (if (= (bfp-expf fmt a) 0) f (logior f (ash 1 (bfp-frac-bits fmt))))))
(def-bfp bfp-unit (a) (signed-byte 32) "the exponent of the last place of the finite A"
  (+ (max (bfp-expf fmt a) 1) (- (bfp-min-unit fmt) 1)))

(defmacro bfp-invalid (fmt) "the default quiet NaN with the invalid-operation exception"
  `(bfp-word (logior (bfp-inf ,fmt) (bfp-qbit ,fmt)) 1))

;;; ---- One rounding -----------------------------------------------------------------

(defun bfp-increment (rm sign odd half rest)
  "1 when a magnitude truncated to an integer, its last place ODD, moves up by one: HALF its first bit lost, REST
   whether any other was (figure 24-4). PERFORM FLOATING-POINT OPERATION alone has two more modes than the core's: 6
   away from zero, 7 to the nearest with ties toward zero"
  (declare (type (unsigned-byte 3) rm) (type (unsigned-byte 1) sign odd half rest))
  (case rm
    (0 (logand half (logior rest odd)))
    (1 half)
    (3 (logand (logior half rest) (- 1 sign)))
    (4 (logand (logior half rest) sign))
    (5 (logand (logior half rest) (- 1 odd)))
    (6 (logior half rest))
    (7 (logand half rest))
    (t 0)))

(defun bfp-shift (rm sign sig k sticky)
  "bits 1 up: SIG / 2^K (K > 0) rounded to an integer; bit 0: inexact. STICKY: SIG had bits lost below it"
  (declare (type (unsigned-byte 3) rm) (type (unsigned-byte 1) sign sticky) (type (unsigned-byte 256) sig)
           (type (signed-byte 32) k))
  (let* ((m (if (> k 255) 0 (ash sig (- k))))
         (half (if (> k 256) 0 (b2i (/= 0 (logand (ash sig (- (- k 1))) 1)))))
         (below (if (> k 256) sig (logand sig (- (wrap 256 (ash 1 (- k 1))) 1))))
         (rest (logior sticky (b2i (/= below 0)))))
    (declare (type (unsigned-byte 256) m below) (type (unsigned-byte 1) half rest))
    (wrap 256 (logior (ash (wrap 255 (+ m (bfp-increment rm sign (wrap 1 m) half rest))) 1) (logior half rest)))))

(defmacro bfp-went-up (sig k m)
  "1 when BFP-SHIFT's integer M of SIG / 2^K is one more than the truncated one: the last places differ"
  `(if (<= ,k 0) 0 (logxor (wrap 1 ,m) (if (> ,k 255) 0 (wrap 1 (ash ,sig (- ,k)))))))

(defun bfp-scaled (fmt holder down)
  "the exponent by which a trapped result is scaled: the format's own, or for LOAD ROUNDED the source's (9-22)"
  (declare (type (unsigned-byte 4) fmt holder) (type (unsigned-byte 1) down))
  (let ((n (cond ((= fmt holder) (bfp-by fmt 192 1536 24576)) ((= holder 3) 512) (t 8192))))
    (declare (type (signed-byte 32) n))
    (if (= down 1) (- n) n)))

(defun bfp-round-to (fmt holder rm sign exp sig sticky)
  "the word of (-1)^SIGN SIG 2^EXP in the format. SIG is not zero; with STICKY one the value is a little greater,
   and SIG then has at least two bits more than the format. HOLDER is the format of a trapped overflow's or underflow's
   scaled number"
  (declare (type (unsigned-byte 4) fmt holder) (type (unsigned-byte 6) rm) (type (unsigned-byte 1) sign sticky)
           (type (signed-byte 32) exp) (type (unsigned-byte 256) sig))
  (let* ((mode (wrap 3 rm))
         (top (- (+ exp (integer-length sig)) 1))        ; the exponent of the leading bit
         (fb (bfp-frac-bits fmt)) (qmin (bfp-min-unit fmt)) (tiny (b2i (< (- top fb) qmin)))
         (below (logand tiny (bit-at rm 4)))             ; an underflow that traps
         (q (if (= below 1) (- top fb) (max (- top fb) qmin))) (k (- q exp))
         (s (if (<= k 0) (wrap 256 (ash sig (- 1 k))) (bfp-shift mode sign sig k sticky)))
         (inexact (wrap 1 s)) (m (wrap 128 (ash s -1))) (up (bfp-went-up sig k m))
         ;; the exponent field is one more than the units above the smallest; the significand's leading bit adds the one
         (bits (if (= below 1) 0 (wrap 160 (+ (wrap 160 (ash (- q qmin) fb)) m))))
         (over (b2i (>= bits (bfp-inf fmt))))
         (flags (logior (ash inexact 4) (ash (logand tiny inexact) 3) (ash tiny 5) (ash up 6))))
    (declare (type (unsigned-byte 3) mode)
             (type (signed-byte 32) top qmin q k) (type (unsigned-byte 7) fb) (type (unsigned-byte 1) tiny below inexact up over)
             (type (unsigned-byte 256) s) (type (unsigned-byte 128) m) (type (unsigned-byte 160) bits)
             (type (unsigned-byte 7) flags))
    (cond ((or (= below 1) (and (= over 1) (= (bit-at rm 3) 1)))
           (let* ((wider (- (bfp-frac-bits holder) fb))
                  (e (- (+ q (bfp-scaled fmt holder over)) wider (bfp-min-unit holder))))
             (declare (type (signed-byte 32) wider e))
             (bfp-word (bfp-signed holder sign (wrap 128 (+ (wrap 128 (ash e (bfp-frac-bits holder))) (wrap 128 (ash m wider)))))
                       (logior flags (ash over 2)))))
          ((= over 1)
           (if (or (= mode 2) (= mode 5) (and (= mode 3) (= sign 1)) (and (= mode 4) (= sign 0)))
               (bfp-word (bfp-signed fmt sign (- (bfp-inf fmt) 1)) 20)
               (bfp-word (bfp-signed fmt sign (bfp-inf fmt)) 84)))
          (t (bfp-word (bfp-signed fmt sign (wrap 128 bits)) flags)))))
(defmacro bfp-round (fmt rm sign exp sig sticky)
  (if (symbolp fmt)
      `(bfp-round-to ,fmt ,fmt ,rm ,sign ,exp ,sig ,sticky)
      `(let ((f ,fmt)) (declare (type (unsigned-byte 4) f)) (bfp-round-to f f ,rm ,sign ,exp ,sig ,sticky))))

(defun bfp-sum (fmt rm sa ea ma sb eb mb)
  "the word of the sum of two exact values (-1)^S M 2^E, each M less than 2^226. An exact zero of two signs is +0, or
   -0 when rounding down. The greater is moved up to bit 253; what the other then has below bit 0 is kept as an odd
   last bit, far below the rounding"
  (declare (type (unsigned-byte 4) fmt) (type (unsigned-byte 6) rm) (type (unsigned-byte 1) sa sb)
           (type (signed-byte 32) ea eb) (type (unsigned-byte 256) ma mb))
  (cond ((and (= ma 0) (= mb 0)) (bfp-word (bfp-signed fmt (if (= sa sb) sa (b2i (= (wrap 3 rm) 4))) 0) 0))
        ((= ma 0) (bfp-round fmt rm sb eb mb 0))
        ((= mb 0) (bfp-round fmt rm sa ea ma 0))
        (t (let* ((ta (+ ea (integer-length ma))) (tb (+ eb (integer-length mb))) (swap (b2i (< ta tb)))
                  (sx (if (= swap 1) sb sa)) (ex (if (= swap 1) eb ea)) (mx (if (= swap 1) mb ma))
                  (sy (if (= swap 1) sa sb)) (ey (if (= swap 1) ea eb)) (my (if (= swap 1) ma mb))
                  (up (- 254 (integer-length mx))) (u (- ex up)) (x (wrap 256 (ash mx up))) (d (- u ey))
                  (y (cond ((<= d 0) (wrap 256 (ash my (- d))))
                           ((> d 255) 1)
                           (t (logior (ash my (- d)) (b2i (/= 0 (logand my (- (wrap 256 (ash 1 d)) 1)))))))))
             (declare (type (signed-byte 32) ta tb ex ey up u d) (type (unsigned-byte 1) swap sx sy)
                      (type (unsigned-byte 256) mx my x y))
             (cond ((= sx sy) (bfp-round fmt rm sx u (wrap 256 (+ x y)) 0))
                   ((= x y) (bfp-word (bfp-signed fmt (b2i (= (wrap 3 rm) 4)) 0) 0))
                   ((> x y) (bfp-round fmt rm sx u (- x y) 0))
                   (t (bfp-round fmt rm sy u (- y x) 0)))))))

;;; ---- The operations on extended operands ----------------------------------------------

;; No operand is a NaN. The result is of the format TO: a short or a long operand is an extended number too, and one
;; rounding of the exact result of such operands is the shorter format's own operation

(defmacro x-inf (a) `(b2i (= (bfp-mag 4 ,a) (bfp-inf 4))))
(defmacro x-zero (a) `(b2i (= (bfp-mag 4 ,a) 0)))
(defmacro x-infinity (sign) `(bfp-signed to ,sign (bfp-inf to)))

(defun bfp128-add (to rm a b)
  (declare (type (unsigned-byte 4) to) (type (unsigned-byte 6) rm) (type (unsigned-byte 128) a b))
  (cond ((= (x-inf a) 1) (if (and (= (x-inf b) 1) (/= a b)) (bfp-invalid to) (bfp-word (x-infinity (bfp-sign 4 a)) 0)))
        ((= (x-inf b) 1) (bfp-word (x-infinity (bfp-sign 4 b)) 0))
        (t (bfp-sum to rm (bfp-sign 4 a) (bfp-unit 4 a) (bfp-sig 4 a) (bfp-sign 4 b) (bfp-unit 4 b) (bfp-sig 4 b)))))

(defun bfp128-fma (to rm a b c product)
  "A B + C, or with PRODUCT one A B alone"
  (declare (type (unsigned-byte 4) to) (type (unsigned-byte 6) rm) (type (unsigned-byte 128) a b c) (type (unsigned-byte 1) product))
  (let ((s (logxor (bfp-sign 4 a) (bfp-sign 4 b))) (e (+ (bfp-unit 4 a) (bfp-unit 4 b)))
        (m (wrap 256 (* (bfp-sig 4 a) (bfp-sig 4 b)))))
    (declare (type (unsigned-byte 1) s) (type (signed-byte 32) e) (type (unsigned-byte 256) m))
    (cond ((or (and (= (x-inf a) 1) (= (x-zero b) 1)) (and (= (x-zero a) 1) (= (x-inf b) 1))) (bfp-invalid to))
          ((or (= (x-inf a) 1) (= (x-inf b) 1))
           (if (and (= product 0) (= (x-inf c) 1) (/= (bfp-sign 4 c) s)) (bfp-invalid to) (bfp-word (x-infinity s) 0)))
          ((= product 1) (if (= m 0) (bfp-word (bfp-signed to s 0) 0) (bfp-round to rm s e m 0)))
          ((= (x-inf c) 1) (bfp-word (x-infinity (bfp-sign 4 c)) 0))
          (t (bfp-sum to rm s e m (bfp-sign 4 c) (bfp-unit 4 c) (bfp-sig 4 c))))))

(defun bfp128-div (to rm a b)
  (declare (type (unsigned-byte 4) to) (type (unsigned-byte 6) rm) (type (unsigned-byte 128) a b))
  (let ((s (logxor (bfp-sign 4 a) (bfp-sign 4 b))))
    (declare (type (unsigned-byte 1) s))
    (cond ((= (x-inf a) 1) (if (= (x-inf b) 1) (bfp-invalid to) (bfp-word (x-infinity s) 0)))
          ((= (x-inf b) 1) (bfp-word (bfp-signed to s 0) 0))
          ((= (x-zero b) 1) (if (= (x-zero a) 1) (bfp-invalid to) (bfp-word (x-infinity s) 2)))
          ((= (x-zero a) 1) (bfp-word (bfp-signed to s 0) 0))
          (t (let* ((ua (- 253 (integer-length (bfp-sig 4 a)))) (ub (- 113 (integer-length (bfp-sig 4 b))))
                    (n (wrap 256 (ash (bfp-sig 4 a) ua))) (d (wrap 256 (ash (bfp-sig 4 b) ub)))
                    (q (floor n d)))       ; 140 or 141 bits
               (declare (type (signed-byte 32) ua ub) (type (unsigned-byte 256) n d q))
               (bfp-round to rm s (- (- (bfp-unit 4 a) ua) (- (bfp-unit 4 b) ub)) q
                          (b2i (/= n (wrap 256 (* q d))))))))))

(defun bfp128-sqrt (to rm a)
  (declare (type (unsigned-byte 4) to) (type (unsigned-byte 6) rm) (type (unsigned-byte 128) a))
  (cond ((= (x-zero a) 1) (bfp-word (bfp-signed to (bfp-sign 4 a) 0) 0))
        ((= (bfp-sign 4 a) 1) (bfp-invalid to))
        ((= (x-inf a) 1) (bfp-word (x-infinity 0) 0))
        (t (let* ((up (- 252 (integer-length (bfp-sig 4 a)))) (e0 (- (bfp-unit 4 a) up))
                  (odd (logand e0 1)) (n (wrap 256 (ash (bfp-sig 4 a) (+ up odd)))) (e (- e0 odd)) (root 0))
             (declare (type (signed-byte 32) up e0 e) (type (unsigned-byte 1) odd) (type (unsigned-byte 256) n)
                      (type (unsigned-byte 128) root))
             ;; the integer square root, a bit at a time: 126 or 127 bits
             (dotimes (k 127)
               (let ((try (logior root (ash 1 (- 126 k)))))
                 (declare (type (unsigned-byte 128) try))
                 (when (<= (wrap 256 (* try try)) n) (setq root try))))
             (bfp-round to rm 0 (ash e -1) root (b2i (/= n (wrap 256 (* root root)))))))))

;;; ---- Conversions between the formats and to an integral value ---------------------------

(defun bfp-lengthen (fmt a)
  "the element A of the format in the next longer one: exact (a NaN's fraction is extended on the right)"
  (declare (type (unsigned-byte 4) fmt) (type (unsigned-byte 128) a))
  (cond ((= fmt 2)
         (if (= (bfp-nan 2 a) 1)
             (bfp-word (logior (ash (bfp-sign 2 a) 63) (bfp-inf 3) (bfp-qbit 3) (ash (logand a #x7FFFFF) 29)) (bfp-snan 2 a))
             (bfp-word (fcvt :f64 :f32 0 (wrap 32 a)) 0)))
        ((= (bfp-nan 3 a) 1)
         (bfp-word (logior (ash (bfp-sign 3 a) 127) (bfp-inf 4) (bfp-qbit 4) (ash (logand a #xFFFFFFFFFFFFF) 60))
                   (bfp-snan 3 a)))
        ((= (bfp-mag 3 a) (bfp-inf 3)) (bfp-word (bfp-signed 4 (bfp-sign 3 a) (bfp-inf 4)) 0))
        ((= (bfp-mag 3 a) 0) (bfp-word (bfp-signed 4 (bfp-sign 3 a) 0) 0))
        (t (bfp-round 4 0 (bfp-sign 3 a) (bfp-unit 3 a) (bfp-sig 3 a) 0))))

;; a core primitive's word: OP of the format KEY (W bits wide) on ARGS in the mode RM
(defmacro bfp-core (w key rm op &rest args)
  `(let* ((m3 (wrap 3 ,rm)) (mode (if (= m3 5) 2 m3)) (r (wrap ,w (,op ,@args))) (fl (fflags ,op ,@args :tiny :before)))
     (declare (type (unsigned-byte 3) m3 mode) (type (unsigned-byte ,w) r) (type (unsigned-byte 5) fl))
     ;; mode 5 is the truncated result with its last place odd; a truncated overflow is the greatest number, odd too
     (when (and (= m3 5) (= (bit-at fl 4) 1)) (setq r (logior r 1)))
     (bfp-word r (logior fl (if (or (= (bit-at fl 3) 1) (fsubnormal-p ,key r)) 32 0)))))

(defun bfp-narrow (to fmt rm a)
  "the number A of the format rounded to a shorter one, TO; a NaN keeps the leftmost part of its fraction"
  (declare (type (unsigned-byte 4) to fmt) (type (unsigned-byte 6) rm) (type (unsigned-byte 128) a))
  (let ((s (bfp-sign fmt a)) (m (bfp-mag fmt a)))
    (declare (type (unsigned-byte 1) s) (type (unsigned-byte 128) m))
    (cond ((= (bfp-nan fmt a) 1)
           (bfp-word (bfp-signed to s (logior (bfp-inf to) (bfp-qbit to)
                                              (ash (- m (bfp-inf fmt)) (- (bfp-frac-bits to) (bfp-frac-bits fmt)))))
                     (bfp-snan fmt a)))
          ((= m (bfp-inf fmt)) (bfp-word (bfp-signed to s (bfp-inf to)) 0))
          ((= m 0) (bfp-word (bfp-signed to s 0) 0))
          (t (bfp-round-to to fmt rm s (bfp-unit fmt a) (bfp-sig fmt a) 0)))))

(defun bfp-shorten (fmt rm a)
  "the element A of the format rounded to the next shorter one"
  (declare (type (unsigned-byte 4) fmt) (type (unsigned-byte 6) rm) (type (unsigned-byte 128) a))
  (if (and (= fmt 3) (< rm 8) (= (bfp-nan 3 a) 0))
      (let ((x (wrap 64 a))) (declare (type (unsigned-byte 64) x)) (bfp-core 32 :f32 rm fcvt :f32 :f64 mode x))
      (bfp-narrow (wrap 4 (- fmt 1)) fmt rm a)))

(defun bfp-integral (fmt rm a)
  "A rounded to an integral value of its format"
  (declare (type (unsigned-byte 4) fmt) (type (unsigned-byte 6) rm) (type (unsigned-byte 128) a))
  (cond ((= (bfp-nan fmt a) 1) (bfp-word (bfp-quiet fmt a) (bfp-snan fmt a)))
        ((and (= fmt 2) (< rm 5))
         (let ((x (wrap 32 a)))
           (declare (type (unsigned-byte 32) x))
           (bfp-word (fround-int :f32 rm x) (fflags fround-int :f32 rm x))))
        ((and (= fmt 3) (< rm 5))
         (let ((x (wrap 64 a)))
           (declare (type (unsigned-byte 64) x))
           (bfp-word (fround-int :f64 rm x) (fflags fround-int :f64 rm x))))
        ((or (= (bfp-mag fmt a) 0) (= (bfp-mag fmt a) (bfp-inf fmt)) (>= (bfp-unit fmt a) 0)) (bfp-word a 0))
        (t (let* ((sign (bfp-sign fmt a)) (k (- (bfp-unit fmt a))) (s (bfp-shift (wrap 3 rm) sign (bfp-sig fmt a) k 0))
                  (up (bfp-went-up (bfp-sig fmt a) k (ash s -1))))
             (declare (type (unsigned-byte 1) sign up) (type (signed-byte 32) k) (type (unsigned-byte 256) s))
             (bfp-word (if (< s 2) (bfp-signed fmt sign 0) (wrap 128 (bfp-round fmt 0 sign 0 (ash s -1) 0)))
                       (logior (ash (wrap 1 s) 4) (ash up 6)))))))

;;; ---- Arithmetic of any format, with the manual's choice of a NaN ----------------------------

(defun bfp-pick-nan (fmt a b)
  "the word for operands A and B of which one at least is a NaN: a signalling one, the first before the second, made
   quiet, with invalid; else the first quiet one; zero when neither is a NaN"
  (declare (type (unsigned-byte 4) fmt) (type (unsigned-byte 128) a b))
  (cond ((= (bfp-snan fmt a) 1) (bfp-word (bfp-quiet fmt a) 1))
        ((= (bfp-snan fmt b) 1) (bfp-word (bfp-quiet fmt b) 1))
        ((= (bfp-nan fmt a) 1) (bfp-word a 0))
        ((= (bfp-nan fmt b) 1) (bfp-word b 0))
        (t 0)))

(defun bfp-wide (fmt a)
  "the number A of the format, not a NaN, as an extended one"
  (declare (type (unsigned-byte 4) fmt) (type (unsigned-byte 128) a))
  (case fmt (4 a) (3 (wrap 128 (bfp-lengthen 3 a))) (t (wrap 128 (bfp-lengthen 3 (wrap 128 (bfp-lengthen 2 a)))))))

(defmacro def-bfp-arith (name args op extended)
  "NAME of FMT, RM and ARGS: the NaN, else core's OP of short or long, or EXTENDED on the operands as extended ones"
  `(defun ,name (fmt rm ,@args)
     (declare (type (unsigned-byte 4) fmt) (type (unsigned-byte 6) rm) (type (unsigned-byte 128) ,@args))
     (let ((nan ,(if (= (length args) 1) `(bfp-pick-nan fmt ,(first args) 0) `(bfp-pick-nan fmt ,@args))))
       (declare (type (unsigned-byte 256) nan))
       (cond ((/= nan 0) nan)
             ,@(loop for (code w key) in '((2 32 :f32) (3 64 :f64))
                     collect `((and (= fmt ,code) (< rm 8))
                               (let ,(loop for a in args collect `(,a (wrap ,w ,a)))
                                 (declare (type (unsigned-byte ,w) ,@args))
                                 (bfp-core ,w ,key rm ,op ,key mode ,@args))))
             (t (let ,(loop for a in args collect `(,a (bfp-wide fmt ,a)))
                  (declare (type (unsigned-byte 128) ,@args))
                  ,extended))))))
(def-bfp-arith bfp-add (a b) fadd (bfp128-add fmt rm a b))
(def-bfp-arith bfp-mul (a b) fmul (bfp128-fma fmt rm a b 0 1))
(def-bfp-arith bfp-div (a b) fdiv (bfp128-div fmt rm a b))
(def-bfp-arith bfp-sqrt (a) fsqrt (bfp128-sqrt fmt rm a))

(defun bfp-fma (fmt rm a b c)
  "A B + C with one rounding (figure 24-34): the first two operands' NaN, then the fourth's signalling one, the
   product's; an infinity times zero is invalid before a quiet NaN of the fourth"
  (declare (type (unsigned-byte 4) fmt) (type (unsigned-byte 6) rm) (type (unsigned-byte 128) a b c))
  (let ((p (bfp-pick-nan fmt a b)) (ma (bfp-mag fmt a)) (mb (bfp-mag fmt b)))
    (declare (type (unsigned-byte 256) p) (type (unsigned-byte 128) ma mb))
    (cond ((/= (bfp-flags p) 0) p)
          ((/= p 0) (if (= (bfp-snan fmt c) 1) (bfp-word (bfp-quiet fmt c) 1) p))
          ((or (and (= ma 0) (= mb (bfp-inf fmt))) (and (= mb 0) (= ma (bfp-inf fmt)))) (bfp-invalid fmt))
          ((= (bfp-nan fmt c) 1) (bfp-pick-nan fmt c c))
          ((and (= fmt 2) (< rm 8)) (let ((a (wrap 32 a)) (b (wrap 32 b)) (c (wrap 32 c)))
                       (declare (type (unsigned-byte 32) a b c))
                       (bfp-core 32 :f32 rm ffma :f32 mode a b c)))
          ((and (= fmt 3) (< rm 8)) (let ((a (wrap 64 a)) (b (wrap 64 b)) (c (wrap 64 c)))
                       (declare (type (unsigned-byte 64) a b c))
                       (bfp-core 64 :f64 rm ffma :f64 mode a b c)))
          (t (bfp128-fma fmt rm (bfp-wide fmt a) (bfp-wide fmt b) (bfp-wide fmt c) 0)))))

(defun bfp-order (fmt a b)
  "A against B: 0 equal, 1 low, 2 high, 3 unordered. Zeros of both signs are equal"
  (declare (type (unsigned-byte 4) fmt) (type (unsigned-byte 128) a b))
  (cond ((or (= (bfp-nan fmt a) 1) (= (bfp-nan fmt b) 1)) 3)
        ((= fmt 2) (cond ((= (flt :f32 (wrap 32 a) (wrap 32 b)) 1) 1) ((= (feq :f32 (wrap 32 a) (wrap 32 b)) 1) 0) (t 2)))
        ((= fmt 3) (cond ((= (flt :f64 (wrap 64 a) (wrap 64 b)) 1) 1) ((= (feq :f64 (wrap 64 a) (wrap 64 b)) 1) 0) (t 2)))
        ((and (= (x-zero a) 1) (= (x-zero b) 1)) 0)
        ((= a b) 0)
        ((/= (bfp-sign 4 a) (bfp-sign 4 b)) (if (= (bfp-sign 4 a) 1) 1 2))
        ((= (b2i (< a b)) (bfp-sign 4 a)) 2)
        (t 1)))
