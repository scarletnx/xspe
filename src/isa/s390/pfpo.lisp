;;;; pfpo.lisp - PERFORM FLOATING-POINT OPERATION: correctly rounded conversion between the three radices.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [ZPOP] 9-35 to 9-46. A source is SIG x 2^EXP or, decimal, SIG x 10^EXP. A change between two and ten is exact: the
;;;; whole integer, of up to 20,800 bits, is made and its first 116 bits or more kept, with a sticky bit for the rest.
;;;; Then the target's own rounding does the work once (bfp-round-to, dfp-round-to, and a hexadecimal one here). A
;;;; trapped overflow or underflow gives a number from one to the radix and its exponent, the return code.

(in-package :isa.s390)

(defun big-scale (sig ten two)
  "SIG 10^TEN 2^TWO as an integer below 2^255, shifted left by one, and in bit 0 whether something was lost"
  (declare (type u128 sig) (type s32 ten two))
  (let ((w (make-array 720 :element-type '(unsigned-byte 32) :initial-element 0)) (lost 0) (r 0))
    (declare (type u1 lost) (type (unsigned-byte 256) r))
    (dotimes (i 4) (setf (aref w i) (wrap 32 (ash sig (* -32 i)))))
    ;; up: nine digits at a time, then the shift
    (let ((k ten) (n 4))
      (declare (type s32 k n))
      (loop while (> k 0) do
        (let ((p (wrap 32 (s390-pow10 (min k 9)))) (carry 0))
          (declare (type u64 carry))
          (dotimes (i n)
            (setq carry (wrap 64 (+ (* (aref w i) p) carry)))
            (setf (aref w i) (wrap 32 carry))
            (setq carry (ash carry -32)))
          (when (/= carry 0) (setf (aref w n) (wrap 32 carry)) (setq n (+ n 1)))
          (setq k (- k 9)))))
    (when (> two 0)
      (let ((ws (ash two -5)) (bs (logand two 31)))
        (dotimes (j 720)
          (let* ((i (- 719 j)) (from (- i ws)) (hi (if (>= from 0) (aref w from) 0)) (lo (if (>= from 1) (aref w (- from 1)) 0)))
            (declare (type s32 i from) (type u64 hi lo))
            (setf (aref w i) (wrap 32 (ash (logior (ash hi 32) lo) (- bs 32))))))))
    ;; down: the quotient of quotients is the quotient of the product, and any remainder means that it is not exact
    (let ((k (- ten)))
      (declare (type s32 k))
      (loop while (> k 0) do
        (let ((p (wrap 32 (s390-pow10 (min k 9)))) (rest 0))
          (declare (type u64 rest))
          (dotimes (j 720)
            (let* ((i (- 719 j)) (x (logior (ash rest 32) (aref w i))))
              (declare (type s32 i) (type u64 x))
              (setf (aref w i) (wrap 32 (floor x p)))
              (setq rest (rem x p))))
          (when (/= rest 0) (setq lost 1))
          (setq k (- k 9)))))
    (when (< two 0)
      (let ((ws (ash (- two) -5)) (bs (logand (- two) 31)))
        (dotimes (i 720)
          (let ((lo (aref w i)) (hi (if (< i 719) (aref w (+ i 1)) 0)))
            (declare (type u64 lo hi))
            (when (or (and (< i ws) (/= lo 0)) (and (= i ws) (/= (logand lo (- (ash 1 bs) 1)) 0))) (setq lost 1))
            (when (>= i ws) (setf (aref w (- i ws)) (wrap 32 (ash (logior (ash hi 32) lo) (- bs)))))))
        (dotimes (i 720) (when (>= (+ i ws) 720) (setf (aref w i) 0)))))
    (dotimes (i 8) (setq r (logior r (wrap 256 (ash (aref w i) (* 32 i))))))
    (wrap 256 (logior (ash r 1) lost))))

(defun radix-place (ten sig exp)
  "the exponent, of ten when TEN is one and else of two, for BIG-SCALE's integer: 38 digits or 170 bits at the least"
  (declare (type u1 ten) (type u128 sig) (type s32 exp))
  (if (= ten 1)
      (- (ash (* (+ (integer-length sig) exp) 1233) -12) 40)
      (- (+ (integer-length sig) (ash (* exp 3402) -10)) 180)))

;;; ---- The targets ------------------------------------------------------------

;; each returns the word of bfp128.lisp and in bits 136-151 the return code
(defmacro pfpo-word (value flags &optional (code 0)) `(logior (bfp-word ,value ,flags) (wrap 256 (ash (wrap 16 ,code) 136))))

(defun pfpo-to-bfp (fmt mode masks sign exp q lost)
  "MODE is of bfp128.lisp; MASKS the traps for overflow (bit 5) and underflow (bit 4), as the FPC has them"
  (declare (type u4 fmt) (type u3 mode) (type u8 masks) (type u1 sign lost) (type s32 exp) (type (unsigned-byte 256) q))
  (let* ((w (bfp-round fmt mode sign exp q lost)) (fl (bfp-flags w)) (top (- (integer-length q) 1)))
    (declare (type (unsigned-byte 256) w) (type u8 fl) (type s32 top))
    (if (or (= (logand (bit-at fl 2) (bit-at masks 5)) 1) (= (logand (bit-at fl 5) (bit-at masks 4)) 1))
        (let* ((z (bfp-round fmt mode sign (- top) q lost))
               (up (- (bfp-expf fmt (wrap 128 z)) (bfp-by fmt 127 1023 16383))))       ; one when it was rounded to two
          (declare (type (unsigned-byte 256) z) (type s32 up))
          (pfpo-word (wrap 128 (- (wrap 128 z) (ash up (bfp-frac-bits fmt))))
                     (logior (logand fl 36) (logand (bfp-flags z) 16) (ash (bfp-moved z) 6)) (+ exp top up)))
        w)))

(defun pfpo-to-dfp (fmt mode masks sign exp q lost one)
  "ONE is the preferred-quantum control: a quantum of one, else the greatest"
  (declare (type u4 fmt) (type u3 mode) (type u8 masks) (type u1 sign lost one) (type s32 exp) (type (unsigned-byte 256) q))
  (let* ((w (dfp-round-to fmt fmt mode sign exp q lost (if (= one 1) 0 9999))) (fl (bfp-flags w)) (top (- (digits-of q) 1)))
    (declare (type (unsigned-byte 256) w) (type u8 fl) (type s32 top))
    (if (or (= (logand (bit-at fl 2) (bit-at masks 5)) 1) (= (logand (bit-at fl 5) (bit-at masks 4)) 1))
        (let* ((z (dfp-round-to fmt fmt mode sign (- top) q lost -9999)) (v (wrap 128 z))
               (up (- (dfp-q fmt v) (- 1 (dfp-digits fmt)))))                 ; one when it was rounded to ten
          (declare (type (unsigned-byte 256) z) (type u128 v) (type s32 up))
          (pfpo-word (dfp-number fmt sign (wrap 14 (- (dfp-biased fmt v) up)) (dfp-coef fmt v))
                     (logior (logand fl 36) (logand (bfp-flags z) 16) (ash (bfp-moved z) 6)) (+ exp top up)))
        ;; the quantum exception of an exact result is for one greater than the preferred quantum of one
        (logior (bfp-word (wrap 128 w) (logand (bit-field w 128 8) 127))
                (wrap 256 (ash (b2i (or (= (bit-at fl 4) 1)
                                        (and (= one 1) (= (dfp-class fmt (wrap 128 w)) 0) (> (dfp-q fmt (wrap 128 w)) 0))))
                               135))))))

(defun hfp-any (n sign ch frac)
  "the image of N digits, an extended one's low-order part of the characteristic 14 less"
  (declare (type u8 n) (type u1 sign) (type u7 ch) (type u128 frac))
  (if (= n 28)
      (wrap 128 (logior (ash (hfp-word 14 sign ch (bit-field frac 56 56)) 64)
                        (hfp-word 14 sign (wrap 7 (+ ch 114)) (bit-field frac 0 56))))
      (hfp-word n sign ch (wrap 56 frac))))
(defmacro hfp-most (n sign) "the greatest number" `(hfp-any ,n ,sign 127 (- (ash 1 (* 4 ,n)) 1)))
(defmacro hfp-nought (n sign) "a true zero with a sign"
  `(if (= ,n 28) (logior (wrap 128 (ash ,sign 127)) (ash ,sign 63)) (ash ,sign (+ (* 4 ,n) 7))))

(defun pfpo-to-hfp (n mode masks sign exp q lost as-over as-under)
  "AS-OVER and AS-UNDER are the two controls: else an overflow is an invalid operation and an underflow a mere zero"
  (declare (type u8 n masks) (type u3 mode) (type u1 sign lost as-over as-under) (type s32 exp) (type (unsigned-byte 256) q))
  (let* ((e (+ (ash (+ exp (integer-length q) -1) -2) 1))       ; below 16^E
         (k (- (* 4 (- e n)) exp))
         (s (if (<= k 0) (wrap 256 (ash q (- 1 k))) (bfp-shift mode sign q k lost))) (m (wrap 128 (ash s -1)))
         (part (if (= (wrap 1 s) 0) 0 (logior 16 (ash (bfp-went-up q k m) 6)))))
    (declare (type s32 e k) (type (unsigned-byte 256) s) (type u128 m) (type u8 part))
    (when (= m (ash 1 (* 4 n))) (setq m (ash m -4) e (+ e 1)))
    (cond ((<= -64 e 63) (pfpo-word (hfp-any n sign (wrap 7 (+ e 64)) m) part))
          ((> e 63)
           (cond ((= as-over 0) (pfpo-word (hfp-most n sign) 1))
                 ((= (bit-at masks 5) 1) (pfpo-word (hfp-any n sign 65 m) (logior part 4) (- e 1)))
                 (t (pfpo-word (hfp-most n sign) 20))))
          ((= as-under 0) (pfpo-word (hfp-nought n sign) 16))
          ((= (bit-at masks 4) 1) (pfpo-word (hfp-any n sign 65 m) (logior part 32) (- e 1)))
          (t (pfpo-word (hfp-nought n sign) 24)))))

;;; ---- NaNs -------------------------------------------------------------------

(defun bits-reversed (x n)
  "the N bits of X from the last to the first"
  (declare (type u128 x) (type u8 n))
  (let ((r 0))
    (declare (type u128 r))
    (dotimes (i n) (setq r (logior (wrap 128 (ash r 1)) (bit-at x i))))
    r))
(defun pfpo-nan (from to x)
  "the quiet NaN of the binary or decimal format TO (its code of figure 9-25) with the payload of X, or with none when
   it has no room. A binary payload counts from its left, the bit after the quiet bit being the units (9-3)"
  (declare (type u8 from to) (type u128 x))
  (if (< from 8)
      (let* ((f (- from 3)) (d (- to 6)) (n (- (bfp-frac-bits f) 1)) (load (bits-reversed (logand x (- (bfp-qbit f) 1)) n)))
        (declare (type u8 n) (type u4 f d) (type u128 load))
        (dfp-special d (bfp-sign f x) 2 (if (>= load (s390-pow10 (- (dfp-digits d) 1))) 0 load)))
      (let* ((f (- from 6)) (d (- to 3)) (n (- (bfp-frac-bits d) 1)) (load (dfp-coef f x)))
        (declare (type u8 n) (type u4 f d) (type u128 load))
        (bfp-signed d (bfp-sign f x)
                    (logior (bfp-inf d) (bfp-qbit d) (if (>= load (ash 1 n)) 0 (bits-reversed load n)))))))

;;; ---- The instruction --------------------------------------------------------

(defmacro pfpo-core-mode (m) "bfp128.lisp's code of the rounding mode M, numbered as the DFP modes are"
  `(case ,m (0 0) (1 2) (2 3) (3 4) (4 1) (5 7) (6 6) (t 5)))

(defun pfpo-convert (code mode masks x)
  "X converted as the right half CODE of general register 0 says, in the DFP rounding mode MODE: the word and the return
   code"
  (declare (type u32 code) (type u3 mode) (type u8 masks) (type u128 x))
  (let* ((to (bit-field code 16 8)) (from (bit-field code 8 8)) (hd (case to (0 6) (1 14) (t 28)))
         (c5 (bit-at code 5)) (c4 (bit-at code 4)) (kind 0) (s 0) (sig 0) (e 0) (ten 0))
    ;; KIND 0 a number, 1 an infinity, 2 a quiet and 3 a signalling NaN; TEN whether E is a power of ten
    (declare (type u8 to from hd) (type u1 c5 c4 s ten) (type u2 kind) (type u128 sig) (type s32 e))
    (cond ((< from 3)
           (let ((n (case from (0 6) (1 14) (t 28))))
             (declare (type u8 n))
             (if (= n 28)
                 (setq s (bit-at x 127) sig (logior (ash (bit-field x 64 56) 56) (bit-field x 0 56))
                       e (- (* 4 (- (bit-field x 120 7) 64)) 112))
                 (setq s (bit-at x (+ (* 4 n) 7)) sig (logand x (- (ash 1 (* 4 n)) 1))
                       e (- (* 4 (- (wrap 7 (ash x (* -4 n))) 64)) (* 4 n))))))
          ((< from 8)
           (let ((f (- from 3)))
             (declare (type u4 f))
             (setq s (bfp-sign f x))
             (cond ((= (bfp-nan f x) 1) (setq kind (+ 2 (bfp-snan f x))))
                   ((= (bfp-mag f x) (bfp-inf f)) (setq kind 1))
                   (t (setq sig (bfp-sig f x) e (bfp-unit f x))))))
          (t (let ((f (- from 6)))
               (declare (type u4 f))
               (setq s (bfp-sign f x) kind (dfp-class f x) ten 1)
               (when (= kind 0) (setq sig (dfp-coef f x) e (dfp-q f x))))))
    (cond
      ((and (/= kind 0) (< to 3)) (pfpo-word (hfp-most hd (if (= kind 1) s 0)) 1))
      ((>= kind 2) (pfpo-word (pfpo-nan from to x) (- kind 2)))
      ((= kind 1) (pfpo-word (if (< to 8) (let ((d (- to 3))) (declare (type u4 d)) (bfp-signed d s (bfp-inf d)))
                                 (let ((d (- to 6))) (declare (type u4 d)) (dfp-infinity d s)))
                             0))
      ((= sig 0) (cond ((< to 3) (pfpo-word (hfp-nought hd s) 0))
                       ((< to 8) (let ((d (- to 3))) (declare (type u4 d)) (pfpo-word (bfp-signed d s 0) 0)))
                       (t (let ((d (- to 6))) (declare (type u4 d))
                            (pfpo-word (wrap 128 (dfp-zero d s (if (= c4 1) 0 9999))) 0)))))
      (t (let* ((want (b2i (>= to 8))) (place (if (= want ten) e (radix-place want sig e)))
                (r (cond ((= want ten) (wrap 256 (ash sig 1)))
                         ((= want 1) (big-scale sig (- place) e))
                         (t (big-scale sig e (- place)))))
                (q (ash r -1)) (lost (wrap 1 r)))
           (declare (type u1 want lost) (type s32 place) (type (unsigned-byte 256) r q))
           (cond ((< to 3) (pfpo-to-hfp hd (pfpo-core-mode mode) masks s place q lost c5 c4))
                 ((< to 8) (pfpo-to-bfp (- to 3) (pfpo-core-mode mode) masks s place q lost))
                 (t (pfpo-to-dfp (- to 6) mode masks s place q lost c4))))))))

(defun pfpo-valid (code)
  "1 when the bits 33-63 of general register 0 are a function that there is"
  (declare (type u32 code))
  (let ((to (bit-field code 16 8)) (from (bit-field code 8 8)) (m (logand code 15)))
    (b2i (and (= (bit-field code 24 7) 1) (<= to 10) (<= from 10) (not (<= 3 to 4)) (not (<= 3 from 4))
              (/= (case to ((0 1 2) 0) ((8 9 10) 2) (t 1)) (case from ((0 1 2) 0) ((8 9 10) 2) (t 1)))
              (not (<= 2 m 7)) (or (not (<= 5 to 7)) (= (bit-field code 4 2) 0))))))

(defs390 pfpo (:since :zarch) (:doc "Perform Floating-Point Operation")
  (unless (afp-on) (data-exception 1))
  (let* ((code (g32 0)) (valid (pfpo-valid code)))
    (cond
      ((= (bit-at code 31) 1) (set-g32 1 0) (set-cc (if (= valid 1) 0 3)))
      ((= valid 0) (raise :specification))
      (t
       (let* ((old (s390-fpc cpu)) (m (logand code 15)) (to (bit-field code 16 8)) (from (bit-field code 8 8))
              (w (pfpo-convert code (cond ((= m 0) (bit-field old 4 3)) ((= m 1) (wrap 3 old)) (t (- m 8)))
                               (bit-field old 24 8)
                               (case from ((0 5 8) (f32 4)) ((1 6 9) (f64 4)) (t (bf-reg 4 4))))))
         (declare (type (unsigned-byte 256) w))
         (setf (s390-fev cpu) 0 (s390-fpc cpu) (logand old #xFF00FFFF))
         (let ((v (dfp-take cpu w (bit-at code 7) (if (>= to 8) (- 1 (bit-at code 5)) 1))) (new (s390-fpc cpu))
               (ev (s390-fev cpu)))
           (declare (type u128 v))
           (setf (s390-fpc cpu) (logior old new))
           (when (= ev #x80) (data-exception ev))
           (case to ((0 5 8) (set-f32 0 (wrap 32 v))) ((1 6 9) (set-f64 0 (wrap 64 v))) (t (set-bf 4 0 v)))
           (set-g32 1 (wrap 32 (sext 16 (bit-field w 136 16))))
           (cond ((= ev 0) (set-cc (b2i (/= (logand new #xFF0000) 0))))
                 ((and (>= ev 16) (= (bit-at code 6) 1)) (set-dxc ev) (set-cc 2))
                 (t (data-exception ev)))))))))
