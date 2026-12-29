;;;; dfpins.lisp - the decimal-floating-point instructions, on the arithmetic of dfp.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [ZPOP] chapter 20. The floating-point-extension facility is there, so the modifiers for the rounding, the inexact
;;;; exception (XxC) and the quantum exception (XqC) are all assigned.

(in-package :isa.s390)

(defmacro dfp-begin (&rest extended)
  "the AFP registers must be on (DXC 3), the registers EXTENDED must name a pair, no exception is found yet"
  `(progn
     (unless (afp-on) (data-exception 3))
     ,@(when extended `((when (/= (logand (logior ,@extended) 2) 0) (raise :specification))))
     (setf (s390-fev cpu) 0)))

(defmacro dfp-mode (m)
  "dfp.lisp's rounding code of the modifier M (20-19: 0 and 2 the FPC's mode), with the traps that change a result"
  `(let ((mode (case ,m (1 4) (3 7) (4 0) (5 1) (6 2) (7 3) (8 0) (9 1) (10 2) (11 3) (12 4) (13 5) (14 6) (15 7)
                 (t (bit-field (s390-fpc cpu) 4 3))))
         (masks (bit-field (s390-fpc cpu) 24 8)))
     (declare (type u8 mode masks))
     (wrap 5 (logior mode (ash (bit-at masks 5) 3) (ash (bit-at masks 4) 4)))))

(defun dfp-take (cpu w xxc xqc)
  "BFP-TAKE's work and the quantum exception, which comes after the others and only when none of them traps. XQC 1 leaves
   it unreported"
  (declare (type s390 cpu) (type (unsigned-byte 256) w) (type u1 xxc xqc))
  (let ((v (bfp-take cpu w xxc)))
    (when (and (= (bit-at w 135) 1) (= xqc 0) (= (s390-fev cpu) 0))
      (if (= (bit-at (s390-fpc cpu) 26) 1)
          (setf (s390-fev cpu) 4)
          (setf (s390-fpc cpu) (logior (s390-fpc cpu) #x40000))))
    v))
(defmacro xqc-of (m) "the quantum-exception control that a rounding modifier implies" `(b2i (or (= ,m 0) (>= ,m 8))))

(defmacro dfp-end (word store &key (xxc 0) (xqc 1))
  "as BFP-END: the trap that suppresses, STORE with the value as RES, the trap that completes"
  `(let ((res (dfp-take cpu ,word ,xxc ,xqc)))
     (declare (type u128 res))
     (when (>= (s390-fev cpu) #x40) (data-exception (s390-fev cpu)))
     ,store
     (when (/= (s390-fev cpu) 0) (data-exception (s390-fev cpu)))))

(defun dfp-cc (fmt x)
  "the condition code of a result: 0 zero, 1 below, 2 above, 3 a NaN"
  (declare (type u4 fmt) (type u128 x))
  (cond ((>= (dfp-class fmt x) 2) 3) ((= (dfp-zero-p fmt x) 1) 0) ((= (bfp-sign fmt x) 1) 1) (t 2)))

(defmacro def-dfp-pair ((long extended) doc args &body body)
  "the long and the extended instruction of BODY, in which F is the format and (PAIR R ...) names the registers that must
   be pairs in the extended one"
  `(progn
     ,@(loop for name in (list long extended) for f in '(3 4)
             collect
             `(defs390 ,name (:since :zarch) (:doc ,(format nil "~A (~A DFP)" doc (if (= f 3) "long" "extended")))
                (dfp-begin ,@(when (= f 4) args))
                ,@(subst f 'f body)))))

;;; ---- Arithmetic -------------------------------------------------------------

(defmacro def-dfp-arith (names doc word &optional cc)
  "R1 from the second operand B, R2, and the third, C, R3; M4 is the rounding"
  `(def-dfp-pair ,names ,doc (r1 r2 r3)
     (let ((b (bf-reg f r2)) (c (bf-reg f r3)) (rm (dfp-mode m4)))
       (dfp-end ,word (progn (set-bf f r1 res) ,@(when cc '((set-cc (dfp-cc f res))))) :xqc (xqc-of m4)))))
(def-dfp-arith (adtra axtra) "Add" (dfp-add f rm b c) t)
(def-dfp-arith (sdtra sxtra) "Subtract" (dfp-add f rm b (dfp-minus f c)) t)
(def-dfp-arith (mdtra mxtra) "Multiply" (dfp-mul f rm b c))
(def-dfp-arith (ddtra dxtra) "Divide" (dfp-div f rm b c))

(defmacro def-dfp-compare (names doc signal)
  `(def-dfp-pair ,names ,doc (r1 r2)
     (let* ((a (bf-reg f r1)) (b (bf-reg f r2)) (o (dfp-order f a b)))
       (dfp-end (bfp-word o (b2i (and (= o 3) ,(or signal '(or (= (dfp-class f a) 3) (= (dfp-class f b) 3))))))
                (set-cc (wrap 2 res))))))
(def-dfp-compare (cdtr cxtr) "Compare" nil)
(def-dfp-compare (kdtr kxtr) "Compare and Signal" t)

(def-dfp-pair (cedtr cextr) "Compare Biased Exponent" (r1 r2)
  (let* ((a (bf-reg f r1)) (b (bf-reg f r2)) (ka (dfp-class f a)) (kb (dfp-class f b)))
    ;; two infinities are equal and so are two NaNs of any kind
    (set-cc (cond ((and (= ka 0) (= kb 0))
                   (let ((ea (dfp-biased f a)) (eb (dfp-biased f b))) (cond ((= ea eb) 0) ((< ea eb) 1) (t 2))))
                  ((or (= ka kb) (and (>= ka 2) (>= kb 2))) 0)
                  (t 3)))))

(def-dfp-pair (ltdtr ltxtr) "Load and Test" (r1 r2)
  (let* ((b (bf-reg f r2)) (nan (dfp-nan f b b)))
    (declare (type (unsigned-byte 256) nan))
    (dfp-end (cond ((/= nan 0) nan)
                   ((= (dfp-class f b) 1) (bfp-word (dfp-infinity f (bfp-sign f b)) 0))
                   (t (bfp-word (dfp-number f (bfp-sign f b) (dfp-biased f b) (dfp-coef f b)) 0)))
             (progn (set-bf f r1 res) (set-cc (dfp-cc f res))))))

(def-dfp-pair (fidtr fixtr) "Load FP Integer" (r1 r2)
  (dfp-end (dfp-integral f (dfp-mode m3) (bf-reg f r2)) (set-bf f r1 res) :xxc (bit-at m4 2) :xqc (xqc-of m3)))
(def-dfp-pair (qadtr qaxtr) "Quantize" (r1 r2 r3)
  (dfp-end (dfp-quantize f (dfp-mode m4) (bf-reg f r2) (bf-reg f r3)) (set-bf f r1 res) :xqc (xqc-of m4)))
(def-dfp-pair (rrdtr rrxtr) "Reround" (r1 r3)
  (dfp-end (dfp-reround f (dfp-mode m4) (wrap 6 (g64 r2)) (bf-reg f r3)) (set-bf f r1 res) :xqc (xqc-of m4)))

;;; ---- Lengths ----------------------------------------------------------------

(defmacro def-dfp-lengthen (name to from)
  `(defs390 ,name (:since :zarch) (:doc ,(if (= to 3) "Load Lengthened (short to long DFP)" "Load Lengthened (long to extended DFP)"))
     (dfp-begin ,@(when (= to 4) '(r1)))
     (dfp-end (dfp-convert ,to ,from 0 (bf-reg ,from r2) (bit-at m4 3)) (set-bf ,to r1 res))))
(def-dfp-lengthen ldetr 3 2)
(def-dfp-lengthen lxdtr 4 3)

(defmacro def-dfp-shorten (name to from)
  ;; an overflow or underflow that traps gives a number of the source's format
  `(defs390 ,name (:since :zarch) (:doc ,(if (= to 2) "Load Rounded (long to short DFP)" "Load Rounded (extended to long DFP)"))
     (dfp-begin ,@(when (= from 4) '(r1 r2)))
     (dfp-end (dfp-convert ,to ,from (dfp-mode m3) (bf-reg ,from r2) (bit-at m4 3))
              (if (/= (logand (s390-fev cpu) #x30) 0) (set-bf ,from r1 res) (set-bf ,to r1 res))
              :xxc (bit-at m4 2) :xqc (xqc-of m3))))
(def-dfp-shorten ledtr 2 3)
(def-dfp-shorten ldxtr 3 4)

;;; ---- Integers ---------------------------------------------------------------

(defmacro def-dfp-from (names doc bits signed)
  `(def-dfp-pair ,names ,doc (r1)
     (let* ((v ,(if (= bits 32) '(g32 r2) '(g64 r2))) (s ,(if signed `(bit-at v ,(- bits 1)) 0)))
       (dfp-end (dfp-from-int f (dfp-mode m3) s (if (= s 1) (wrap ,bits (- v)) v)) (set-bf f r1 res)
                :xxc (bit-at m4 2) :xqc (xqc-of m3)))))
(def-dfp-from (cdgtra cxgtra) "Convert from Fixed (64)" 64 t)
(def-dfp-from (cdftr cxftr)   "Convert from Fixed (32)" 32 t)
(def-dfp-from (cdlgtr cxlgtr) "Convert from Logical (64)" 64 nil)
(def-dfp-from (cdlftr cxlftr) "Convert from Logical (32)" 32 nil)

(defmacro def-dfp-to (names doc bits signed)
  `(def-dfp-pair ,names ,doc (r2)
     (dfp-end (dfp-to-int f (dfp-mode m3) ,bits ,signed (bf-reg f r2))
              (progn ,(if (= bits 32) '(set-g32 r1 (wrap 32 res)) '(set-g64 r1 (wrap 64 res)))
                     (set-cc (bit-field res 64 2)))
              :xxc (bit-at m4 2))))
(def-dfp-to (cgdtra cgxtra) "Convert to Fixed (64)" 64 1)
(def-dfp-to (cfdtr cfxtr)   "Convert to Fixed (32)" 32 1)
(def-dfp-to (clgdtr clgxtr) "Convert to Logical (64)" 64 0)
(def-dfp-to (clfdtr clfxtr) "Convert to Logical (32)" 32 0)

;;; ---- The parts of a number --------------------------------------------------

(def-dfp-pair (eedtr eextr) "Extract Biased Exponent" (r2)
  (let* ((x (bf-reg f r2)) (k (dfp-class f x)))
    (set-g64 r1 (if (= k 0) (dfp-biased f x) (- k)))))
(def-dfp-pair (esdtr esxtr) "Extract Significance" (r2)
  (let* ((x (bf-reg f r2)) (k (dfp-class f x)))
    (set-g64 r1 (if (= k 0) (digits-of (dfp-coef f x)) (- k)))))

(def-dfp-pair (iedtr iextr) "Insert Biased Exponent" (r1 r3)
  (let* ((c (bf-reg f r3)) (s (bfp-sign f c)) (n (dfp-coef f c)) (e (g64 r2)))
    (declare (type u128 c n))
    (set-bf f r1
            (cond ((<= e (- (dfp-qmax f) (dfp-qmin f))) (dfp-number f s (wrap 14 e) n))
                  ((= e #xFFFFFFFFFFFFFFFF) (dfp-special f s 1 n))
                  ((= e #xFFFFFFFFFFFFFFFD) (dfp-special f s 3 n))
                  (t (dfp-special f s 2 n))))))

;; the digits shift, the exponent and the kind stay. A special's leftmost digit is no digit of its
(defmacro def-dfp-shift (names doc n)
  `(progn
     ,@(loop for name in names for f in '(3 4)
             collect
             `(defs390 ,name (:since :zarch) (:doc ,(format nil "~A (~A DFP)" doc (if (= f 3) "long" "extended")))
                (dfp-begin ,@(when (= f 4) '(r1 r4)))
                (let* ((x (bf-reg ,f r1)) (k (dfp-class ,f x)) (s (bfp-sign ,f x)) (c (dfp-coef ,f x))
                       (d (wrap 6 (ea-xbd x2 b1 d1))) (n ,(subst f 'f n)))
                  (declare (type u128 x c n))
                  (set-bf ,f r4 (if (= k 0) (dfp-number ,f s (dfp-biased ,f x) n) (dfp-special ,f s k n))))))))
(def-dfp-shift (sldt slxt) "Shift Significand Left"
  ;; the digits that stay, moved to the left
  (if (>= d (dfp-digits f)) 0 (wrap 128 (* (rem c (s390-pow10 (- (dfp-digits f) d))) (s390-pow10 d)))))
(def-dfp-shift (srdt srxt) "Shift Significand Right" (if (>= d (dfp-digits f)) 0 (floor c (s390-pow10 d))))

;;; ---- Tests ------------------------------------------------------------------

(defun dfp-data-class (fmt x)
  "TEST DATA CLASS's bit, from the left of the twelve (figure 20-30): zero, subnormal, normal, infinity, NaN, signalling"
  (declare (type u4 fmt) (type u128 x))
  (+ (bfp-sign fmt x)
     (case (dfp-class fmt x)
       (0 (cond ((= (dfp-coef fmt x) 0) 0)
                ((< (+ (dfp-biased fmt x) (digits-of (dfp-coef fmt x))) (dfp-digits fmt)) 2)
                (t 4)))
       (1 6) (2 8) (t 10))))
(defun dfp-data-group (fmt x)
  "TEST DATA GROUP's bit (figure 20-31). A subnormal number whose exponent is not the least counts by its digits, one of
   the two ways the figure's note leaves to the model"
  (declare (type u4 fmt) (type u128 x))
  (let* ((c (dfp-coef fmt x)) (k (dfp-class fmt x)) (e (dfp-biased fmt x))
         (extreme (b2i (or (= e 0) (= e (- (dfp-qmax fmt) (dfp-qmin fmt)))))))
    (declare (type u128 c) (type u1 extreme))
    (+ (bfp-sign fmt x)
       (cond ((/= k 0) 10)
             ((= c 0) (if (= extreme 1) 2 0))
             ((= extreme 1) 4)
             ((= (digits-of c) (dfp-digits fmt)) 8)
             (t 6)))))
(defmacro def-dfp-test (doc fn &rest names)
  `(progn ,@(loop for name in names for f from 2
                  collect `(defs390 ,name (:since :zarch) (:doc ,(format nil "~A (~A DFP)" doc (nth (- f 2) '("short" "long" "extended"))))
                             (dfp-begin ,@(when (= f 4) '(r1)))
                             (set-cc (bit-at (ea-xbd x2 b1 d1) (- 11 (,fn ,f (bf-reg ,f r1)))))))))
(def-dfp-test "Test Data Class" dfp-data-class tdcet tdcdt tdcxt)
(def-dfp-test "Test Data Group" dfp-data-group tdget tdgdt tdgxt)

;;; ---- Packed decimal in registers --------------------------------------------

(defmacro even-reg (r) `(when (= (logand ,r 1) 1) (raise :specification)))
(defun bcd-of (n digits)
  "the rightmost DIGITS digits of N, four bits each"
  (declare (type u128 n) (type u8 digits))
  (let ((r 0) (x n))
    (declare (type u128 r x))
    (dotimes (k digits) (setq r (logior r (wrap 128 (ash (rem x 10) (* 4 k)))) x (floor x 10)))
    r))

(defs390 cdstr (:since :zarch) (:doc "Convert from Signed Packed (64 to long DFP)")
  (dfp-begin)
  (let ((v (g64 r2)))
    (when (= (s390-dec-valid v 8) 0) (data-exception 0))
    (set-bf 3 r1 (dfp-number 3 (s390-dec-neg v) (- (dfp-qmin 3)) (s390-dec-mag v 8)))))
(defs390 cxstr (:since :zarch) (:doc "Convert from Signed Packed (128 to extended DFP)")
  (dfp-begin r1) (even-reg r2)
  (let ((v (wrap 128 (logior (ash (g64 r2) 64) (g64 (+ r2 1))))))
    (when (= (s390-dec-valid v 16) 0) (data-exception 0))
    (set-bf 4 r1 (dfp-number 4 (s390-dec-neg v) (- (dfp-qmin 4)) (s390-dec-mag v 16)))))
(defs390 csdtr (:since :zarch) (:doc "Convert to Signed Packed (long DFP to 64)")
  (dfp-begin)
  (let* ((x (bf-reg 3 r2)) (s (bfp-sign 3 x)))
    (set-g64 r1 (logior (ash (bcd-of (dfp-coef 3 x) 15) 4) (cond ((= s 1) 13) ((= (bit-at m4 0) 1) 15) (t 12))))))
(defs390 csxtr (:since :zarch) (:doc "Convert to Signed Packed (extended DFP to 128)")
  (dfp-begin r2) (even-reg r1)
  (let* ((x (bf-reg 4 r2)) (s (bfp-sign 4 x))
         (v (logior (wrap 128 (ash (bcd-of (dfp-coef 4 x) 31) 4)) (cond ((= s 1) 13) ((= (bit-at m4 0) 1) 15) (t 12)))))
    (declare (type u128 v))
    (set-g64 r1 (bit-field v 64 64)) (set-g64 (+ r1 1) (wrap 64 v))))

;; no sign: the digits' check is that of a packed number whose sign code follows them
(defmacro digits-valid (v bytes) "1 when each of the 2 BYTES digits of V is one" `(= (s390-digit-mag ,v ,bytes 0) 1))
(defun s390-digit-mag (v bytes what)
  "for the 2 BYTES digits of V: with WHAT 0 whether each is one, with 1 their number"
  (declare (type u128 v) (type u8 bytes) (type u1 what))
  (let ((ok 1) (m 0))
    (declare (type u1 ok) (type u128 m))
    (dotimes (k (* 2 bytes))
      (let ((d (logand (ash v (* -4 (- (- (* 2 bytes) 1) k))) 15)))
        (when (> d 9) (setq ok 0))
        (setq m (wrap 128 (+ (* m 10) d)))))
    (if (= what 0) ok m)))
(defs390 cdutr (:since :zarch) (:doc "Convert from Unsigned Packed (64 to long DFP)")
  (dfp-begin)
  (let ((v (g64 r2)))
    (unless (digits-valid v 8) (data-exception 0))
    (set-bf 3 r1 (dfp-number 3 0 (- (dfp-qmin 3)) (s390-digit-mag v 8 1)))))
(defs390 cxutr (:since :zarch) (:doc "Convert from Unsigned Packed (128 to extended DFP)")
  (dfp-begin r1) (even-reg r2)
  (let ((v (wrap 128 (logior (ash (g64 r2) 64) (g64 (+ r2 1))))))
    (unless (digits-valid v 16) (data-exception 0))
    (set-bf 4 r1 (dfp-number 4 0 (- (dfp-qmin 4)) (s390-digit-mag v 16 1)))))
(defs390 cudtr (:since :zarch) (:doc "Convert to Unsigned Packed (long DFP to 64)")
  (dfp-begin) (set-g64 r1 (bcd-of (dfp-coef 3 (bf-reg 3 r2)) 16)))
(defs390 cuxtr (:since :zarch) (:doc "Convert to Unsigned Packed (extended DFP to 128)")
  (dfp-begin r2) (even-reg r1)
  (let ((v (bcd-of (dfp-coef 4 (bf-reg 4 r2)) 32)))
    (declare (type u128 v))
    (set-g64 r1 (bit-field v 64 64)) (set-g64 (+ r1 1) (wrap 64 v))))

;;; ---- Packed and zoned decimal in storage ------------------------------------

;; M3 is the field m8, the register the field r4. CONVERT FROM and TO ZONED: 16 or 34 bytes at most, a digit in each;
;; CONVERT FROM and TO PACKED: 9 or 18 bytes, two in each, the last with S a sign
(defmacro def-dfp-from-storage (name f packed limit)
  `(defs390 ,name (:since :zarch) (:doc ,(format nil "Convert from ~A (to ~A DFP)" (if packed "Packed" "Zoned") (if (= f 3) "long" "extended")))
     (dfp-begin ,@(when (= f 4) '(r4)))
     (when (> l ,limit) (raise :specification))
     (let ((a (ea-bd b1 d1)) (signed (bit-at m8 3)) (n 0) (bad 0) (code 12))
       (declare (type u128 n) (type u1 bad) (type u8 code))
       (probe-fetch a (+ l 1))
       (dotimes (k (+ l 1))
         (let* ((b (mem 8 (dec-addr a k))) (hi (ash b -4)) (lo (logand b 15)) (last (= k l)))
           ,(if packed
                '(progn (when (> hi 9) (setq bad 1))
                        (setq n (wrap 128 (+ (* n 10) hi)))
                        (if (and last (= signed 1))
                            (setq code lo)
                            (progn (when (> lo 9) (setq bad 1)) (setq n (wrap 128 (+ (* n 10) lo))))))
                '(progn (when (> lo 9) (setq bad 1))
                        (setq n (wrap 128 (+ (* n 10) lo)))
                        (when (and last (= signed 1)) (setq code hi))))))
       ,@(when packed '((when (= (bit-at m8 0) 1) (setq code 12))))       ; the ignore-sign-digit control
       ;; a digit that has no place in the format must be a zero
       (when (or (= bad 1) (< code 10) (>= n (s390-pow10 (dfp-digits ,f)))) (data-exception 0))
       (set-bf ,f r4 (dfp-number ,f (b2i (or (= code 11) (= code 13))) (- (dfp-qmin ,f)) n)))))
(def-dfp-from-storage cdzt 3 nil 15)
(def-dfp-from-storage cxzt 4 nil 33)
(def-dfp-from-storage cdpt 3 t 8)
(def-dfp-from-storage cxpt 4 t 17)

(defmacro def-dfp-to-storage (name f packed limit)
  `(defs390 ,name (:since :zarch) (:doc ,(format nil "Convert to ~A (from ~A DFP)" (if packed "Packed" "Zoned") (if (= f 3) "long" "extended")))
     (dfp-begin ,@(when (= f 4) '(r4)))
     (when (> l ,limit) (raise :specification))
     (let* ((a (ea-bd b1 d1)) (x (bf-reg ,f r4)) (c (dfp-coef ,f x)) (s (bfp-sign ,f x)) (signed (bit-at m8 3))
            (digits ,(if packed '(- (* 2 (+ l 1)) signed) '(+ l 1)))
            (lost (b2i (and (< digits (dfp-digits ,f)) (/= (floor c (s390-pow10 (min digits 34))) 0))))
            (n (if (< digits 38) (rem c (s390-pow10 digits)) c)) (v n)
            ;; the force-plus-zero control looks at the digits stored
            (code (cond ((and (= s 1) (not (and (= n 0) (= (bit-at m8 0) 1)))) 13) ((= (bit-at m8 1) 1) 15) (t 12))))
       (declare (type u128 x c n v) (type u1 s signed lost) (type u8 digits code))
       (probe-store a (+ l 1))
       (dotimes (k (+ l 1))
         ,(if packed
              '(let ((lo code))
                 (declare (type u8 lo))
                 (unless (and (= k 0) (= signed 1)) (setq lo (wrap 8 (rem v 10)) v (floor v 10)))
                 (set-mem 8 (dec-addr a (- l k)) (logior lo (ash (wrap 4 (rem v 10)) 4)))
                 (setq v (floor v 10)))
              '(progn
                 (set-mem 8 (dec-addr a (- l k))
                          (logior (wrap 8 (rem v 10))
                                  (cond ((and (= k 0) (= signed 1)) (ash code 4)) ((= (bit-at m8 2) 1) #x30) (t #xF0))))
                 (setq v (floor v 10)))))
       (set-cc (cond ((or (= lost 1) (/= (dfp-class ,f x) 0)) 3) ((= c 0) 0) ((= s 1) 1) (t 2)))
       (when (= lost 1) (dec-overflow-trap)))))
(def-dfp-to-storage czdt 3 nil 15)
(def-dfp-to-storage czxt 4 nil 33)
(def-dfp-to-storage cpdt 3 t 8)
(def-dfp-to-storage cpxt 4 t 17)

(defs390 srnmt (:since :zarch) (:doc "Set DFP Rounding Mode")
  (dfp-begin)
  (setf (s390-fpc cpu) (logior (logand (s390-fpc cpu) #xFFFFFF8F) (ash (wrap 3 (ea-bd b1 d1)) 4))))
