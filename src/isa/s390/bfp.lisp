;;;; bfp.lisp - IEEE 754 binary floating point: the BFP instructions with their flags, traps and condition codes.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [ZPOP] chapter 9 (the FPC, rounding, the IEEE exceptions and their traps) and chapter 19 (the instructions).
;;;; [QEMU] target/s390x/tcg/fpu_helper.c (LGPL-2.1-or-later) was read as the second source.
;;;;
;;;; The arithmetic is bfp128.lisp's: a function of a format (2 short, 3 long, 4 extended) gives a word, the result and
;;;; the exceptions. BFP-TAKE puts these into the FPC's flags, or, when the mask of the exception is one, into FEV, the
;;;; data-exception code of the trap: the DXC and the byte of flags have the same bits, 80 invalid, 40 divide by zero,
;;;; 20 overflow, 10 underflow, 08 inexact ([ZPOP] 6-17), and 04 in a DXC says "incremented". Invalid and divide by
;;;; zero suppress the instruction; the other three complete it first.

(in-package :isa.s390)

(defmacro low-ones (n) "a mask of N ones" `(wrap 128 (- (ash 1 ,n) 1)))
(defun shift-jam (x n)
  "X shifted right by N, a one shifted out kept in the last bit"
  (declare (type u128 x) (type s32 n))
  (cond ((<= n 0) x)
        ((> n 127) (if (= x 0) 0 1))
        (t (logior (ash x (- n)) (if (= (logand x (low-ones n)) 0) 0 1)))))

(defmacro bfp-zero (f sign) `(bfp-signed ,f ,sign 0))
(defun bfp-cc (f x)
  "the condition code of a result: 0 zero, 1 below, 2 above, 3 a NaN"
  (declare (type u4 f) (type u128 x))
  (cond ((= (bfp-nan f x) 1) 3) ((= (bfp-mag f x) 0) 0) ((= (bfp-sign f x) 1) 1) (t 2)))

(defun bfp-take (cpu w xxc)
  "the exceptions of the word W: a trap's code into FEV, or flags into the FPC. XXC 1 leaves an inexact result
   unreported -> the value"
  (declare (type s390 cpu) (type (unsigned-byte 256) w) (type u1 xxc))
  (let* ((fl (bfp-flags w)) (masks (bit-field (s390-fpc cpu) 24 8)) (set 0) (up (ash (bfp-moved w) 2))
         (ix (logior (ash (bit-at fl 4) 3) (if (= (bit-at fl 4) 1) up 0))))
    (declare (type u8 fl masks set up ix))
    (cond ((= (logand (bit-at fl 0) (bit-at masks 7)) 1) (setf (s390-fev cpu) #x80))
          ((= (logand (bit-at fl 1) (bit-at masks 6)) 1) (setf (s390-fev cpu) #x40))
          ((= (logand (bit-at fl 2) (bit-at masks 5)) 1) (setf (s390-fev cpu) (logior #x20 ix)))
          ((= (logand (bit-at fl 5) (bit-at masks 4)) 1) (setf (s390-fev cpu) (logior #x10 ix)))
          (t (setq set (logior (ash (bit-at fl 0) 7) (ash (bit-at fl 1) 6) (ash (bit-at fl 2) 5) (ash (bit-at fl 3) 4)))
             (when (and (= (bit-at fl 4) 1) (= xxc 0))
               (if (= (bit-at masks 3) 1) (setf (s390-fev cpu) ix) (setq set (logior set 8))))
             (setf (s390-fpc cpu) (logior (s390-fpc cpu) (ash set 16)))))
    (wrap 128 w)))

(defmacro bfp-mode (m3)
  "bfp128.lisp's mode of the modifier M3 (0 the FPC's), with the traps that change what the arithmetic has to give"
  `(let ((mode ,(if (eql m3 0) '(fpc-mode) `(m-mode ,m3))) (masks (bit-field (s390-fpc cpu) 24 8)))
     (declare (type u8 mode masks))
     (wrap 6 (logior mode (ash (bit-at masks 5) 3) (ash (bit-at masks 4) 4) (ash (bit-at masks 3) 5)))))

;;; ---- Integers ---------------------------------------------------------------

(defun bfp-from-int (fmt rm sign mag)
  "the word of an integer of 64 bits and a sign: zero is +0"
  (declare (type u4 fmt) (type u6 rm) (type u1 sign) (type u64 mag))
  (if (= mag 0) 0 (bfp-round fmt rm sign 0 mag 0)))

(defun bfp-to-int (fmt rm bits signed x)
  "the word of X as an integer of BITS 32 or 64 (SIGNED 1: two's complement), the condition code in bits 64-65. A value
   out of range or a NaN is invalid, and inexact: the nearest number, the least one for a NaN, and condition code 3"
  (declare (type u4 fmt) (type u6 rm) (type u8 bits) (type u1 signed) (type u128 x))
  (let* ((s (bfp-sign fmt x)) (nan (bfp-nan fmt x)) (sig (bfp-sig fmt x)) (k (- (bfp-unit fmt x)))
         (big (b2i (and (/= sig 0) (> (- (integer-length sig) k) 66))))         ; an infinity or a NaN too
         (r (cond ((= big 1) 0) ((<= k 0) (wrap 256 (ash sig (- 1 k)))) (t (bfp-shift (wrap 3 rm) s sig k 0))))
         (m (wrap 128 (ash r -1))) (up (bfp-went-up sig k m))
         (least (if (= signed 1) (wrap 128 (ash 1 (- bits 1))) 0))                 ; the magnitude of the least number
         (most (low-ones (- bits signed))))
    (declare (type u1 s nan big up) (type s32 k) (type (unsigned-byte 256) r) (type u128 sig m least most))
    (if (or (= big 1) (> m (if (= s 1) least most)))
        (bfp-word (logior (ash 3 64) (if (= (logior nan s) 1) least most)) 17)
        (bfp-word (logior (ash (cond ((= (bfp-mag fmt x) 0) 0) ((= s 1) 1) (t 2)) 64)
                          (logand (if (= s 1) (wrap 128 (- m)) m) (low-ones bits)))
                  (logior (ash (wrap 1 r) 4) (ash up 6))))))

;;; ---- The instructions' frame ------------------------------------------------

(defmacro bf-reg (f r) "the operand of format F at FPR R, an extended one from R and R+2"
  (ecase f
    (2 `(f32 ,r))
    (3 `(f64 ,r))
    (4 `(wrap 128 (logior (ash (f64 ,r) 64) (f64 (logior ,r 2)))))))
(defmacro set-bf (f r v)
  (ecase f
    (2 `(set-f32 ,r (wrap 32 ,v)))
    (3 `(set-f64 ,r (wrap 64 ,v)))
    (4 `(let ((w ,v)) (declare (type u128 w)) (set-f64 ,r (bit-field w 64 64)) (set-f64 (logior ,r 2) (wrap 64 w))))))
(defmacro bf-mem (f a) `(mem ,(ecase f (2 32) (3 64)) ,a))

(defmacro bfp-begin (&rest extended)
  "what every BFP instruction starts with: the AFP registers must be on (DXC 2), the registers EXTENDED must name a
   pair, no exception is found yet"
  `(progn
     (unless (afp-on) (data-exception 2))
     ,@(when extended `((when (/= (logand (logior ,@extended) 2) 0) (raise :specification))))
     (setf (s390-fev cpu) 0)))

(defmacro bfp-end (word store &optional (xxc 0))
  "WORD computed; the trap that suppresses, then STORE, which sees the value as RES, then the trap that completes"
  `(let ((res (bfp-take cpu ,word ,xxc)))
     (declare (type u128 res))
     (when (>= (s390-fev cpu) #x40) (data-exception (s390-fev cpu)))
     ,store
     (when (/= (s390-fev cpu) 0) (data-exception (s390-fev cpu)))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun bfp-forms (names)
    "NAMES (short long extended short-from-storage long-from-storage): (name format register-p) of each"
    (loop for n in names for i from 0 when n collect (list n (if (< i 3) (+ i 2) (- i 1)) (< i 3))))
  (defun bfp-doc (doc f reg) (format nil "~A (~A BFP~A)" doc (nth (- f 2) '("short" "long" "extended")) (if reg "" ", storage"))))

(defmacro def-bfp-2 (names doc (a b) word &optional store)
  "a two-operand instruction in the forms of NAMES: A is R1, B is R2 or the storage operand, in WORD with the format F
   and the mode RM; STORE puts RES, by default into R1"
  `(progn
     ,@(loop for (name f reg) in (bfp-forms names)
             for sub = (list (cons 'f f))
             collect
             `(defs390 ,name (:since :esa390) (:doc ,(bfp-doc doc f reg))
                (bfp-begin ,@(when (= f 4) '(r1 r2)))
                (let ((,a (bf-reg ,f r1)) (,b ,(if reg `(bf-reg ,f r2) `(bf-mem ,f (ea-xbd x2 b1 d1)))) (rm (bfp-mode 0)))
                  (declare (ignorable ,a ,b rm))
                  (bfp-end ,(sublis sub word) ,(sublis sub (or store '(set-bf f r1 res)))))))))

(defmacro def-bfp-cc (names doc word)
  "DEF-BFP-2 whose result goes to R1 and sets the condition code"
  `(def-bfp-2 ,names ,doc (a b) ,word (progn (set-bf f r1 res) (set-cc (bfp-cc f res)))))
(def-bfp-cc (aebr adbr axbr aeb adb) "Add" (bfp-add f rm a b))
(def-bfp-cc (sebr sdbr sxbr seb sdb) "Subtract" (bfp-add f rm a (bfp-minus f b)))
(def-bfp-2 (meebr mdbr mxbr meeb mdb) "Multiply" (a b) (bfp-mul f rm a b))
(def-bfp-2 (debr ddbr dxbr deb ddb) "Divide" (a b) (bfp-div f rm a b))
(def-bfp-2 (sqebr sqdbr sqxbr sqeb sqdb) "Square Root" (a b) (bfp-sqrt f rm b))
(def-bfp-2 (cebr cdbr cxbr ceb cdb) "Compare" (a b) (bfp-compare f a b 0) (set-cc res))
(def-bfp-2 (kebr kdbr kxbr keb kdb) "Compare and Signal" (a b) (bfp-compare f a b 1) (set-cc res))
(def-bfp-cc (ltebr ltdbr ltxbr) "Load and Test" (if (= (bfp-nan f b) 1) (bfp-pick-nan f b b) (bfp-word b 0)))
;; the sign alone: no exception, a NaN of any kind stays as it is
(def-bfp-cc (lcebr lcdbr lcxbr) "Load Complement" (bfp-word (logxor b (bfp-zero f 1)) 0))
(def-bfp-cc (lnebr lndbr lnxbr) "Load Negative" (bfp-word (logior b (bfp-zero f 1)) 0))
(def-bfp-cc (lpebr lpdbr lpxbr) "Load Positive" (bfp-word (bfp-mag f b) 0))

(defmacro def-bfp-class (&rest names)
  `(progn ,@(loop for name in names for f from 2 collect
                  `(defs390 ,name (:since :esa390) (:doc ,(bfp-doc "Test Data Class" f t))
                     (bfp-begin ,@(when (= f 4) '(r1)))
                     (set-cc (bit-at (ea-xbd x2 b1 d1) (- 11 (bfp-class ,f (bf-reg ,f r1)))))))))
(def-bfp-class tceb tcdb tcxb)

;; operands of a narrower format G: LOAD LENGTHENED, and a longer product, always exact, of the lengthened operands
(defun bfp-lengthen-to (f g x)
  "X of the format G as a word of the longer format F"
  (declare (type u4 f g) (type u128 x))
  (let ((w (bfp-lengthen g x)))
    (declare (type (unsigned-byte 256) w))
    (if (= (+ g 1) f) w (bfp-word (bfp-lengthen 3 (wrap 128 w)) (bfp-flags w)))))
(defun bfp-wide-mul (f g a b)
  (declare (type u4 f g) (type u128 a b))
  (let ((n (bfp-pick-nan g a b)))
    (declare (type (unsigned-byte 256) n))
    (if (/= n 0)
        (bfp-word (bfp-lengthen-to f g (wrap 128 n)) (bfp-flags n))
        (bfp-mul f 0 (wrap 128 (bfp-lengthen-to f g a)) (wrap 128 (bfp-lengthen-to f g b))))))
(defmacro def-bfp-wide (name doc f g reg word)
  `(defs390 ,name (:since :esa390) (:doc ,doc)
     (bfp-begin ,@(when (= f 4) '(r1)))
     (let ((a (bf-reg ,g r1)) (b ,(if reg `(bf-reg ,g r2) `(bf-mem ,g (ea-xbd x2 b1 d1)))))
       (declare (ignorable a))
       (bfp-end ,word (set-bf ,f r1 res)))))
(def-bfp-wide mdebr "Multiply (short to long BFP)"                3 2 t   (bfp-wide-mul 3 2 a b))
(def-bfp-wide mdeb  "Multiply (short to long BFP, storage)"       3 2 nil (bfp-wide-mul 3 2 a b))
(def-bfp-wide mxdbr "Multiply (long to extended BFP)"             4 3 t   (bfp-wide-mul 4 3 a b))
(def-bfp-wide mxdb  "Multiply (long to extended BFP, storage)"    4 3 nil (bfp-wide-mul 4 3 a b))
(def-bfp-wide ldebr "Load Lengthened (short to long BFP)"          3 2 t   (bfp-lengthen-to 3 2 b))
(def-bfp-wide ldeb  "Load Lengthened (short to long BFP, storage)" 3 2 nil (bfp-lengthen-to 3 2 b))
(def-bfp-wide lxebr "Load Lengthened (short to extended BFP)"      4 2 t   (bfp-lengthen-to 4 2 b))
(def-bfp-wide lxeb  "Load Lengthened (short to extended BFP, storage)" 4 2 nil (bfp-lengthen-to 4 2 b))
(def-bfp-wide lxdbr "Load Lengthened (long to extended BFP)"       4 3 t   (bfp-lengthen-to 4 3 b))
(def-bfp-wide lxdb  "Load Lengthened (long to extended BFP, storage)"  4 3 nil (bfp-lengthen-to 4 3 b))

;; the target is the first operand, the field r3 (r4 in the form with storage); the field r1 is the architecture's R3
(defmacro def-bfp-fma (reg mem doc f sub)
  `(progn
     ,@(loop for (name target b) in `((,reg r3 (bf-reg ,f r2)) (,mem r4 (bf-mem ,f (ea-xbd x2 b1 d1))))
             collect
             `(defs390 ,name (:since :esa390) (:doc ,(bfp-doc doc f (eq name reg)))
                (bfp-begin)
                (let ((a (bf-reg ,f r1)) (b ,b) (c (bf-reg ,f ,target)))
                  (bfp-end (bfp-fma ,f (bfp-mode 0) a b ,(if (= sub 1) `(bfp-minus ,f c) 'c)) (set-bf ,f ,target res)))))))
(def-bfp-fma maebr maeb "Multiply and Add" 2 0)
(def-bfp-fma madbr madb "Multiply and Add" 3 0)
(def-bfp-fma msebr mseb "Multiply and Subtract" 2 1)
(def-bfp-fma msdbr msdb "Multiply and Subtract" 3 1)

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
  `(feature-case (:zarch (bfp-mode m3)) (t ,(if since-fpx '(bfp-mode 0) '(bfp-mode m3)))))
(defmacro bfp-xxc () '(feature-case (:zarch (bit-at m4 2)) (t 0)))

(defmacro def-bfp-narrow (name doc f g)
  ;; an overflow or underflow that traps gives a number of the source's format
  `(defs390 ,name (:since :esa390) (:doc ,doc)
     (bfp-begin ,@(when (= g 4) '(r1 r2)))
     (bfp-modifiers t)
     (bfp-end (bfp-narrow ,f ,g (bfp-rm-of t) (bf-reg ,g r2))
              (if (/= (logand (s390-fev cpu) #x30) 0) (set-bf ,g r1 res) (set-bf ,f r1 res))
              (bfp-xxc))))
(def-bfp-narrow ledbra "Load Rounded (long to short BFP)" 2 3)
(def-bfp-narrow lexbra "Load Rounded (extended to short BFP)" 2 4)
(def-bfp-narrow ldxbra "Load Rounded (extended to long BFP)" 3 4)

(defmacro def-bfp-rint (&rest names)
  `(progn ,@(loop for name in names for f from 2 collect
                  `(defs390 ,name (:since :esa390) (:doc ,(bfp-doc "Load FP Integer" f t))
                     (bfp-begin ,@(when (= f 4) '(r1 r2)))
                     (bfp-modifiers nil)
                     (bfp-end (bfp-integral ,f (bfp-rm-of nil) (bf-reg ,f r2)) (set-bf ,f r1 res) (bfp-xxc))))))
(def-bfp-rint fiebra fidbra fixbra)

(defmacro def-bfp-int (signed bits since from to)
  "CONVERT FROM and CONVERT TO an integer of BITS, for the short, long and extended format"
  `(progn
     ,@(loop for name in from for f from 2 collect
             `(defs390 ,name (:since ,since)
                (:doc ,(format nil "Convert from ~A (~D to ~A BFP)" (if signed "Fixed" "Logical") bits
                               (nth (- f 2) '("short" "long" "extended"))))
                (bfp-begin ,@(when (= f 4) '(r1)))
                (bfp-modifiers t)
                (let* ((v ,(if (= bits 32) '(g32 r2) '(g64 r2))) (s ,(if signed `(bit-at v ,(- bits 1)) 0)))
                  (bfp-end (bfp-from-int ,f (bfp-rm-of t) s (if (= s 1) (wrap ,bits (- v)) v))
                           (set-bf ,f r1 res)
                           (bfp-xxc)))))
     ,@(loop for name in to for f from 2 collect
             `(defs390 ,name (:since ,since)
                (:doc ,(format nil "Convert to ~A (~A BFP to ~D)" (if signed "Fixed" "Logical")
                               (nth (- f 2) '("short" "long" "extended")) bits))
                (bfp-begin ,@(when (= f 4) '(r2)))
                (bfp-modifiers nil)
                (bfp-end (bfp-to-int ,f (bfp-rm-of nil) ,bits ,(if signed 1 0) (bf-reg ,f r2))
                         (progn ,(if (= bits 32) '(set-g32 r1 (wrap 32 res)) '(set-g64 r1 (wrap 64 res)))
                                (set-cc (bit-field res 64 2)))
                         (bfp-xxc))))))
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
            (rm (bfp-mode 0)) (m (m-mode m4)) (nan (bfp-pick-nan ,f a b)) (rem 0) (quo 0) (cc 0))
       (declare (type (unsigned-byte 256) nan rem) (type u128 a b quo) (type u1 sa sb sq) (type u6 rm) (type u3 m) (type u8 cc))
       (cond
         ((/= nan 0) (setq rem nan quo (wrap 128 nan) cc 1))
         ((or (= (bfp-mag ,f a) (bfp-inf ,f)) (= (bfp-mag ,f b) 0)) (setq rem (bfp-invalid ,f) quo (wrap 128 rem) cc 1))
         ((or (= (bfp-mag ,f b) (bfp-inf ,f)) (= (bfp-mag ,f a) 0)) (setq quo (bfp-zero ,f sq) rem (bfp-word a 0)))
         (t
          ;; the significands with their leading one at bit P-1, as if no number were subnormal
          (let* ((fb (bfp-frac-bits ,f)) (p (+ fb 1)) (za (- p (integer-length (bfp-sig ,f a))))
                 (zb (- p (integer-length (bfp-sig ,f b)))) (r (wrap 128 (ash (bfp-sig ,f a) za)))
                 (d (wrap 128 (ash (bfp-sig ,f b) zb))) (ub (- (bfp-unit ,f b) zb)) (e (- (- (bfp-unit ,f a) za) ub))
                 (q 0) (left 0) (inc 0))
            (declare (type s32 za zb ub e left) (type u128 r d q) (type u8 fb p) (type u1 inc))
            (when (< r d) (setq r (wrap 128 (ash r 1)) e (- e 1)))
            ;; E is the quotient's exponent and R/D is 1 to 2: E + 1 bits of quotient, but no more than the precision
            (when (>= e 0)
              (dotimes (k (min (+ e 1) p))
                (when (> k 0) (setq r (wrap 128 (ash r 1)) q (wrap 128 (ash q 1))))
                (when (>= r d) (setq r (wrap 128 (- r d)) q (logior q 1))))
              (setq left (max 0 (- e fb))))
            (cond
              ((and (> left 0) (/= r 0)) (setq cc 2))
              ((and (= left 0) (>= e -1))
               ;; twice the remainder against the divisor; for E -1 the remainder is all of A, halved
               (let ((r2x (if (= e -1) r (wrap 128 (ash r 1)))))
                 (declare (type u128 r2x))
                 (setq inc (bfp-increment m sq (bit-at q 0) (b2i (>= r2x d)) (b2i (not (or (= r2x 0) (= r2x d))))))))
              ((= left 0) (setq inc (bfp-increment m sq 0 0 1))))
            ;; the remainder: of the exact quotient digits, or A less one more divisor
            (setq rem
                  (cond
                    ((< e 0) (if (= inc 1)
                                 (bfp-sum ,f rm sa (bfp-unit ,f a) (bfp-sig ,f a) (logxor sa 1) (bfp-unit ,f b) (bfp-sig ,f b))
                                 (bfp-round ,f rm sa (bfp-unit ,f a) (bfp-sig ,f a) 0)))
                    ((= inc 1) (bfp-round ,f rm (logxor sa 1) ub (wrap 128 (- d r)) 0))
                    ((= r 0) (bfp-word (bfp-zero ,f sa) 0))
                    (t (bfp-round ,f rm sa (+ ub left) r 0))))
            (setq q (wrap 128 (+ q inc)))
            (if (= q 0)
                (setq quo (bfp-zero ,f sq))
                ;; too large a quotient is given divided by 2^192 or 2^1536
                (let* ((over (b2i (> (+ left (integer-length q) -1) ,(if (= f 2) 127 1023)))) (z (- p (integer-length q)))
                       (en (- (+ left (if (= over 1) ,(if (= f 2) -192 -1536) 0)) z)))
                  (declare (type u1 over) (type s32 z en))
                  (setq cc (+ cc over)
                        quo (wrap 128 (bfp-round ,f 0 sq en (wrap 128 (ash q z)) 0))))))))
       (bfp-end rem (progn (set-bf ,f r1 res) (set-bf ,f r3 quo) (set-cc cc))))))
(def-bfp-divint diebr 2 "Divide to Integer (short BFP)")
(def-bfp-divint didbr 3 "Divide to Integer (long BFP)")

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

(defs390 lzxr (:since :esa390) (:doc "Load Zero (extended)") (hfp-xreg r1) (set-bf 4 r1 0))
(defs390 lxr  (:since :esa390) (:doc "Load (extended)") (hfp-xreg r1) (hfp-xreg r2) (set-bf 4 r1 (bf-reg 4 r2)))
(defs390 lpdfr (:since :zarch) (:doc "Load Positive (no CC)") (hfp-reg r1) (hfp-reg r2) (set-f64 r1 (bit-field (f64 r2) 0 63)))
(defs390 lndfr (:since :zarch) (:doc "Load Negative (no CC)") (hfp-reg r1) (hfp-reg r2)
  (set-f64 r1 (logior (f64 r2) #x8000000000000000)))
(defs390 lcdfr (:since :zarch) (:doc "Load Complement (no CC)") (hfp-reg r1) (hfp-reg r2)
  (set-f64 r1 (logxor (f64 r2) #x8000000000000000)))
(defs390 cpsdr (:since :zarch) (:doc "Copy Sign") (hfp-reg r1) (hfp-reg r2) (hfp-reg r3)
  (set-f64 r1 (logior (logand (f64 r3) #x8000000000000000) (bit-field (f64 r2) 0 63))))

;;; ---- BFP and HFP ------------------------------------------------------------

;; CONVERT BFP TO HFP: to a long HFP number, truncated after its 56 bits; what is too large, an infinity and a NaN become
;; the largest number (with plus for a NaN), too small a number a zero, and none of these is an exception: condition
;; code 3 for the first, the sign's for the others ([ZPOP] figure 9-18)
(defmacro def-bfp-hfp (name f doc)
  `(defs390 ,name (:since :esa390) (:doc ,doc)
     (bfp-begin)
     (let* ((x (bf-reg ,f r2)) (s (bfp-sign ,f x)) (cc (if (= s 1) 1 2)) (r 0))
       (declare (type u64 r) (type u8 cc))
       (cond ((= (bfp-mag ,f x) 0) (setq cc 0))
             ((>= (bfp-mag ,f x) (bfp-inf ,f)) (setq s (if (= (bfp-mag ,f x) (bfp-inf ,f)) s 0) cc 3 r #x7FFFFFFFFFFFFFFF))
             (t ;; 16^c with the leading digit not zero: e + 1 = 4 c - n, n 0 to 3 zero bits before the leading one
              (let* ((sig (bfp-sig ,f x)) (e (+ (bfp-unit ,f x) (integer-length sig))) (c (ash (+ e 3) -2)) (n (- (* 4 c) e)))
                (declare (type u128 sig) (type s32 e c n))
                (cond ((> c 63) (setq cc 3 r #x7FFFFFFFFFFFFFFF))
                      ((< c -64) (setq r 0))
                      (t (setq r (wrap 64 (logior (ash (+ c 64) 56) (ash sig (- 56 n (integer-length sig)))))))))))
       (set-f64 r1 (logior (ash s 63) r))
       (set-cc cc))))
(def-bfp-hfp thder 2 "Convert BFP to HFP (short to long)")
(def-bfp-hfp thdr  3 "Convert BFP to HFP (long)")

;; CONVERT HFP TO BFP: M3 0 truncates; no IEEE exception: an underflow is a subnormal or a zero, an overflow the infinity
;; or the largest number that the rounding gives, and condition code 3
(defmacro def-hfp-bfp (name f doc)
  `(defs390 ,name (:since :esa390) (:doc ,doc)
     (bfp-begin)
     (feature-case (:zarch nil) (t (when (= m3 3) (raise :specification))))
     (let* ((x (f64 r2)) (s (bit-at x 63)) (frac (bit-field x 0 56)) (rm (m-mode m3)) (r 0))
       (declare (type (unsigned-byte 256) r) (type u3 rm))
       (setq r (if (= frac 0)
                   (bfp-word (bfp-zero ,f s) 0)
                   (bfp-round ,f (if (= m3 0) 2 rm) s (- (* 4 (- (bit-field x 56 7) 64)) 56) frac 0)))
       (set-bf ,f r1 (wrap 128 r))
       (set-cc (cond ((= frac 0) 0) ((= (bit-at (bfp-flags r) 2) 1) 3) ((= s 1) 1) (t 2))))))
(def-hfp-bfp tbedr 2 "Convert HFP to BFP (long to short)")
(def-hfp-bfp tbdr  3 "Convert HFP to BFP (long)")
