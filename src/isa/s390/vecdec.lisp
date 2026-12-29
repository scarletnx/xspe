;;;; vecdec.lisp - z/Architecture vector packed decimal: arithmetic, shifts, conversions, zoned forms, tests, HFP.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; From [ZPOP] chapter 25 ("Vector Decimal Instructions"). It is the only
;;;; source: QEMU has none of them.
;;;;
;;;; A register holds 31 digits and a sign code, as a 16-byte packed field of
;;;; decimal.lisp does. A magnitude is less than 10^31 < 2^103, so a product
;;;; or a shifted dividend (< 10^62 < 2^206) is one 256-bit integer. A result
;;;; keeps the rightmost digits that its digits count (RDC) names; when more
;;;; were not zero that is a decimal overflow: condition code 3, and after the
;;;; register is written an interruption, unless the program mask's bit or the
;;;; instruction's own mask (IOM) says no (25-6).

(in-package :isa.s390)

;;; ---- Operands and results -------------------------------------------------------

(defmacro dec-data-unless (test) "a general-operand data exception (DXC 0) unless TEST" `(unless ,test (data-exception 0)))

;; the packed operand of FIELD as its magnitude M and its sign NEG; with FORCE one the sign is plus and not checked
(defmacro with-packed ((m neg field force) &body body)
  (let ((v (gensym "V")) (f (gensym "F")))
    `(let* ((,v (vin ,field)) (,f ,force) (,neg (if (= ,f 1) 0 (s390-dec-neg ,v))))
       (declare (type (unsigned-byte 128) ,v) (type (unsigned-byte 1) ,f ,neg) (ignorable ,neg))
       (dec-data-unless (= (s390-dec-valid (if (= ,f 1) (logior ,v 15) ,v) 16) 1))
       (let ((,m (s390-dec-mag ,v 16)))
         (declare (type (unsigned-byte 128) ,m))
         ,@body))))

;; the field of the overflow mask and the digits count: bits 1-2 and a count of zero are specification exceptions
(defmacro check-rdc () '(spec-unless (and (= (logand i5 #x60) 0) (/= (logand i5 31) 0))))

(defun vdec-pack (m neg plus rdc)
  "the packed number of the low RDC digits of M with the sign NEG: bits 0-127; bits 128-129 the condition code, bit
   130 an overflow. PLUS makes the sign code F; a zero is plus"
  (declare (type (unsigned-byte 256) m) (type (unsigned-byte 1) neg plus) (type (unsigned-byte 5) rdc))
  (let* ((limit (s390-pow10 rdc)) (ovf (b2i (>= m limit))) (r (wrap 128 (rem m limit))) (minus (logand neg (- 1 plus)))
         (sign (cond ((= plus 1) 15) ((or (= r 0) (= minus 0)) 12) (t 13)))
         (cc (cond ((= ovf 1) 3) ((= r 0) 0) ((= minus 1) 1) (t 2))))
    (declare (type (unsigned-byte 128) limit r) (type (unsigned-byte 1) ovf minus) (type (unsigned-byte 4) sign)
             (type (unsigned-byte 2) cc))
    (logior (logior (logand (s390-dec-pack r 0 16) (logxor (ones 128) 15)) sign) (wrap 256 (ash cc 128))
            (wrap 256 (ash ovf 130)))))

(defmacro put-packed (word iom &key set-cc)
  "WORD, VDEC-PACK's, into V1; with SET-CC one its condition code; then the overflow"
  `(let ((w ,word))
     (declare (type (unsigned-byte 256) w))
     (vout r1 w)
     (when (= ,set-cc 1) (set-cc (bit-field w 128 2)))
     (when (and (= (bit-at w 130) 1) (= ,iom 0)) (dec-overflow-trap))))

;;; ---- Add to remainder ---------------------------------------------------------------

;; M5: P2 (8) and P3 (4) force the operands plus, P1 (2) the result, CS (1) sets the condition code
(defmacro def-dec-arith (name doc (m neg) &key (rdc '(logand i5 31)) (check '(check-rdc)) divide)
  "NAME: M and NEG of M2, S2 and M3, S3. DIVIDE: a zero divisor is a decimal-divide exception, whatever the dividend"
  `(def-vector ,name ,doc
     ,check
     ,(if divide
          `(with-packed (m3 s3 r3 (bit-at m5 2))
             (when (= m3 0) (raise :decimal-divide))
             (with-packed (m2 s2 r2 (bit-at m5 3))
               (put-packed (vdec-pack ,m ,neg (bit-at m5 1) ,rdc) (bit-at i5 7) :set-cc (bit-at m5 0))))
          `(with-packed (m2 s2 r2 (bit-at m5 3))
             (with-packed (m3 s3 r3 (bit-at m5 2))
               (put-packed (vdec-pack ,m ,neg (bit-at m5 1) ,rdc) (bit-at i5 7) :set-cc (bit-at m5 0)))))))
(defmacro signed-sum-m (s3) `(if (= s2 ,s3) (+ m2 m3) (if (>= m2 m3) (- m2 m3) (- m3 m2))))
(defmacro signed-sum-s (s3) `(if (or (= s2 ,s3) (>= m2 m3)) s2 ,s3))
(def-dec-arith vap "Vector Add Decimal" ((signed-sum-m s3) (signed-sum-s s3)))
(def-dec-arith vsp "Vector Subtract Decimal" ((signed-sum-m (- 1 s3)) (signed-sum-s (- 1 s3))))
(def-dec-arith vmp "Vector Multiply Decimal" ((wrap 256 (* m2 m3)) (logxor s2 s3)))
(def-dec-arith vdp "Vector Divide Decimal" ((floor m2 m3) (logxor s2 s3)) :divide t)
(def-dec-arith vrp "Vector Remainder Decimal" ((rem m2 m3) s2) :divide t)
;; the product shifted right, or the dividend left, by the digits I5 names; all 31 digits are the result's
(def-dec-arith vmsp "Vector Multiply and Shift Decimal"
  ((floor (wrap 256 (* m2 m3)) (s390-pow10 (logand i5 31))) (logxor s2 s3))
  :rdc 31 :check (spec-unless (= (logand i5 #x60) 0)))
(def-dec-arith vsdp "Vector Shift and Divide Decimal"
  ((floor (wrap 256 (* m2 (s390-pow10 (logand i5 31)))) m3) (logxor s2 s3))
  :rdc 31 :check (spec-unless (= (logand i5 #x60) 0)) :divide t)

(def-vector vcp "Vector Compare Decimal"
  (with-packed (m1 s1 r2 (bit-at m5 3))
    (with-packed (m2 s2 r3 (bit-at m5 2))
      (set-cc (cond ((and (= m1 m2) (or (= s1 s2) (= m1 0))) 0)
                    ((/= s1 s2) (if (= s1 1) 1 2))
                    ((= (b2i (< m1 m2)) s1) 2)
                    (t 1))))))

;;; ---- Shift and round ---------------------------------------------------------------------

(defun vdec-shift (m n five)
  "M shifted N digits, left when N is positive; to the right with 5 (FIVE one) added to the leftmost digit lost"
  (declare (type (unsigned-byte 128) m) (type (signed-byte 8) n) (type (unsigned-byte 1) five))
  (cond ((>= n 0) (wrap 256 (* m (s390-pow10 (min n 31)))))
        (t (let ((k (min (- n) 32)))
             (declare (type (unsigned-byte 6) k))
             (wrap 256 (floor (+ m (if (= five 1) (* 5 (s390-pow10 (- k 1))) 0)) (s390-pow10 k)))))))
(def-vector vsrp "Vector Shift and Round Decimal"
  (check-rdc)
  (with-packed (m s r2 (bit-at m5 3))
    (put-packed (vdec-pack (vdec-shift m (sext 7 (logand i3 127)) (bit-at i3 7)) s (bit-at m5 1) (logand i5 31))
                (bit-at i5 7) :set-cc (bit-at m5 0))))
(def-vector vsrpr "Vector Shift and Round Decimal Register"
  (spec-unless (and (= (bit-at i5 5) 0) (/= (logand i5 31) 0)))
  (with-packed (m s r2 (bit-at m5 3))
    (put-packed (vdec-pack (vdec-shift m (sext 8 (el 8 (vin r3) 7)) (bit-at i5 6)) s (bit-at m5 1) (logand i5 31))
                (bit-at i5 7) :set-cc (bit-at m5 0))))

;;; ---- Binary --------------------------------------------------------------------------------

;; M5: P2 (8), LB (2) an unsigned result and the sign checked but plus, CS (1); M6: IOM (8), ORC (4) a zero for an
;; overflow in place of the low bits
(defmacro def-dec-to-binary (name doc w write)
  `(def-vector ,name ,doc
     (with-packed (m s r2 (bit-at m5 3))
       (let* ((lb (bit-at m5 1)) (neg (logand s (- 1 lb)))
              (ovf (b2i (> m (cond ((= lb 1) (ones ,w)) ((= neg 1) (ash 1 ,(1- w))) (t (- (ash 1 ,(1- w)) 1))))))
              (x (if (and (= ovf 1) (= (bit-at m6 2) 1)) 0 (wrap ,w (if (= neg 1) (- 0 m) m)))))
         (declare (type (unsigned-byte 1) lb neg ovf) (type (unsigned-byte ,w) x))
         (,write r1 x)
         (when (= (bit-at m5 0) 1) (set-cc (* 3 ovf)))
         (when (and (= ovf 1) (= (bit-at m6 3) 0) (/= (logand (s390-pm cpu) 8) 0)) (raise :overflow))))))
(def-dec-to-binary vcvb "Vector Convert to Binary (32)" 32 set-g32)
(def-dec-to-binary vcvbg "Vector Convert to Binary (64)" 64 set-g64)
(def-vector vcvbq "Vector Convert to Binary (128)"
  (with-packed (m s r2 (bit-at m5 3))
    (vout r1 (if (and (= s 1) (= (bit-at m5 1) 0)) (- 0 m) m))))

;; M5: LB (8) an unsigned source, P1 (2), CS (1); condition code 0, or 3 for an overflow
(defmacro def-binary-to-dec (name doc w source)
  `(def-vector ,name ,doc
     (check-rdc)
     (let* ((x ,source) (neg (logand (bit-at x ,(1- w)) (- 1 (bit-at m5 3)))) (m (if (= neg 1) (wrap ,w (- 0 x)) x)))
       (declare (type (unsigned-byte ,w) x m) (type (unsigned-byte 1) neg))
       (let ((p (vdec-pack m neg (bit-at m5 1) (logand i5 31))))
         (declare (type (unsigned-byte 256) p))
         (when (= (bit-at m5 0) 1) (set-cc (* 3 (bit-at p 130))))
         (put-packed p (bit-at i5 7) :set-cc 0)))))
(def-binary-to-dec vcvd "Vector Convert to Decimal (32)" 32 (g32 r2))
(def-binary-to-dec vcvdg "Vector Convert to Decimal (64)" 64 (g64 r2))
(def-binary-to-dec vcvdq "Vector Convert to Decimal (128)" 128 (vin r2))

;;; ---- Signs, immediates, zoned ---------------------------------------------------------------------

(defun vdec-digits (v n)
  "1 when the low N nibbles of V are digits"
  (declare (type (unsigned-byte 128) v) (type (unsigned-byte 6) n))
  (let ((ok 1))
    (declare (type (unsigned-byte 1) ok))
    (dotimes (k n) (when (> (logand (ash v (- (* 4 k))) 15) 9) (setq ok 0)))
    ok))
(defmacro minus-code (s) "1 for the sign codes B and D" `(b2i (or (= ,s 11) (= ,s 13))))
(defmacro nibbles (n) "ones in the low N nibbles" `(- (wrap 129 (ash 1 (* 4 ,n))) 1))

(def-vector vlip "Vector Load Immediate Decimal"
  (dec-data-unless (= (vdec-digits i2 4) 1))
  (vout r1 (logior (ash i2 (+ 4 (* 4 (logand m7 7)))) (if (= (bit-at m7 3) 1) 13 12))))

;; Figure 25-4. I3: NV (80 hex) no validation, NZ (40) a negative zero may stay, PS (10) the sign as it is, SO (0C)
;; maintain, complement, plus or minus, PC (02) F for plus, SV (01) the sign checked though it is forced. The nibbles
;; are kept as they are when they are not checked
(def-vector vpsop "Vector Perform Sign Operation Decimal"
  (check-rdc)
  (let* ((v (vin r2)) (s (wrap 4 v)) (rdc (logand i5 31)) (so (bit-field i3 2 2)) (nv (bit-at i3 7)) (nz (bit-at i3 6))
         (d (logand (ash v -4) (nibbles rdc))) (ovf (b2i (/= d (ash v -4))))
         (plus (if (= (bit-at i3 1) 1) 15 12)) (bad (b2i (< s 10))) (minus (minus-code s)))
    (declare (type (unsigned-byte 128) v d) (type (unsigned-byte 4) s plus) (type (unsigned-byte 5) rdc)
             (type (unsigned-byte 1) nv nz ovf bad minus) (type (unsigned-byte 2) so))
    (dec-data-unless (or (= nv 1) (= (vdec-digits (ash v -4) 31) 1)))
    (dec-data-unless (or (= bad 0) (case so (0 (= nv 1)) (1 nil) (t (= (bit-at i3 0) 0)))))
    (let ((r (cond ((and (= so 0) (or (= (bit-at i3 4) 1) (= bad 1))) s)
                   ;; plus wanted, or a zero that may not be negative
                   ((= (case so (0 minus) (1 (- 1 minus)) (2 0) (t 1)) 0) plus)
                   ((and (= d 0) (= nz 0)) plus)
                   (t 13))))
      (declare (type (unsigned-byte 4) r))
      (vout r1 (logior (ash d 4) r))
      (when (= (bit-at m5 0) 1) (set-cc (cond ((= ovf 1) 3) ((= d 0) 0) ((= (minus-code r) 1) 1) (t 2))))
      (when (and (= ovf 1) (= (bit-at i5 7) 0)) (dec-overflow-trap)))))

;; the digits are the low nibbles of the bytes, the sign the zone of the last; nothing is checked
(def-vector vpkz "Vector Pack Zoned"
  (spec-unless (<= i2 30))
  (let ((a (ea-bd b1 d1)) (n (+ i2 1)) (d 0) (z 0))
    (declare (type (unsigned-byte 128) d) (type (unsigned-byte 8) z) (type (unsigned-byte 6) n))
    (probe-fetch a n)
    (dotimes (k n)
      (setq z (mem 8 (dec-addr a k)) d (wrap 128 (logior (ash d 4) (logand z 15)))))
    (vout r4 (logior (wrap 128 (ash d 4)) (ash z -4)))))
(def-vector vupkz "Vector Unpack Zoned"
  (spec-unless (<= i2 30))
  (let ((a (ea-bd b1 d1)) (n (+ i2 1)) (v (vin r4)))
    (declare (type (unsigned-byte 128) v) (type (unsigned-byte 6) n))
    (probe-store a n)
    (dotimes (k n)
      (set-mem 8 (dec-addr a (- (- n 1) k)) (logior (if (= k 0) (ash (logand v 15) 4) #xF0)
                                                     (logand (ash v (- (+ 4 (* 4 k)))) 15))))))

;; M5 (M3): NSV (8) the sign not checked, NV (4) nothing checked, P1 (2)
(defmacro check-zoned (digits sign)
  `(dec-data-unless (or (= (bit-at m5 2) 1) (and ,digits (or (= (bit-at m5 3) 1) ,sign)))))
(def-vector vpkzr "Vector Pack Zoned Register"
  (check-rdc)
  (let* ((a (vin r2)) (b (vin r3)) (d 0) (z (wrap 4 (ash b -4))) (rdc (logand i5 31)))
    (declare (type (unsigned-byte 128) a b d) (type (unsigned-byte 4) z) (type (unsigned-byte 5) rdc))
    (dotimes (k 32) (setq d (wrap 128 (logior (ash d 4) (logand (el2 8 a b k) 15)))))
    (let* ((good (vdec-digits d 32)) (signed (b2i (>= z 10))) (r (logand d (nibbles rdc))) (ovf (b2i (/= r d)))
           (sign (if (= (bit-at m5 1) 1) 15 z)))
      (declare (type (unsigned-byte 1) good signed ovf) (type (unsigned-byte 128) r) (type (unsigned-byte 4) sign))
      (check-zoned (= good 1) (= signed 1))
      (vout r1 (logior (ash r 4) sign))
      (when (= (bit-at m5 0) 1)
        (set-cc (cond ((or (= ovf 1) (= good 0) (= signed 0)) 3) ((= r 0) 0) ((= (minus-code sign) 1) 1) (t 2))))
      (when (and (= ovf 1) (= (bit-at i5 7) 0)) (dec-overflow-trap)))))
(defmacro def-unpack-zoned (name doc value)
  `(def-vector ,name ,doc
     (let ((v (vin r2)))
       (declare (type (unsigned-byte 128) v))
       (check-zoned (= (vdec-digits (ash v -4) 31) 1) (>= (logand v 15) 10))
       (vout r1 ,value))))
(def-unpack-zoned vupkzh "Vector Unpack Zoned High"
  (vlanes-be 8 (i) (logior #xF0 (logand (ash v (- (- 128 (* 4 i)))) 15))))
(def-unpack-zoned vupkzl "Vector Unpack Zoned Low"
  (vlanes-be 8 (i) (logior (if (= i 15) (if (= (bit-at m5 1) 1) #xF0 (ash (logand v 15) 4)) #xF0)
                           (logand (ash v (- (- 64 (* 4 i)))) 15))))

;;; ---- Counts and tests -------------------------------------------------------------------------------

;; M5: NV (4), NZ (2) a negative zero counts as negative, CS (1)
(def-vector vclzdp "Vector Count Leading Zero Digits"
  (let* ((v (vin r2)) (good (s390-dec-valid v 16)) (d (ash v -4)))
    (declare (type (unsigned-byte 128) v d) (type (unsigned-byte 1) good))
    (dec-data-unless (or (= (bit-at m5 2) 1) (= good 1)))
    (vout r1 (ash (- (ash (clz 128 d) -2) 1) 64))
    (when (= (bit-at m5 0) 1)
      (set-cc (cond ((= good 0) 3)
                    ((and (= d 0) (or (= (bit-at m5 1) 0) (= (s390-dec-neg v) 0))) 0)
                    ((= (s390-dec-neg v) 1) 1)
                    (t 2))))))

(defun vdec-sign-code-ok (s stc zero)
  "figures 25-5 and 25-8: 1 when S is a sign code by the sign-test control STC, ZERO one when all digits are zero"
  (declare (type (unsigned-byte 4) s) (type (unsigned-byte 3) stc) (type (unsigned-byte 1) zero))
  (let ((minus (minus-code s)))
    (declare (type (unsigned-byte 1) minus))
    (b2i (and (case stc
                ((0 1) (>= s 10))
                ((2 3) (or (= s 12) (= s 13)))
                ((4 5) (= s 15))
                (t (or (= s 12) (= s 13) (= s 15))))
              ;; the odd controls take no minus with a zero
              (or (= (logand stc 1) 0) (= zero 0) (= minus 0))))))

;; condition code: 1 for an invalid sign, 2 for an invalid digit, 3 for both
(def-vector vtp "Vector Test Decimal"
  (let* ((v (vin r2)) (enhanced (bit-at u16 15)) (n (if (= enhanced 1) (logand u16 31) 31)) (stc (bit-field u16 5 3))
         (d (logand (ash v -4) (nibbles n)))
         (good (logand (vdec-digits d 31)
                       (- 1 (logand enhanced (bit-at u16 14) (b2i (and (> n 0) (= (logand n 1) 0)
                                                                      (/= (logand (ash v (- (+ 4 (* 4 n)))) 15) 0)))))))
         (zero (b2i (and (= d 0) (> n 0)))))
    (declare (type (unsigned-byte 128) v d) (type (unsigned-byte 1) enhanced good zero) (type (unsigned-byte 5) n)
             (type (unsigned-byte 3) stc))
    (set-cc (+ (* 2 (- 1 good)) (- 1 (vdec-sign-code-ok (wrap 4 v) (if (= enhanced 1) stc 0) zero))))))

;; I3: SSC (4000 hex) the sign is a byte of its own, 4E or 60; LS (2000) it leads; bits 3-7 (DSC) the rightmost bytes
;; that may not be spaces, when the sign is in the last digit's zone; bits 8-10 the sign test; bits 11-15 the digits.
;; For a separate sign the sign tests other than 2 and 3 are reserved: they are taken as those, by their last bit
(defun vdec-test-zoned (a b i3)
  (declare (type (unsigned-byte 128) a b) (type (unsigned-byte 16) i3))
  (let* ((n (logand i3 31)) (separate (bit-at i3 14)) (leading (bit-at i3 13)) (len (+ n separate))
         (sign-at (if (= leading 1) (- len 1) 0)) (code 0) (good 1) (zero 1))
    (declare (type (unsigned-byte 6) n len sign-at) (type (unsigned-byte 1) separate leading good zero)
             (type (unsigned-byte 8) code))
    (dotimes (k len)                       ; the bytes from the right
      (let* ((c (wrap 8 (if (< k 16) (ash b (- (* 8 k))) (ash a (- (* 8 (- k 16))))))) (d (logand c 15)))
        (declare (type (unsigned-byte 8) c) (type (unsigned-byte 4) d))
        (when (= k sign-at) (setq code c))
        ;; a separate sign has no digit; the digit with the sign has any zone; another byte is F0 to F9, or a space
        (cond ((and (= k sign-at) (= separate 1)) nil)
              ((or (= k sign-at) (= (ash c -4) 15))
               (when (> d 9) (setq good 0))
               (when (/= d 0) (setq zero 0)))
              ((and (= c #x40) (= separate 0) (= leading 0) (>= k (bit-field i3 8 5))) (setq zero 0))
              (t (setq good 0 zero 0)))))
    (+ (* 2 (- 1 good))
       (- 1 (if (= separate 1)
                (b2i (or (= code #x4E) (and (= code #x60) (= (logand zero (bit-at i3 5)) 0))))
                (vdec-sign-code-ok (ash code -4) (bit-field i3 5 3) zero))))))
(def-vector vtz "Vector Test Zoned"
  (spec-unless (/= (logand u16 31) 0))
  (set-cc (vdec-test-zoned (vin r2) (vin r3) u16)))

;;; ---- Hexadecimal floating point ------------------------------------------------------------------------

(defun vdec-hfp (m neg fmt round)
  "the HFP number, normalized, of the integer M < 2^128: 6, 14 or 28 hexadecimal digits for FMT 2, 3 and 4, truncated
   or with ROUND half of the last place added; in the leftmost bits of 128. A zero is a true zero"
  (declare (type (unsigned-byte 128) m) (type (unsigned-byte 1) neg round) (type (unsigned-byte 4) fmt))
  (if (= m 0)
      0
      (let* ((digits (case fmt (2 6) (3 14) (t 28))) (h (ash (+ (integer-length m) 3) -2)) (f 0))
        (declare (type (unsigned-byte 6) digits h) (type (unsigned-byte 128) f))
        (cond ((<= h digits) (setq f (wrap 128 (ash m (* 4 (- digits h))))))
              (t (let ((s (* 4 (- h digits))))
                   (declare (type (unsigned-byte 8) s))
                   (setq f (wrap 128 (ash (+ m (if (= round 1) (wrap 128 (ash 8 (- s 4))) 0)) (- s))))
                   (when (= (ash f (- (* 4 digits))) 1) (setq f (ash f -4) h (+ h 1))))))
        (let ((top (logior (ash neg 7) (+ 64 h))))
          (declare (type (unsigned-byte 8) top))
          (case fmt
            (2 (logior (wrap 128 (ash top 120)) (wrap 128 (ash f 96))))
            (3 (logior (wrap 128 (ash top 120)) (wrap 128 (ash f 64))))
            ;; the low part has the characteristic less 14
            (t (logior (wrap 128 (ash top 120)) (wrap 128 (ash (ash f -56) 64)) (ash (- top 14) 56) (wrap 56 f))))))))

;; byte 7 of V3 scales by a power of ten, less than 8 (otherwise unpredictable: its rightmost bits)
(defmacro scaled-packed (m) `(wrap 128 (* ,m (s390-pow10 (logand (el 8 (vin r3) 7) 7)))))
(def-vector vschp "Decimal Scale and Convert to HFP"
  (spec-unless (and (>= m7 2) (<= m7 4)))
  (with-packed (m s r2 0)
    (vout r1 (vdec-hfp (scaled-packed m) s m7 (bit-at m5 0)))))
(def-vector vscshp "Decimal Scale and Convert and Split to HFP"
  (with-packed (m s r2 0)
    (let* ((x (scaled-packed m)) (h (ash (+ (integer-length x) 3) -2))
           (rest (if (<= h 6) 0 (logand x (- (ash 1 (* 4 (- h 6))) 1)))))
      (declare (type (unsigned-byte 128) x rest) (type (unsigned-byte 6) h))
      (vout r1 (logior (vdec-hfp x s 2 0) (ash (vdec-hfp rest s 3 0) -64))))))

(defun vdec-from-hfp (v k round)
  "the integer nearest, or truncated, to the extended HFP number V by 10^K, modulo 10^31"
  (declare (type (unsigned-byte 128) v) (type (unsigned-byte 5) k) (type (unsigned-byte 1) round))
  (let* ((f (logior (wrap 112 (ash (wrap 56 (ash v -64)) 56)) (wrap 56 v))) (e (- (* 4 (bit-field v 120 7)) 368))
         (limit (s390-pow10 31)))
    (declare (type (unsigned-byte 128) f limit) (type (signed-byte 12) e))
    (cond ((>= e 0)
           (let ((r (rem f limit)))
             (declare (type (unsigned-byte 128) r))
             (dotimes (i (ash e -2)) (setq r (rem (wrap 128 (* r 16)) limit)))
             (wrap 128 (rem (wrap 256 (* r (s390-pow10 k))) limit))))
          ((< e -255) 0)
          (t (let ((n (wrap 256 (* f (s390-pow10 k)))))
               (declare (type (unsigned-byte 256) n))
               (wrap 128 (rem (wrap 256 (+ (ash n e) (if (= round 1) (logand (ash n (+ e 1)) 1) 0))) limit)))))))
;; the sign stays with a zero; digits to the left of the 31 are lost without an exception
(def-vector vcsph "Vector Convert HFP to Scaled Decimal"
  (let ((v (vin r2)))
    (declare (type (unsigned-byte 128) v))
    (vout r1 (s390-dec-pack (vdec-from-hfp v (logand (el 8 (vin r3) 7) 31) (bit-at m5 0)) (bit-at v 127) 16))))
