;;;; dsp.lisp - TI C64x / C64x+ complex, dot-product, rounding, Galois-field and bit-shuffle instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Each body follows the Execution section of its instruction in [TIC6X-CPU] chapter 3
;;;; (SPRUFE8B). An intermediate sum is exact in 64 bits, so the saturation and the
;;;; rounding are those of the manual's formula and never of the host's arithmetic.

(in-package :isa.c6x)

(defmacro def2 (name doc (a b) &body body)
  "An instruction of two 32-bit sources: A is src1, B is src2 with its cross path."
  `(defc6x ,name (:doc ,doc)
     (let ((,a (rf s src1)) (,b (rf (xside s x) src2)))
       (declare (type (unsigned-byte 32) ,a ,b))
       ,@body)))

(defmacro sat32! (form)
  "FORM saturated to a signed 32-bit word; the unit's saturation flag is set when it saturates."
  `(let ((sum ,form))
     (declare (type (signed-byte 64) sum))
     (when (= (c6x-s32-sat-p sum) 1) (set-sat!))
     (the (unsigned-byte 32) (c6x-s32-sat-val sum))))

(defmacro sat40! (form)
  "FORM saturated to a signed 40-bit long; the unit's saturation flag is set when it saturates."
  `(let ((sum ,form))
     (declare (type (signed-byte 64) sum))
     (cond ((> sum #x7FFFFFFFFF) (set-sat!) (the (unsigned-byte 64) #x7FFFFFFFFF))
           ((< sum (- #x8000000000)) (set-sat!) (the (unsigned-byte 64) #x8000000000))
           (t (wrap 64 sum)))))

(defmacro pair (hi lo)
  "The register pair HI:LO as one 64-bit value."
  `(logior (the (unsigned-byte 64) ,lo) (ash (the (unsigned-byte 64) ,hi) 32)))

(defmacro pack16 (hi lo)
  `(logior (ash (the (unsigned-byte 32) ,hi) 16) (the (unsigned-byte 32) ,lo)))

(defmacro lo16 (v) `(c6x-half-s ,v 0))
(defmacro hi16 (v) `(c6x-half-s ,v 1))
(defmacro msb16 (v) `(ldb (byte 16 16) (the (unsigned-byte 32) ,v)))

;;; ---- 40-bit forms of SADD, SSUB and NORM ----

(defc6x sadd.l_xsi_sl_sl (:doc "sadd.L xsrc1, src2_40, dst40")
  (set-rf40! s dst (sat40! (+ (sext 32 (rf (xside s x) src1)) (c6x-sext40 (rf40 s src2))))))
(defc6x sadd.l_s5_sl_sl (:doc "sadd.L scst5, src2_40, dst40")
  (set-rf40! s dst (sat40! (+ (sext 5 src1) (c6x-sext40 (rf40 s src2))))))
(defc6x ssub.l_s5_sl_sl (:doc "ssub.L scst5, src2_40, dst40")
  (set-rf40! s dst (sat40! (- (sext 5 src1) (c6x-sext40 (rf40 s src2))))))

(defun c6x-norm40 (u)
  "Redundant sign bits of the 40-bit long U (0..39)."
  (declare (type (unsigned-byte 64) u))
  (let* ((sign (ldb (byte 1 39) u)) (i 0))
    (declare (type (unsigned-byte 32) i))
    (loop while (and (< i 39) (= (logand (ash u (- (- 38 i))) 1) sign)) do
      (setq i (+ i 1)))
    i))
(defc6x norm.l_sl_ui (:doc "norm.L src2_40, dst")
  (set-rf! s dst (c6x-norm40 (rf40 s src2))))

;;; ---- Complex multiplies ----

(defmacro cmpy-im (a b) `(+ (* (lo16 ,a) (hi16 ,b)) (* (hi16 ,a) (lo16 ,b))))
(defmacro cmpy-re (a b) `(- (* (hi16 ,a) (hi16 ,b)) (* (lo16 ,a) (lo16 ,b))))

(def2 cmpy.m "cmpy.M src1, xsrc2, dst64" (a b)
  (let ((e (sat32! (cmpy-im a b))))
    (set-rf64! s dst (pair (wrap 32 (cmpy-re a b)) e))))
(def2 cmpyr.m "cmpyr.M src1, xsrc2, dst" (a b)
  (let* ((e (sat32! (+ (sext 32 (sat32! (cmpy-im a b))) #x8000)))
         (o (sat32! (+ (sext 32 (sat32! (cmpy-re a b))) #x8000))))
    (set-rf! s dst (pack16 (msb16 o) (msb16 e)))))
(def2 cmpyr1.m "cmpyr1.M src1, xsrc2, dst" (a b)
  (let* ((e (sat32! (ash (+ (sext 32 (sat32! (cmpy-im a b))) #x4000) 1)))
         (o (sat32! (ash (+ (sext 32 (sat32! (cmpy-re a b))) #x4000) 1))))
    (set-rf! s dst (pack16 (msb16 o) (msb16 e)))))

;;; ---- Double dot products ----

(def2 ddotp4.m "ddotp4.M src1, xsrc2, dst64" (a b)
  (set-rf64! s dst
             (pair (wrap 32 (+ (* (hi16 a) (sext 8 (ldb (byte 8 24) b))) (* (lo16 a) (sext 8 (ldb (byte 8 16) b)))))
                   (wrap 32 (+ (* (hi16 a) (sext 8 (ldb (byte 8 8) b))) (* (lo16 a) (sext 8 (ldb (byte 8 0) b))))))))

(defmacro defddotp (name doc (o e c) hi lo)
  "HI and LO are the two exact sums over the halves of the pair O:E and of C; NAME packs them
   as a pair, or rounds them into halfwords when the mnemonic ends in R."
  (let ((round (search "2R" (symbol-name name))))
    `(defc6x ,name (:doc ,doc)
       (let* ((p (rf64 s src1)) (,c (rf (xside s x) src2))
              (,o (ldb (byte 32 32) p)) (,e (ldb (byte 32 0) p))
              (l (sat32! ,(if round `(+ ,lo #x8000) lo)))
              (h (sat32! ,(if round `(+ ,hi #x8000) hi))))
         ,(if round
              `(set-rf! s dst (pack16 (msb16 h) (msb16 l)))
              `(set-rf64! s dst (pair h l)))))))

(defddotp ddotph2.m "ddotph2.M src1_64, xsrc2, dst64" (o e c)
  (+ (* (hi16 o) (hi16 c)) (* (lo16 o) (lo16 c)))
  (+ (* (lo16 o) (hi16 c)) (* (hi16 e) (lo16 c))))
(defddotp ddotph2r.m "ddotph2r.M src1_64, xsrc2, dst" (o e c)
  (+ (* (hi16 o) (hi16 c)) (* (lo16 o) (lo16 c)))
  (+ (* (lo16 o) (hi16 c)) (* (hi16 e) (lo16 c))))
(defddotp ddotpl2.m "ddotpl2.M src1_64, xsrc2, dst64" (o e c)
  (+ (* (lo16 o) (hi16 c)) (* (hi16 e) (lo16 c)))
  (+ (* (hi16 e) (hi16 c)) (* (lo16 e) (lo16 c))))
(defddotp ddotpl2r.m "ddotpl2r.M src1_64, xsrc2, dst" (o e c)
  (+ (* (lo16 o) (hi16 c)) (* (hi16 e) (lo16 c)))
  (+ (* (hi16 e) (hi16 c)) (* (lo16 e) (lo16 c))))

;; The sum has 33 bits; the shift is arithmetic, so the word is its sign extension.
(def2 dotprsu2.m "dotprsu2.M src1, xsrc2, dst" (a b)
  (set-rf! s dst (wrap 32 (ash (+ (* (hi16 a) (c6x-half-u b 1)) (* (lo16 a) (c6x-half-u b 0)) #x8000) -16))))
(def2 dotpnrsu2.m "dotpnrsu2.M src1, xsrc2, dst" (a b)
  (set-rf! s dst (wrap 32 (ash (+ (- (* (hi16 a) (c6x-half-u b 1)) (* (lo16 a) (c6x-half-u b 0))) #x8000) -16))))

;;; ---- 16x32, packed 8-bit and doubled multiplies ----

(def2 mpyhi.m "mpyhi.M src1, xsrc2, dst64" (a b)
  (set-rf64! s dst (wrap 64 (* (hi16 a) (sext 32 b)))))
(def2 mpyli.m "mpyli.M src1, xsrc2, dst64" (a b)
  (set-rf64! s dst (wrap 64 (* (lo16 a) (sext 32 b)))))

(defmacro round15 (h b) `(wrap 32 (ash (+ (* ,h (sext 32 ,b)) #x4000) -15)))
(def2 mpyhir.m "mpyhir.M src1, xsrc2, dst" (a b) (set-rf! s dst (round15 (hi16 a) b)))
(def2 mpylir.m "mpylir.M src1, xsrc2, dst" (a b) (set-rf! s dst (round15 (lo16 a) b)))

(defmacro round15-sat! (h b)
  "ROUND15, saturated for the one product that does not fit: 8000h by 8000 0000h."
  `(let ((f ,h))
     (declare (type (signed-byte 64) f))
     (if (and (= f -32768) (= ,b #x80000000))
         (progn (set-sat!) (the (unsigned-byte 32) #x7FFFFFFF))
         (round15 f ,b))))
(def2 mpy2ir.m "mpy2ir.M src1, xsrc2, dst64" (a b)
  (let* ((e (round15-sat! (lo16 a) b))
         (o (round15-sat! (hi16 a) b)))
    (set-rf64! s dst (pair o e))))

(defmacro mul4-half (a b ext pos)
  "The products of bytes POS+1 and POS of A, extended by EXT, with B's unsigned bytes: two halfwords."
  `(pack16 (logand (wrap 32 (* (,ext 8 (ldb (byte 8 ,(+ pos 8)) ,a)) (ldb (byte 8 ,(+ pos 8)) ,b))) #xFFFF)
           (logand (wrap 32 (* (,ext 8 (ldb (byte 8 ,pos) ,a)) (ldb (byte 8 ,pos) ,b))) #xFFFF)))
(def2 mpysu4.m "mpysu4.M src1, xsrc2, dst64" (a b)
  (set-rf64! s dst (pair (mul4-half a b sext 16) (mul4-half a b sext 0))))
(def2 mpyu4.m "mpyu4.M src1, xsrc2, dst64" (a b)
  (set-rf64! s dst (pair (mul4-half a b wrap 16) (mul4-half a b wrap 0))))

(def2 smpy2.m "smpy2.M src1, xsrc2, dst64" (a b)
  (let* ((e (sat32! (* 2 (lo16 a) (lo16 b))))
         (o (sat32! (* 2 (hi16 a) (hi16 b)))))
    (set-rf64! s dst (pair o e))))

;;; ---- Galois-field multiplies ----

(defun c6x-gmpy32 (a b poly)
  "A by the nine low bits of B, reduced by the 32-bit polynomial POLY [TIC6X-CPU] GMPY."
  (declare (type (unsigned-byte 32) a b poly))
  (let ((pp 0) (i 8))
    (declare (type (unsigned-byte 32) pp i))
    (loop while (> i 0) do
      (when (/= (logand (ash b (- i)) 1) 0) (setq pp (logxor pp a)))
      (setq pp (logxor (wrap 32 (ash pp 1)) (if (>= pp #x80000000) poly 0)))
      (setq i (- i 1)))
    (if (/= (logand b 1) 0) (logxor pp a) pp)))

(defun c6x-gmpy8 (a b poly)
  "The product of the bytes A and B in GF(2^8) with the generator x^8 + POLY."
  (declare (type (unsigned-byte 32) a b poly))
  (let ((pp 0) (i 8))
    (declare (type (unsigned-byte 32) pp i))
    (loop while (> i 0) do
      (setq i (- i 1))
      (setq pp (logxor (logand (ash pp 1) #xFF) (if (>= pp #x80) poly 0)))
      (when (/= (logand (ash b (- i)) 1) 0) (setq pp (logxor pp a))))
    pp))

(defc6x gmpy.m (:doc "gmpy.M src1, src2, dst (polynomial in GPLYA or GPLYB)")
  (set-rf! s dst (c6x-gmpy32 (rf s src1) (rf s src2) (reg cr (+ +cr-gplya+ s)))))
(def2 xormpy.m "xormpy.M src1, xsrc2, dst" (a b)
  (set-rf! s dst (c6x-gmpy32 a b 0)))
(def2 gmpy4.m "gmpy4.M src1, xsrc2, dst (field in GFPGFR)" (a b)
  (let* ((field (reg cr +cr-gfpgfr+)) (poly (ldb (byte 8 0) field)))
    ;; The manual does not say where an element of a field smaller than GF(2^8) sits in its byte.
    (when (/= (ldb (byte 3 24) field) 7) (refuse +refused-gf-size+))
    (set-rf! s dst (logior (c6x-gmpy8 (ldb (byte 8 0) a) (ldb (byte 8 0) b) poly)
                           (ash (c6x-gmpy8 (ldb (byte 8 8) a) (ldb (byte 8 8) b) poly) 8)
                           (ash (c6x-gmpy8 (ldb (byte 8 16) a) (ldb (byte 8 16) b) poly) 16)
                           (ash (c6x-gmpy8 (ldb (byte 8 24) a) (ldb (byte 8 24) b) poly) 24)))))

;;; ---- Packed and paired add, subtract, pack ----

(def2 saddsub.l "saddsub.L src1, xsrc2, dst64" (a b)
  (let* ((e (sat32! (- (sext 32 a) (sext 32 b))))
         (o (sat32! (+ (sext 32 a) (sext 32 b)))))
    (set-rf64! s dst (pair o e))))
(def2 saddsub2.l "saddsub2.L src1, xsrc2, dst64" (a b)
  (set-rf64! s dst (pair (c6x-sadd2 a b) (c6x-ssub2 a b))))

(defun c6x-sat-u16 (x)
  (declare (type (signed-byte 64) x))
  (cond ((> x 65535) #xFFFF) ((< x 0) 0) (t (logand (wrap 32 x) #xFFFF))))
(def2 saddus2.s "saddus2.S src1, xsrc2, dst" (a b)
  (set-rf! s dst (pack16 (c6x-sat-u16 (+ (c6x-half-u a 1) (hi16 b)))
                         (c6x-sat-u16 (+ (c6x-half-u a 0) (lo16 b))))))

(def2 dpack2.l "dpack2.L src1, xsrc2, dst64" (a b)
  (set-rf64! s dst (pair (pack16 (c6x-half-u a 1) (c6x-half-u b 1))
                         (pack16 (c6x-half-u a 0) (c6x-half-u b 0)))))
(def2 dpackx2.l "dpackx2.L src1, xsrc2, dst64" (a b)
  (set-rf64! s dst (pair (pack16 (c6x-half-u b 0) (c6x-half-u a 1))
                         (pack16 (c6x-half-u a 0) (c6x-half-u b 1)))))
(def2 rpack2.s "rpack2.S src1, xsrc2, dst" (a b)
  (let* ((l (sat32! (* 2 (sext 32 b))))
         (h (sat32! (* 2 (sext 32 a)))))
    (set-rf! s dst (pack16 (msb16 h) (msb16 l)))))

;;; ---- Shifts ----

(defmacro shift2 (v n half) `(pack16 (,half ,v 1 ,n) (,half ,v 0 ,n)))
(defun c6x-half-sar (v hi n)
  (declare (type (unsigned-byte 32) v hi n))
  (logand (wrap 32 (ash (c6x-half-s v hi) (- (min n 15)))) #xFFFF))
(defun c6x-half-shr (v hi n)
  (declare (type (unsigned-byte 32) v hi n))
  (ash (c6x-half-u v hi) (- (logand n 31))))

(def2 shr2.s_xs2_ui_s2 "shr2.S xsrc2, src1, dst" (n v)
  (set-rf! s dst (shift2 v (logand n 31) c6x-half-sar)))
(defc6x shr2.s_xs2_u5_s2 (:doc "shr2.S xsrc2, ucst5, dst")
  (let ((v (rf (xside s x) src2))) (set-rf! s dst (shift2 v src1 c6x-half-sar))))
(def2 shru2.s_xu2_ui_u2 "shru2.S xsrc2, src1, dst" (n v)
  (set-rf! s dst (shift2 v (logand n 31) c6x-half-shr)))
(defc6x shru2.s_xu2_u5_u2 (:doc "shru2.S xsrc2, ucst5, dst")
  (let ((v (rf (xside s x) src2))) (set-rf! s dst (shift2 v src1 c6x-half-shr))))

(defmacro shift-var! (v n)
  "The signed word V shifted left by the signed amount N, limited to -31..31, with saturation."
  `(let ((m ,n))
     (declare (type (signed-byte 64) m))
     (if (< m 0)
         (c6x-asr32 ,v (wrap 32 (min 31 (- m))))
         (sat32! (ash (sext 32 ,v) (min 31 m))))))
(def2 sshvl.m "sshvl.M xsrc2, src1, dst" (n v) (set-rf! s dst (shift-var! v (sext 32 n))))
(def2 sshvr.m "sshvr.M xsrc2, src1, dst" (n v) (set-rf! s dst (shift-var! v (- 0 (sext 32 n)))))

(defmacro shift-byte-left (a b) `(logior (wrap 32 (ash ,b 8)) (ldb (byte 8 24) ,a)))
(defmacro shift-byte-right (a b) `(logior (ash (ldb (byte 8 0) ,a) 24) (ash ,b -8)))
(def2 shlmb.l "shlmb.L src1, xsrc2, dst" (a b) (set-rf! s dst (shift-byte-left a b)))
(def2 shlmb.s "shlmb.S src1, xsrc2, dst" (a b) (set-rf! s dst (shift-byte-left a b)))
(def2 shrmb.l "shrmb.L src1, xsrc2, dst" (a b) (set-rf! s dst (shift-byte-right a b)))
(def2 shrmb.s "shrmb.S src1, xsrc2, dst" (a b) (set-rf! s dst (shift-byte-right a b)))

;;; ---- Bit interleaving ----

(defun c6x-spread (v step)
  "The 16 low bits of V, STEP places apart."
  (declare (type (unsigned-byte 32) v step))
  (let ((r 0) (i 0))
    (declare (type (unsigned-byte 64) r) (type (unsigned-byte 32) i))
    (loop while (< i 16) do
      (setq r (logior r (ash (the (unsigned-byte 64) (logand (ash v (- i)) 1)) (* i step))))
      (setq i (+ i 1)))
    (the (unsigned-byte 64) r)))
(defun c6x-gather2 (v)
  "The even bits of V, packed into 16."
  (declare (type (unsigned-byte 32) v))
  (let ((r 0) (i 0))
    (declare (type (unsigned-byte 32) r i))
    (loop while (< i 16) do
      (setq r (logior r (ash (logand (ash v (- (* 2 i))) 1) i)))
      (setq i (+ i 1)))
    r))

(defc6x shfl.m (:doc "shfl.M xsrc2, dst (interleave the bits of the two halfwords)")
  (let ((v (rf (xside s x) src2)))
    (set-rf! s dst (wrap 32 (logior (c6x-spread (c6x-half-u v 0) 2) (ash (c6x-spread (c6x-half-u v 1) 2) 1))))))
(defc6x deal.m (:doc "deal.M xsrc2, dst (the inverse of shfl)")
  (let ((v (rf (xside s x) src2)))
    (set-rf! s dst (pack16 (c6x-gather2 (ash v -1)) (c6x-gather2 v)))))
(def2 shfl3.l "shfl3.L src1, xsrc2, dst64" (a b)
  (set-rf64! s dst (logior (c6x-spread (c6x-half-u b 0) 3)
                           (ash (c6x-spread (c6x-half-u a 0) 3) 1)
                           (ash (c6x-spread (c6x-half-u a 1) 3) 2))))
