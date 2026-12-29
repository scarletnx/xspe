;;;; fpu.lisp - Infineon TriCore single-precision floating point and its PSW flags.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [TC162ARCH] Vol. 1, chapter 9 and Vol. 2, chapter 3. The rules that are
;;;; not IEEE 754's:
;;;;   - a denormal operand counts as a zero of its sign, but not in CMP.F;
;;;;   - a result whose exact value is below 2^-126 in magnitude is a zero of
;;;;     its sign, with FU and FX (Vol. 2's pseudo-code and [QEMU-TRICORE];
;;;;     Vol. 1, 9.3.2 says the value is rounded first);
;;;;   - the NaN results are fixed numbers, and FI is set by a signalling NaN
;;;;     or by an invalid operation, not by a quiet NaN;
;;;;   - FS says whether this instruction raised a flag; FI FV FZ FU FX stick.
;;;; The QSEED.F table is [QEMU-TRICORE] fpu_helper.c's, read from hardware.

(in-package :isa.tricore)

(defconstant +tc-qnan+ #x7FC00000)
(defconstant +tc-add-nan+ #x7FC00001)
(defconstant +tc-mul-nan+ #x7FC00002)
(defconstant +tc-sqrt-nan+ #x7FC00004)
(defconstant +tc-div-nan+ #x7FC00008)

(defun tc-fp-rm (cpu)
  "PSW.RM (0 nearest, 1 toward +infinity, 2 toward -infinity, 3 toward zero) as the core's rounding mode."
  (declare (type tricore cpu))
  (let ((rm (bit-field (tricore-psw cpu) 24 2)))
    (cond ((= rm 0) 0) ((= rm 1) 3) ((= rm 2) 4) (t 2))))

(defun tc-fp-flags (cpu f)
  "PSW after an instruction that raised F, core's FFLAGS mask."
  (declare (type tricore cpu) (type (unsigned-byte 8) f))
  (setf (tricore-psw cpu)
        (logior (logand (tricore-psw cpu) #x7FFFFFFF)
                (ash (b2i (/= f 0)) 31) (ash (bit-at f 0) 30) (ash (bit-at f 2) 29)
                (ash (bit-at f 1) 28) (ash (bit-at f 3) 27) (ash (bit-at f 4) 26)))
  0)

(defun tc-fp-end (cpu r f)
  "The result of an operation that rounded to R with the flags F (tininess before rounding): a tiny one is
   flushed. Sets the flags."
  (declare (type tricore cpu) (type (unsigned-byte 32) r) (type (unsigned-byte 8) f))
  (cond ((or (/= (logand f 8) 0) (fsubnormal-p :f32 r))
         (tc-fp-flags cpu 24)
         (logand r #x80000000))
        (t (tc-fp-flags cpu f) r)))

(defmacro tc-fp-arith (dst operands invalid op &rest args)
  "D[DST] <- the core operation OP on ARGS (after the format and the rounding mode RM), of the variables
   OPERANDS, already flushed. A NaN operand gives the quiet NaN, an invalid operation the form INVALID."
  `(let ((rm (tc-fp-rm cpu)))
     (declare (type (unsigned-byte 8) rm))
     (cond ((or ,@(loop for v in operands collect `(fnan-p :f32 ,v)))
            (set-d ,dst +tc-qnan+)
            (tc-fp-flags cpu (b2i (or ,@(loop for v in operands collect `(fsnan-p :f32 ,v))))))
           (t
            (let ((f (fflags ,op :f32 rm ,@args :tiny :before)))
              (declare (type (unsigned-byte 8) f))
              (cond ((/= (logand f 1) 0)
                     (set-d ,dst ,invalid)
                     (tc-fp-flags cpu 1))
                    (t (set-d ,dst (tc-fp-end cpu (,op :f32 rm ,@args) f)))))))))

(deftricore rrr.add-f (:doc "ADD.F D[c], D[d], D[a]")
  (let ((x (fdaz :f32 (gd s3))) (y (fdaz :f32 (gd s1))))
    (declare (type (unsigned-byte 32) x y))
    (tc-fp-arith d (x y) +tc-add-nan+ fadd x y)))
(deftricore rrr.sub-f (:doc "SUB.F D[c], D[d], D[a]")
  (let ((x (fdaz :f32 (gd s3))) (y (fdaz :f32 (gd s1))))
    (declare (type (unsigned-byte 32) x y))
    (tc-fp-arith d (x y) +tc-add-nan+ fsub x y)))
(deftricore rr.mul-f (:doc "MUL.F D[c], D[a], D[b]")
  (let ((x (fdaz :f32 (gd s1))) (y (fdaz :f32 (gd s2))))
    (declare (type (unsigned-byte 32) x y))
    (tc-fp-arith d (x y) +tc-mul-nan+ fmul x y)))
(deftricore rr.div-f (:doc "DIV.F D[c], D[a], D[b]")
  (let ((x (fdaz :f32 (gd s1))) (y (fdaz :f32 (gd s2))))
    (declare (type (unsigned-byte 32) x y))
    (tc-fp-arith d (x y) +tc-div-nan+ fdiv x y)))

(defmacro tc-fp-mac (negate)
  "D[c] <- D[d] + D[a] x D[b], or D[d] - D[a] x D[b] when NEGATE, rounded once. The invalid operations are
   0 x infinity and a sum of opposite infinities."
  `(let ((x (fdaz :f32 (gd s1))) (y (fdaz :f32 (gd s2))) (z (fdaz :f32 (gd s3))))
     (declare (type (unsigned-byte 32) x y z))
     (tc-fp-arith d (x y z)
                  (if (or (and (finf-p :f32 x) (fzero-p :f32 y)) (and (fzero-p :f32 x) (finf-p :f32 y)))
                      +tc-mul-nan+
                      +tc-add-nan+)
                  ffma ,(if negate '(logxor x #x80000000) 'x) y z)))
(deftricore rrr.madd-f (:doc "MADD.F D[c], D[d], D[a], D[b]") (tc-fp-mac nil))
(deftricore rrr.msub-f (:doc "MSUB.F D[c], D[d], D[a], D[b]") (tc-fp-mac t))

(deftricore rr.cmp-f (:doc "CMP.F D[c], D[a], D[b]")
  (let ((a (gd s1)) (b (gd s2)))
    (set-d d (logior (cond ((= (funord :f32 a b) 1) 8)
                           ((= (feq :f32 a b) 1) 2)
                           ((= (flt :f32 a b) 1) 1)
                           (t 4))
                     (if (fsubnormal-p :f32 a) 16 0)
                     (if (fsubnormal-p :f32 b) 32 0)))
    (tc-fp-flags cpu (b2i (or (fsnan-p :f32 a) (fsnan-p :f32 b))))))

;;; ---- Conversions -----------------------------------------------------------

(deftricore rr.itof (:doc "ITOF D[c], D[a]")
  (let ((x (gds s1)) (rm (tc-fp-rm cpu)))
    (set-d d (int-to-f :f32 rm x))
    (tc-fp-flags cpu (fflags int-to-f :f32 rm x))))
(deftricore rr.utof (:doc "UTOF D[c], D[a]")
  (let ((x (gd s1)) (rm (tc-fp-rm cpu)))
    (set-d d (int-to-f :f32 rm x))
    (tc-fp-flags cpu (fflags int-to-f :f32 rm x))))

(defun tc-fp-to-int (cpu x rm lo hi)
  "The flushed binary32 X as an integer of [LO, HI]: a NaN is 0, a value outside saturates, and both set FI
   without FX; so does every negative value when LO is 0."
  (declare (type tricore cpu) (type (unsigned-byte 32) x) (type (unsigned-byte 8) rm)
           (type (signed-byte 64) lo hi))
  (let ((f (fflags fcvt-to-int :f32 rm x lo hi)))
    (declare (type (unsigned-byte 8) f))
    (cond ((or (fnan-p :f32 x) (and (= lo 0) (= (bit-at x 31) 1) (/= x #x80000000)))
           (tc-fp-flags cpu 1)
           0)
          ((/= (logand f 1) 0)
           (tc-fp-flags cpu 1)
           (if (= (bit-at x 31) 1) lo hi))
          (t
           (tc-fp-flags cpu f)
           (fcvt-to-int :f32 rm x lo hi)))))

(defmacro def-tc-fp-to-int (&rest specs)
  `(progn ,@(loop for (name since rm lo hi) in specs
                  collect `(deftricore ,name (:since ,since) (:doc ,(format nil "~A D[c], D[a]" name))
                             (set-d d (tc-fp-to-int cpu (fdaz :f32 (gd s1)) ,rm ,lo ,hi))))))
(def-tc-fp-to-int
  (rr.ftoi  :tc13  (tc-fp-rm cpu) -2147483648 2147483647)
  (rr.ftoiz :tc13  2              -2147483648 2147483647)
  (rr.ftou  :tc13  (tc-fp-rm cpu) 0 #xFFFFFFFF)
  (rr.ftouz :tc131 2              0 #xFFFFFFFF))

(defun tc-fp-to-q31 (cpu x k rm)
  "X * 2^-K as a Q31 fraction: the integer X * 2^(31-K), where the scaled X is again a binary32 value. Below
   its range any value rounds as the least normal one does, and above it saturates as infinity does."
  (declare (type tricore cpu) (type (unsigned-byte 32) x) (type (signed-byte 32) k) (type (unsigned-byte 8) rm))
  (let* ((e (bit-field x 23 8))
         (n (+ e (- 31 k))))
    (declare (type (unsigned-byte 8) e) (type (signed-byte 32) n))
    (tc-fp-to-int cpu
                  (if (or (= e 0) (= e 255))
                      x
                      (logior (logand x #x80000000)
                              (cond ((>= n 255) #x7F800000)
                                    ((< n 1) #x00800000)
                                    (t (logior (ash n 23) (logand x #x7FFFFF))))))
                  rm -2147483648 2147483647)))
(deftricore rr.ftoq31 (:doc "FTOQ31 D[c], D[a], D[b]")
  (set-d d (tc-fp-to-q31 cpu (fdaz :f32 (gd s1)) (sext 9 (logand (gd s2) #x1FF)) (tc-fp-rm cpu))))
(deftricore rr.ftoq31z (:doc "FTOQ31Z D[c], D[a], D[b]")
  (set-d d (tc-fp-to-q31 cpu (fdaz :f32 (gd s1)) (sext 9 (logand (gd s2) #x1FF)) 2)))

(deftricore rr.q31tof (:doc "Q31TOF D[c], D[a], D[b]: the fraction D[a] times 2^D[b][8:0]")
  (let* ((x (gds s1)) (sign (b2i (< x 0))) (m (abs x)) (rm (tc-fp-rm cpu))
         (e (- (sext 9 (logand (gd s2) #x1FF)) 31)))
    (declare (type (signed-byte 32) x e) (type (unsigned-byte 1) sign) (type (unsigned-byte 32) m)
             (type (unsigned-byte 8) rm))
    (set-d d (tc-fp-end cpu (fround-parts :f32 rm sign e m) (fflags fround-parts :f32 rm sign e m :tiny :before)))))

;;; Between binary32 and binary16. A NaN keeps its sign and the top two and low eight bits of its fraction.
;;; Binary16 denormals are numbers in both directions.
(deftricore rr.ftohp (:since :tc162) (:doc "FTOHP D[c], D[a]")
  (let ((a (fdaz :f32 (gd s1))) (rm (tc-fp-rm cpu)))
    (declare (type (unsigned-byte 32) a) (type (unsigned-byte 8) rm))
    (cond ((fnan-p :f32 a)
           (let ((frac (logior (ash (bit-field a 21 2) 8) (logand a 255))))
             (declare (type (unsigned-byte 16) frac))
             (set-d d (logior (ash (bit-at a 31) 15) #x7C00 (if (= frac 0) #x100 frac)))
             (tc-fp-flags cpu (b2i (fsnan-p :f32 a)))))
          (t
           (set-d d (fcvt :f16 :f32 rm a))
           (tc-fp-flags cpu (fflags fcvt :f16 :f32 rm a :tiny :before))))))
(deftricore rr.hptof (:since :tc162) (:doc "HPTOF D[c], D[a]")
  (let ((h (wrap 16 (gd s1))))
    (declare (type (unsigned-byte 16) h))
    (cond ((fnan-p :f16 h)
           (set-d d (logior (ash (bit-at h 15) 31) #x7F800000 (ash (bit-field h 8 2) 21) (logand h 255)))
           (tc-fp-flags cpu (b2i (fsnan-p :f16 h))))
          (t
           (set-d d (fcvt :f32 :f16 0 h))
           (tc-fp-flags cpu 0)))))

;;; ---- QSEED.F and UPDFL -----------------------------------------------------

(declaim (type (simple-array (unsigned-byte 8) (128)) *tc-qseed*))
(defparameter *tc-qseed*
  (make-array 128 :element-type '(unsigned-byte 8) :initial-contents
              '(253 252 245 244 239 238 231 230 225 224 217 216 211 210 205 204 201 200 195 194 189 188 185 184
                179 178 175 174 169 168 165 164 161 160 157 156 153 152 149 148 145 144 141 140 137 136 133 132
                131 130 127 126 123 122 121 120 117 116 115 114 111 110 109 108 103 102 99 98 93 92 89 88 83
                82 79 78 75 74 71 70 67 66 63 62 59 58 55 54 53 52 49 48 45 44 43 42 39 38 37 36 33
                32 31 30 27 26 25 24 23 22 19 18 17 16 15 14 13 12 11 10 9 8 7 6 5 4 3 2)))

(deftricore rr.qseed-f (:doc "QSEED.F D[c], D[a]: an approximation of 1 / sqrt(D[a])")
  (let* ((a (fdaz :f32 (gd s1))) (e (- (bit-field a 23 8) 1)))
    (declare (type (unsigned-byte 32) a) (type (signed-byte 32) e))
    (cond ((fnan-p :f32 a) (set-d d +tc-qnan+) (tc-fp-flags cpu (b2i (fsnan-p :f32 a))))
          ((fzero-p :f32 a) (set-d d (logior a #x7F800000)) (tc-fp-flags cpu 0))
          ((= (bit-at a 31) 1) (set-d d +tc-sqrt-nan+) (tc-fp-flags cpu 1))
          ((finf-p :f32 a) (set-d d 0) (tc-fp-flags cpu 0))
          (t
           (set-d d (logior (ash (- #xBD (ash e -1)) 23)
                            (ash (aref *tc-qseed* (logior (ash (logand e 1) 6) (bit-field a 17 6))) 15)))
           (tc-fp-flags cpu 0)))))

(deftricore rr.updfl (:doc "UPDFL D[a]: PSW[31:24] <- D[a][7:0] where the mask D[a][15:8] is 1")
  (let* ((a (gd s1)) (m (ash (bit-field a 8 8) 24)))
    (declare (type (unsigned-byte 32) a m))
    (setf (tricore-psw cpu) (logior (logandc2 (tricore-psw cpu) m) (logand (ash (logand a 255) 24) m)))))
