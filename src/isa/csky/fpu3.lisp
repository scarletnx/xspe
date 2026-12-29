;;;; fpu3.lisp - C-SKY FPUv3 (CK860): half, single, double and paired-single arithmetic, conversions and moves.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; 32 registers of 64 bits. An instruction that writes less clears the rest
;;;; of the register, but FMTVRH and FINS.32, which insert. The rules of FCR
;;;; and FESR are fpu.lisp's. Meanings from C-SKY's QEMU [CSKY-QEMU,
;;;; target/csky/op_fpuv3.c] and GCC's patterns [CSKY-GCC, csky_insn_fpuv3.md].

(in-package :isa.csky)

(defmacro def-fpuv3 (&rest rows)
  "one line per operation on X and Y (and Z, the old destination): the formats it has, their assembler suffixes, and
   what it writes; :F32X2 is the paired single"
  `(progn
     ,@(loop for (mnem operands fmts body) in rows
             append (loop for fmt in fmts
                          for sub = (lambda (f x y z) (subst f 'fmt (subst x 'x (subst y 'y (subst z 'z body)))))
                          for suf = (ecase fmt (:f16 "16") (:f32 "32") (:f64 "64") (:f32x2 "f32"))
                          for name = (cond ((and (eq fmt :f16) (string= mnem "fdiv")) "fdivh")
                                           ((and (eq fmt :f16) (string= mnem "frecip")) "freciph")
                                           (t (format nil "~A.~A" mnem suf)))
                          collect
                          `(defcsky ,(csky-fp-name "~A.32" name) (:doc ,(format nil "~A frz, ~A" name operands))
                             (f-put o0
                                    (with-fpe
                                        ,(if (eq fmt :f32x2)
                                             `(let ((lo ,(funcall sub :f32 '(f32-get o1) '(f32-get o2) '(f32-get o0)))
                                                    (hi ,(funcall sub :f32 '(f32-high o1) '(f32-high o2) '(f32-high o0))))
                                                (declare (type (unsigned-byte 64) lo hi))
                                                (logior lo (ash hi 32)))
                                             (funcall sub fmt `(f-get ,fmt o1) `(f-get ,fmt o2) `(f-get ,fmt o0))))))))))

;; the sign of an operand of a fused form is turned after its NaNs are picked, so a NaN keeps its own
(defmacro f-neg-num (fmt x) `(let ((x ,x)) (if (fnan-p ,fmt x) x (fneg ,fmt x))))

(def-fpuv3
  ("fadd" "frx, fry" (:f16 :f32 :f64 :f32x2) (f-op2 fadd fmt x y))
  ("fsub" "frx, fry" (:f16 :f32 :f64 :f32x2) (f-op2 fsub fmt x y))
  ("fmul" "frx, fry" (:f16 :f32 :f64 :f32x2) (f-op2 fmul fmt x y))
  ("fnmul" "frx, fry" (:f16 :f32 :f64) (fneg fmt (f-op2 fmul fmt x y)))
  ("fdiv" "frx, fry" (:f16 :f32 :f64) (f-op2 fdiv fmt x y))
  ("fsqrt" "frx" (:f16 :f32 :f64) (f-root fmt x))
  ("frecip" "frx" (:f16 :f32 :f64) (f-recip fmt x))
  ("fmov" "frx" (:f16 :f32 :f64 :f32x2) x)
  ("fabs" "frx" (:f16 :f32 :f64 :f32x2) (fabs fmt x))
  ("fneg" "frx" (:f16 :f32 :f64 :f32x2) (fneg fmt x))
  ("fmaxnm" "frx, fry" (:f16 :f32 :f64) (f-num2 fmaxnum fmt x y))
  ("fminnm" "frx, fry" (:f16 :f32 :f64) (f-num2 fminnum fmt x y))
  ("fsel" "frx, fry" (:f16 :f32 :f64) (if (= (cbit) 1) x y))
  ;; the product rounded, then the sum
  ("fmula" "frx, fry" (:f16 :f32 :f64 :f32x2) (f-mac :add fmt x y z))
  ("fmuls" "frx, fry" (:f16 :f32 :f64 :f32x2) (f-mac :neg-add fmt x y z))
  ("fnmula" "frx, fry" (:f16 :f32 :f64) (f-mac :neg-sub fmt x y z))
  ("fnmuls" "frx, fry" (:f16 :f32 :f64) (f-mac :sub fmt x y z))
  ;; fused: one rounding
  ("ffmula" "frx, fry" (:f16 :f32 :f64) (f-fused fmt x y z))
  ("ffmuls" "frx, fry" (:f16 :f32 :f64) (f-fused fmt (f-neg-num fmt x) y z))
  ("ffnmula" "frx, fry" (:f16 :f32 :f64) (f-fused fmt (f-neg-num fmt x) y (f-neg-num fmt z)))
  ("ffnmuls" "frx, fry" (:f16 :f32 :f64) (f-fused fmt x y (f-neg-num fmt z))))

(defmacro def-fpuv3-cmp ()
  `(progn
     ,@(loop for (suf fmt) in '(("16" :f16) ("32" :f32) ("64" :f64))
             append (loop for (mnem pred) in '(("fcmphs" :hs) ("fcmplt" :lt) ("fcmpne" :ne) ("fcmpuo" :uo))
                          for name = (format nil "~A.~A" mnem suf)
                          collect `(defcsky ,(csky-fp-name "~A.32" name) (:doc ,(format nil "~A frx, fry" name))
                                     (f-cmp ,pred ,fmt (f-get ,fmt o0) (f-get ,fmt o1))))
             append (loop for (mnem pred) in '(("fcmphsz" :hs) ("fcmpltz" :lt) ("fcmpnez" :ne) ("fcmpuoz" :uo)
                                               ("fcmphz" :hi) ("fcmplsz" :ls))
                          for name = (format nil "~A.~A" mnem suf)
                          collect `(defcsky ,(csky-fp-name "~A.32" name) (:doc ,(format nil "~A frx" name))
                                     (f-cmp ,pred ,fmt (f-get ,fmt o0) 0))))))
(def-fpuv3-cmp)

;;; ---- conversions ----

(defcsky fhtos.32 (:doc "fhtos frz, frx") (f-put o0 (with-fpe (f-cvt :f32 :f16 (f-get :f16 o1)))))
(defcsky fstoh.32 (:doc "fstoh frz, frx") (f-put o0 (with-fpe (f-cvt :f16 :f32 (f-get :f32 o1)))))
(defcsky fstod.32.2 (:doc "fstod frz, frx") (f-put o0 (with-fpe (f-cvt :f64 :f32 (f-get :f32 o1)))))
(defcsky fdtos.32.2 (:doc "fdtos frz, frx") (f-put o0 (with-fpe (f-cvt :f32 :f64 (f-get :f64 o1)))))

;; The binary point of a fixed-point value: FCR[20:16] + 1 fraction bits, FCR[19:16] + 1 for the 16-bit ones
(defmacro fix-point (bits) `(+ (ldb (byte ,(if (= bits 16) 4 5) 16) (reg cr +cr-fcr+)) 1))

(defmacro f-to-fix (fmt a signed bits)
  "A * 2^point to an integer in FCR's mode. The scale is exact: every A and every point fit a double"
  `(let* ((x (f-in ,fmt ,a)) (n (+ 1023 (fix-point ,bits)))
          (w ,(if (eq fmt :f64) 'x `(fcvt :f64 ,fmt :rne x))))
     (declare (type (unsigned-byte 64) n w))
     (when (fsnan-p ,fmt x) (fpe+ 1))
     (f-to-int :f64 (frm) (if (fnan-p :f64 w) w (fmul :f64 :rtz w (ash n 52))) ,signed ,bits)))

(defmacro f-from-fix (fmt i bits)
  "I * 2^-point rounded once"
  `(let* ((i ,i) (rm (frm)) (n (- (fix-point ,bits))) (s (if (< i 0) 1 0)) (m (abs i)))
     (fpe+ (fflags fround-parts ,fmt rm s n m))
     (f-out ,fmt (fround-parts ,fmt rm s n m))))

(defmacro def-fpuv3-convert ()
  (let ((fmts '(("f16" :f16) ("f32" :f32) ("f64" :f64)))
        (modes '(("rn" :rne) ("rz" :rtz) ("rpi" :rup) ("rni" :rdn))))
    `(progn
       ,@(loop for (fsuf fmt) in fmts
               append (loop for (suf rm) in modes
                            for round = (format nil "fftofi.~A.~A" fsuf suf)
                            collect `(defcsky ,(csky-fp-name "~A.32" round) (:doc ,(format nil "~A frz, frx" round))
                                       (f-put o0 (with-fpe
                                                     (let ((a (f-in ,fmt (f-get ,fmt o1))))
                                                       (fpe+ (fflags fround-int ,fmt ,rm a))
                                                       (if (fnan-p ,fmt a) (fquiet ,fmt a) (fround-int ,fmt ,rm a))))))
                            append (loop for (isuf signed) in '(("s32" t) ("u32" nil))
                                         for name = (format nil "fftoi.~A.~A.~A" fsuf isuf suf)
                                         collect `(defcsky ,(csky-fp-name "~A.32" name) (:doc ,(format nil "~A frz, frx" name))
                                                    (f-put o0 (with-fpe
                                                                  (f-to-int ,fmt ,rm (f-get ,fmt o1) ,signed 32))))))
               append (loop for (isuf signed bits) in (if (eq fmt :f16)
                                                          '(("s16" t 16) ("u16" nil 16) ("s32" t 32) ("u32" nil 32))
                                                          '(("s32" t 32) ("u32" nil 32)))
                            for field = `(f-get ,(if (= bits 16) :f16 :f32) o1)
                            for int = (if signed `(sext ,bits ,field) field)
                            for toi = (format nil "fftoi.~A.~A" fsuf isuf)
                            for tox = (format nil "fftox.~A.~A" fsuf isuf)
                            for itof = (format nil "fitof.~A.~A" isuf fsuf)
                            for xtof = (format nil "fxtof.~A.~A" isuf fsuf)
                            collect `(defcsky ,(csky-fp-name "~A.32" toi) (:doc ,(format nil "~A frz, frx" toi))
                                       (f-put o0 (with-fpe (f-to-int ,fmt (frm) (f-get ,fmt o1) ,signed ,bits))))
                            collect `(defcsky ,(csky-fp-name "~A.32" tox) (:doc ,(format nil "~A frz, frx" tox))
                                       (f-put o0 (with-fpe (f-to-fix ,fmt (f-get ,fmt o1) ,signed ,bits))))
                            collect `(defcsky ,(csky-fp-name "~A.32" itof) (:doc ,(format nil "~A frz, frx" itof))
                                       (f-put o0 (with-fpe (f-from-int ,fmt ,int))))
                            collect `(defcsky ,(csky-fp-name "~A.32" xtof) (:doc ,(format nil "~A frz, frx" xtof))
                                       (f-put o0 (with-fpe (f-from-fix ,fmt ,int ,bits)))))))))
(def-fpuv3-convert)

;;; ---- moves ----

(defcsky fmovx.32.32 (:doc "fmovx.32 frz, frx") (f-put o0 (ldb (byte 16 16) (reg fr o1))))
(defcsky fins.32.32 (:doc "fins.32 frz, frx")
  (f-put o0 (logior (ash (the (unsigned-byte 64) (f-get :f16 o1)) 16) (f-get :f16 o0))))

(defcsky fmfvr.16.32 (:doc "fmfvr.16 rz, frx") (set-reg r o0 (f-get :f16 o1)))
(defcsky fmtvr.16.32 (:doc "fmtvr.16 frz, rx") (f-put o0 (ldb (byte 16 0) (reg r o1))))
(defcsky fmfvr.32.1.32 (:doc "fmfvr.32.1 rz, frx") (set-reg r o0 (f-get :f32 o1)))
(defcsky fmtvr.32.1.32 (:doc "fmtvr.32.1 frz, rx") (f-put o0 (reg r o1)))
(defcsky fmfvrh.32.2 (:doc "fmfvrh rz, frx") (set-reg r o0 (f32-high o1)))
(defcsky fmtvrh.32.2 (:doc "fmtvrh frz, rx")
  (f-put o0 (logior (f-get :f32 o0) (ash (the (unsigned-byte 64) (reg r o1)) 32))))
;; the pair forms: the word of the first general register is the low one, or the first register's
(defcsky fmfvr.64.32 (:doc "fmfvr.64 rz, ry, frx")
  (let ((v (reg fr o2)))
    (set-reg r o0 (ldb (byte 32 0) v))
    (set-reg r o1 (ldb (byte 32 32) v))))
(defcsky fmtvr.64.32 (:doc "fmtvr.64 frz, rx, ry")
  (f-put o0 (logior (reg r o1) (ash (the (unsigned-byte 64) (reg r o2)) 32))))
(defcsky fmfvr.32.2.32 (:doc "fmfvr.32.2 rz, ry, frx")
  (set-reg r o0 (f-get :f32 o2))
  (set-reg r o1 (f-get :f32 (logand (+ o2 1) 31))))
(defcsky fmtvr.32.2.32 (:doc "fmtvr.32.2 frz, rx, ry")
  (f-put o0 (reg r o1))
  (f-put (logand (+ o0 1) 31) (reg r o2)))

;; fmovi: +-(2048 + 8 * imm8) / 2^imm4, exact in every format; imm8 is bits 25..20 and 9..8, imm4 bits 19..16
(defmacro def-fmovi (&rest rows)
  `(progn
     ,@(loop for (name fmt) in rows
             collect `(defcsky ,name (:doc ,(csky-enc-rec-syntax (find-csky-enc name)))
                        (f-put o0 (fround-parts ,fmt :rne o1c (- (ldb (byte 4 0) o1a))
                                                (+ 2048 (ash (logior (ash (ldb (byte 6 4) o1a) 2) o1b) 3))))))))
(def-fmovi (fmovi.16.32 :f16) (fmovi.32.32 :f32) (fmovi.64.32 :f64))

;;; ---- loads and stores ----

(defmacro fp-freg () `(logior (ash o0a 4) o0b))
(defmacro fp-ea-pc () `(logand (wrap 32 (+ (csky-pc cpu) (ash (logior (ash o1a 4) o1b) 2))) #xFFFFFFFC))

(def-fp-mem nil (fld.16.32 "fld.16 frz, (rx, imm8<<1)") 2 (fp-freg) (fp-ea-imm 1) nil)
(def-fp-mem t (fst.16.32 "fst.16 frz, (rx, imm8<<1)") 2 (fp-freg) (fp-ea-imm 1) nil)
(def-fp-mem nil (fld.32.32 "fld.32 frz, (rx, imm8<<2)") 4 (fp-freg) (fp-ea-imm 2) nil)
(def-fp-mem t (fst.32.32 "fst.32 frz, (rx, imm8<<2)") 4 (fp-freg) (fp-ea-imm 2) nil)
(def-fp-mem nil (fld.64.32 "fld.64 frz, (rx, imm8<<2)") 8 (fp-freg) (fp-ea-imm 2) nil)
(def-fp-mem t (fst.64.32 "fst.64 frz, (rx, imm8<<2)") 8 (fp-freg) (fp-ea-imm 2) nil)
(def-fp-mem nil (fldr16.32 "fldr.16 frz, (rx, ry<<imm)") 2 o0 (fp-ea-reg) nil)
(def-fp-mem t (fstr.16.32 "fstr.16 frz, (rx, ry<<imm)") 2 o0 (fp-ea-reg) nil)
(def-fp-mem nil (fldr.32.32 "fldr.32 frz, (rx, ry<<imm)") 4 o0 (fp-ea-reg) nil)
(def-fp-mem t (fstr.32.32 "fstr.32 frz, (rx, ry<<imm)") 4 o0 (fp-ea-reg) nil)
(def-fp-mem nil (fldr.64.32 "fldr.64 frz, (rx, ry<<imm)") 8 o0 (fp-ea-reg) nil)
(def-fp-mem t (fstr.64.32 "fstr.64 frz, (rx, ry<<imm)") 8 o0 (fp-ea-reg) nil)
(def-fp-mem nil (fldrm.32.2 "fldrm frz, (rx, ry<<imm)") 8 o0 (fp-ea-reg) nil)
(def-fp-mem t (fstrm.32.2 "fstrm frz, (rx, ry<<imm)") 8 o0 (fp-ea-reg) nil)
(def-fp-mem nil (flrw.32.32 "flrw.32 frz, [pc + imm8<<2]") 4 (fp-freg) (fp-ea-pc) nil)
(def-fp-mem nil (flrw.64.32 "flrw.64 frz, [pc + imm8<<2]") 8 (fp-freg) (fp-ea-pc) nil)

(def-fp-multi nil (fldm.16.32 "fldm.16 frz-frx, (rx)") 2 nil nil)
(def-fp-multi t (fstm.16.32 "fstm.16 frz-frx, (rx)") 2 nil nil)
(def-fp-multi nil (fldmu.16.32 "fldmu.16 frz-frx, (rx)") 2 nil t)
(def-fp-multi t (fstmu.16.32 "fstmu.16 frz-frx, (rx)") 2 nil t)
(def-fp-multi nil (fldm.32.32 "fldm.32 frz-frx, (rx)") 4 nil nil)
(def-fp-multi t (fstm.32.32 "fstm.32 frz-frx, (rx)") 4 nil nil)
(def-fp-multi nil (fldmu.32.32 "fldmu.32 frz-frx, (rx)") 4 nil t)
(def-fp-multi t (fstmu.32.32 "fstmu.32 frz-frx, (rx)") 4 nil t)
(def-fp-multi nil (fldm.64.32 "fldm.64 frz-frx, (rx)") 8 nil nil)
(def-fp-multi t (fstm.64.32 "fstm.64 frz-frx, (rx)") 8 nil nil)
(def-fp-multi nil (fldmu.64.32 "fldmu.64 frz-frx, (rx)") 8 nil t)
(def-fp-multi t (fstmu.64.32 "fstmu.64 frz-frx, (rx)") 8 nil t)
(def-fp-multi nil (fldmm.32.2 "fldmm frz-frx, (rx)") 8 nil nil)
(def-fp-multi t (fstmm.32.2 "fstmm frz-frx, (rx)") 8 nil nil)
