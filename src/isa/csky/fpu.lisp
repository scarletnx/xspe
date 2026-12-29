;;;; fpu.lisp - C-SKY floating point: the FCR and FESR rules around core's primitives, and FPUv2 (CK810).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Each floating-point register is 64 bits wide: a single is its low 32
;;;; bits, a half its low 16. An FPUv2 instruction that writes a single keeps
;;;; the high half (the paired forms, named ...M, use both halves); FPUv3
;;;; (fpu3.lisp) clears the rest of the register [CSKY-QEMU].
;;;;
;;;; FCR is cr<1, 2> and FESR is cr<2, 2> [CSKY-GLIBC, sysdeps/csky/fpu_control.h]:
;;;;   FCR.RM  25:24  0 to nearest, 1 toward zero, 2 toward plus infinity, 3 toward minus infinity
;;;;   FCR.FM  27     a denormal result or operand becomes a zero of its sign (0) or the smallest normal number (1)
;;;;   FCR     5:0    enable the exception of a flag
;;;;   FESR    5:0    the flags: 0 invalid, 1 division by zero, 2 overflow, 3 underflow, 4 inexact, 5 denormal operand;
;;;;   FESR    13:8   the same as cause bits; 7 and 15 are "any" of each group
;;;; Core's flag masks have the same order. An enabled exception is taken with
;;;; vector 30 and writes no result.
;;;;
;;;; A NaN operand gives the first signaling NaN, else the first quiet one, made
;;;; quiet; the default NaN is positive [CSKY-QEMU, fpu/softfloat-specialize.h].

(in-package :isa.csky)

(defconstant +cr-fcr+ 49)
(defconstant +cr-fesr+ 50)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun csky-fmt-bits (fmt) (ecase fmt (:f16 16) (:f32 32) (:f64 64)))
  (defun csky-fmt-min-normal (fmt) (ecase fmt (:f16 #x0400) (:f32 #x00800000) (:f64 #x0010000000000000)))
  (defun csky-fmt-one (fmt) (ecase fmt (:f16 #x3C00) (:f32 #x3F800000) (:f64 #x3FF0000000000000)))
  (defun csky-fmt-frac (fmt) (ecase fmt (:f16 10) (:f32 23) (:f64 52)))
  (defun csky-fp-name (control &rest args) (intern (string-upcase (apply #'format nil control args)) :isa.csky)))

;;; ---- registers ----

(defmacro f32-get (idx) `(ldb (byte 32 0) (reg fr ,idx)))
(defmacro f32-set (idx val)
  `(let ((i ,idx) (v ,val))
     (set-reg fr i (logior (logand (reg fr i) #xFFFFFFFF00000000) (ldb (byte 32 0) v)))))
(defmacro f32-high (idx) `(ldb (byte 32 32) (reg fr ,idx)))

(defmacro f64-get (idx) `(reg fr ,idx))
(defmacro f64-set (idx val) `(set-reg fr ,idx (ldb (byte 64 0) ,val)))

(defmacro f-get (fmt idx) `(ldb (byte ,(csky-fmt-bits fmt) 0) (reg fr ,idx)))
(defmacro f-put (idx val) "write VAL and clear the rest of the register (FPUv3)"
  `(set-reg fr ,idx (ldb (byte 64 0) ,val)))

;;; ---- the environment ----

(defun csky-round-mode (fcr)
  "core's code of FCR.RM"
  (declare (type (unsigned-byte 32) fcr))
  (case (ldb (byte 2 24) fcr) (0 0) (1 2) (2 3) (t 4)))

(defmacro frm () `(csky-round-mode (reg cr +cr-fcr+)))

(defmacro with-fpe (form)
  "FORM with the flags its operations collect in FPE added to FESR; an enabled one is taken before a result is written"
  `(let ((fpe 0))
     (declare (type (unsigned-byte 32) fpe))
     (let ((res ,form))
       (when (/= fpe 0)
         (let ((g (logior fpe #x80)))
           (set-reg cr +cr-fesr+ (logior (reg cr +cr-fesr+) g (ash g 8))))
         (when (/= (logand fpe (reg cr +cr-fcr+) #x3F) 0) (raise :float)))
       res)))

(defmacro fpe+ (flags) `(setq fpe (logior fpe ,flags)))

(defmacro f-flush (fmt x flags)
  "the denormal X by FCR.FM, raising FLAGS; any other X as it is"
  `(let ((x ,x))
     (if (fsubnormal-p ,fmt x)
         (progn (fpe+ ,flags)
                (logior (ash (the (unsigned-byte 64) (fsign ,fmt x)) ,(1- (csky-fmt-bits fmt)))
                        (if (logbitp 27 (reg cr +cr-fcr+)) ,(csky-fmt-min-normal fmt) 0)))
         x)))

(defmacro f-in (fmt x) `(f-flush ,fmt ,x 32))
(defmacro f-out (fmt x) `(f-flush ,fmt ,x 24))

(defmacro f-nan2 (fmt a b)
  "the NaN of an operation on A and B, one of them a NaN"
  `(fquiet ,fmt (cond ((fsnan-p ,fmt ,a) ,a) ((fsnan-p ,fmt ,b) ,b) ((fnan-p ,fmt ,a) ,a) (t ,b))))

(defmacro f-op2 (op fmt a b)
  "FADD, FSUB, FMUL or FDIV under FCR"
  `(let* ((a (f-in ,fmt ,a)) (b (f-in ,fmt ,b)) (rm (frm)))
     (fpe+ (fflags ,op ,fmt rm a b))
     (if (or (fnan-p ,fmt a) (fnan-p ,fmt b))
         (f-nan2 ,fmt a b)
         (f-out ,fmt (,op ,fmt rm a b)))))

(defmacro f-root (fmt a)
  `(let* ((a (f-in ,fmt ,a)) (rm (frm)))
     (fpe+ (fflags fsqrt ,fmt rm a))
     (if (fnan-p ,fmt a) (fquiet ,fmt a) (fsqrt ,fmt rm a))))

(defmacro f-recip (fmt a) `(f-op2 fdiv ,fmt ,(csky-fmt-one fmt) ,a))

(defmacro f-num2 (op fmt a b)
  "FMAXNUM or FMINNUM: IEEE 754-2008 maxNum and minNum"
  `(let* ((a (f-in ,fmt ,a)) (b (f-in ,fmt ,b)))
     (fpe+ (fflags ,op ,fmt a b))
     (if (or (fsnan-p ,fmt a) (fsnan-p ,fmt b) (and (fnan-p ,fmt a) (fnan-p ,fmt b)))
         (f-nan2 ,fmt a b)
         (,op ,fmt a b))))

(defmacro f-fused (fmt a b c)
  "A * B + C rounded once"
  `(let* ((a (f-in ,fmt ,a)) (b (f-in ,fmt ,b)) (c (f-in ,fmt ,c)) (rm (frm)))
     (fpe+ (fflags ffma ,fmt rm a b c))
     (cond ((or (fsnan-p ,fmt a) (fsnan-p ,fmt b)) (f-nan2 ,fmt a b))
           ((fsnan-p ,fmt c) (fquiet ,fmt c))
           ((or (fnan-p ,fmt a) (fnan-p ,fmt b)) (f-nan2 ,fmt a b))
           ((fnan-p ,fmt c) (fquiet ,fmt c))
           (t (f-out ,fmt (ffma ,fmt rm a b c))))))

;; Z = +-(X * Y) +- Z with the product rounded, then the sum
(defmacro f-mac (kind fmt x y z)
  (let ((p `(f-op2 fmul ,fmt ,x ,y)))
    (ecase kind
      (:add `(f-op2 fadd ,fmt ,p ,z))                      ;  x*y + z
      (:sub `(f-op2 fsub ,fmt ,p ,z))                      ;  x*y - z
      (:neg-add `(f-op2 fadd ,fmt (fneg ,fmt ,p) ,z))      ; -x*y + z
      (:neg-sub `(f-op2 fsub ,fmt (fneg ,fmt ,p) ,z)))))   ; -x*y - z

(defmacro f-cvt (to from a)
  "A, a FROM value, as a TO value under FCR; a NaN keeps its sign and the high bits of its fraction"
  (let* ((up (- (csky-fmt-frac to) (csky-fmt-frac from)))
         (sign (- (csky-fmt-bits to) (csky-fmt-bits from))))
    `(let* ((a (f-in ,from ,a)) (rm (frm)))
       (fpe+ (fflags fcvt ,to ,from rm a))
       (if (fnan-p ,from a)
           (fquiet ,to (logior (finfinity ,to 0)
                               (ash (the (unsigned-byte 64) (fsign ,from a)) ,(+ sign (1- (csky-fmt-bits from))))
                               (ash (the (unsigned-byte 64) (ldb (byte ,(csky-fmt-frac from) 0) a)) ,up)))
           (f-out ,to (fcvt ,to ,from rm a))))))

(defmacro f-to-int (fmt rm a signed bits)
  "A to an integer of BITS bits, saturated; a NaN gives the largest one [CSKY-QEMU, fpu/softfloat.c]"
  (let ((lo (if signed (- (ash 1 (1- bits))) 0))
        (hi (if signed (1- (ash 1 (1- bits))) (1- (ash 1 bits)))))
    `(let* ((a (f-in ,fmt ,a)) (rm ,(if (keywordp rm) (position rm '(:rne :rna :rtz :rup :rdn)) rm)))
       (fpe+ (fflags fcvt-to-int ,fmt rm a ,lo ,hi))
       (if (fnan-p ,fmt a) ,hi (wrap ,bits (fcvt-to-int ,fmt rm a ,lo ,hi))))))

(defmacro f-from-int (fmt i)
  `(let ((i ,i) (rm (frm)))
     (fpe+ (fflags int-to-f ,fmt rm i))
     (int-to-f ,fmt rm i)))

(defmacro f-cmp (pred fmt a b)
  "C <- A PRED B. The ordered comparisons are signaling and false for a NaN; :ne and :uo are quiet, :ne true for a NaN"
  `(set-cbit
    (= 1 (with-fpe
             (let ((a (f-in ,fmt ,a)) (b (f-in ,fmt ,b)))
               ,(ecase pred
                  ((:hs :ls :hi :lt)
                   `(progn (when (/= (fcmp-signals ,fmt :lt a b) 0) (fpe+ 1))
                           ,(ecase pred
                              (:hs `(fle ,fmt b a)) (:ls `(fle ,fmt a b))
                              (:hi `(flt ,fmt b a)) (:lt `(flt ,fmt a b)))))
                  (:ne `(progn (fpe+ (fflags feq ,fmt a b)) (- 1 (feq ,fmt a b))))
                  (:uo `(progn (fpe+ (fflags funord ,fmt a b)) (funord ,fmt a b)))))))))

;;; ====================================================================
;;; CK810 FPUv2 (16 FP registers)
;;; ====================================================================

;; One line each: the operation on X and Y (and Z, the old destination), for S (single), D (double) and M (paired
;; singles: both halves of the register) [CSKY-QEMU, translate_v2.c disas_vfp_insn].
(defmacro def-fpuv2 (&rest rows)
  `(progn
     ,@(loop for (mnem operands body) in rows
             for sub = (lambda (fmt x y z) (subst fmt 'fmt (subst x 'x (subst y 'y (subst z 'z body)))))
             for simd = (not (member mnem '("fdiv" "fsqrt" "frecip") :test #'string=))
             collect `(defcsky ,(csky-fp-name "~As.32" mnem) (:doc ,(format nil "~As frz, ~A" mnem operands))
                        (f32-set o0 (with-fpe ,(funcall sub :f32 '(f32-get o1) '(f32-get o2) '(f32-get o0)))))
             collect `(defcsky ,(csky-fp-name "~Ad.32" mnem) (:doc ,(format nil "~Ad frz, ~A" mnem operands))
                        (f64-set o0 (with-fpe ,(funcall sub :f64 '(f64-get o1) '(f64-get o2) '(f64-get o0)))))
             when simd
               collect `(defcsky ,(csky-fp-name "~Am.32" mnem) (:doc ,(format nil "~Am frz, ~A" mnem operands))
                          (f64-set o0
                                   (with-fpe
                                       (let ((lo ,(funcall sub :f32 '(f32-get o1) '(f32-get o2) '(f32-get o0)))
                                             (hi ,(funcall sub :f32 '(f32-high o1) '(f32-high o2) '(f32-high o0))))
                                         (declare (type (unsigned-byte 64) lo hi))
                                         (logior lo (ash hi 32)))))))))

(def-fpuv2
  ("fadd" "frx, fry" (f-op2 fadd fmt x y))
  ("fsub" "frx, fry" (f-op2 fsub fmt x y))
  ("fmul" "frx, fry" (f-op2 fmul fmt x y))
  ("fnmul" "frx, fry" (fneg fmt (f-op2 fmul fmt x y)))
  ("fmac" "frx, fry" (f-mac :add fmt x y z))
  ("fmsc" "frx, fry" (f-mac :sub fmt x y z))
  ("fnmac" "frx, fry" (f-mac :neg-add fmt x y z))
  ("fnmsc" "frx, fry" (f-mac :neg-sub fmt x y z))
  ("fdiv" "frx, fry" (f-op2 fdiv fmt x y))
  ("fsqrt" "frx" (f-root fmt x))
  ("frecip" "frx" (f-recip fmt x))
  ("fmov" "frx" x)
  ("fabs" "frx" (fabs fmt x))
  ("fneg" "frx" (fneg fmt x)))

;; Comparisons set PSR.C; the z forms compare with +0
(defmacro def-fpuv2-cmp ()
  `(progn
     ,@(loop for (suf fmt) in '(("s" :f32) ("d" :f64))
             append (loop for (mnem pred) in '(("fcmphs" :hs) ("fcmplt" :lt) ("fcmpne" :ne) ("fcmpuo" :uo))
                          collect `(defcsky ,(csky-fp-name "~A~A.32" mnem suf) (:doc ,(format nil "~A~A frx, fry" mnem suf))
                                     (f-cmp ,pred ,fmt (f-get ,fmt o0) (f-get ,fmt o1))))
             append (loop for (mnem pred) in '(("fcmpzhs" :hs) ("fcmpzls" :ls) ("fcmpzne" :ne) ("fcmpzuo" :uo))
                          collect `(defcsky ,(csky-fp-name "~A~A.32" mnem suf) (:doc ,(format nil "~A~A frx" mnem suf))
                                     (f-cmp ,pred ,fmt (f-get ,fmt o0) 0))))))
(def-fpuv2-cmp)

;; Conversions: the register's low 32 bits hold the integer
(defcsky fsitos.32 (:doc "fsitos frz, frx") (f32-set o0 (with-fpe (f-from-int :f32 (sext 32 (f32-get o1))))))
(defcsky fuitos.32 (:doc "fuitos frz, frx") (f32-set o0 (with-fpe (f-from-int :f32 (f32-get o1)))))
(defcsky fsitod.32 (:doc "fsitod frz, frx") (f64-set o0 (with-fpe (f-from-int :f64 (sext 32 (f32-get o1))))))
(defcsky fuitod.32 (:doc "fuitod frz, frx") (f64-set o0 (with-fpe (f-from-int :f64 (f32-get o1)))))
(defcsky fdtos.32 (:doc "fdtos frz, frx") (f32-set o0 (with-fpe (f-cvt :f32 :f64 (f64-get o1)))))
(defcsky fstod.32 (:doc "fstod frz, frx") (f64-set o0 (with-fpe (f-cvt :f64 :f32 (f32-get o1)))))

(defmacro def-fpuv2-to-int ()
  `(progn
     ,@(loop for (src fmt) in '(("s" :f32) ("d" :f64))
             append (loop for (kind signed) in '(("si" t) ("ui" nil))
                          append (loop for (suf rm) in '(("rn" :rne) ("rz" :rtz) ("rpi" :rup) ("rni" :rdn))
                                       for mnem = (format nil "f~Ato~A.~A" src kind suf)
                                       collect `(defcsky ,(csky-fp-name "~A.32" mnem) (:doc ,(format nil "~A frz, frx" mnem))
                                                  (f32-set o0 (with-fpe (f-to-int ,fmt ,rm (f-get ,fmt o1) ,signed 32)))))))))
(def-fpuv2-to-int)

(defcsky fmfvrl.32 (:doc "fmfvrl rz, frx") (set-reg r o0 (f32-get o1)))
(defcsky fmtvrl.32 (:doc "fmtvrl frz, rx") (f32-set o0 (reg r o1)))
(defcsky fmfvrh.32 (:doc "fmfvrh rz, frx") (set-reg r o0 (f32-high o1)))
(defcsky fmtvrh.32 (:doc "fmtvrh frz, rx")
  (f64-set o0 (logior (f32-get o0) (ash (the (unsigned-byte 64) (reg r o1)) 32))))

;;; ---- loads and stores (FPUv2 and FPUv3) ----

(defmacro f-mem-read (bytes addr)
  "BYTES (2, 4 or 8) from ADDR; a doubleword is two words, the low one first, and needs a word's alignment"
  (ecase bytes
    (2 `(mcall rd16 ,addr))
    (4 `(mcall rd32 ,addr))
    (8 `(let* ((a ,addr) (lo (mcall rd32 a)) (hi (mcall rd32 (wrap 32 (+ a 4)))))
          (logior lo (ash (the (unsigned-byte 64) hi) 32))))))

(defmacro f-mem-write (bytes addr v)
  (ecase bytes
    (2 `(mcall wr16 ,addr (ldb (byte 16 0) ,v)))
    (4 `(mcall wr32 ,addr (ldb (byte 32 0) ,v)))
    (8 `(let ((a ,addr) (v ,v))
          (mcall wr32 a (ldb (byte 32 0) v))
          (mcall wr32 (wrap 32 (+ a 4)) (ldb (byte 32 32) v))))))

(defmacro def-fp-mem (store name-doc bytes freg ea keep)
  "one load or store of BYTES between register FREG and address EA; KEEP: a load of a word keeps the high half"
  (destructuring-bind (name doc) name-doc
    `(defcsky ,name (:doc ,doc)
       (let ((f ,freg) (addr ,ea))
         ,(cond (store `(f-mem-write ,bytes addr (reg fr f)))
                (keep `(f32-set f (f-mem-read ,bytes addr)))
                (t `(f-put f (f-mem-read ,bytes addr))))))))

(defmacro fp-ea-imm (shift) `(wrap 32 (+ (reg r o1) (ash (logior (ash o2a 4) o2b) ,shift))))
(defmacro fp-ea-reg () `(wrap 32 (+ (reg r o1) (wrap 32 (ash (reg r o2a) o2b)))))

(def-fp-mem nil (flds.32 "flds frz, (rx, imm8<<2)") 4 o0 (fp-ea-imm 2) t)
(def-fp-mem t (fsts.32 "fsts frz, (rx, imm8<<2)") 4 o0 (fp-ea-imm 2) nil)
(def-fp-mem nil (fldd.32 "fldd frz, (rx, imm8<<2)") 8 o0 (fp-ea-imm 2) nil)
(def-fp-mem t (fstd.32 "fstd frz, (rx, imm8<<2)") 8 o0 (fp-ea-imm 2) nil)
(def-fp-mem nil (fldm.32 "fldm frz, (rx, imm8<<2)") 8 o0 (fp-ea-imm 2) nil)
(def-fp-mem t (fstm.32 "fstm frz, (rx, imm8<<2)") 8 o0 (fp-ea-imm 2) nil)
(def-fp-mem nil (fldrs.32 "fldrs frz, (rx, ry<<imm)") 4 o0 (fp-ea-reg) t)
(def-fp-mem t (fstrs.32 "fstrs frz, (rx, ry<<imm)") 4 o0 (fp-ea-reg) nil)
(def-fp-mem nil (fldrd.32 "fldrd frz, (rx, ry<<imm)") 8 o0 (fp-ea-reg) nil)
(def-fp-mem t (fstrd.32 "fstrd frz, (rx, ry<<imm)") 8 o0 (fp-ea-reg) nil)
(def-fp-mem nil (fldrm.32 "fldrm frz, (rx, ry<<imm)") 8 o0 (fp-ea-reg) nil)
(def-fp-mem t (fstrm.32 "fstrm frz, (rx, ry<<imm)") 8 o0 (fp-ea-reg) nil)

(defmacro def-fp-multi (store name-doc bytes keep update)
  "O0A + 1 registers from O0B on, BYTES apart, from address RX; the list stops at the last register of the file"
  (destructuring-bind (name doc) name-doc
    `(defcsky ,name (:doc ,doc)
       (let ((addr (reg r o1)) (f o0b) (left (+ o0a 1)))
         (declare (type (unsigned-byte 32) addr f left))
         (loop while (and (> left 0) (< f ,(if keep 16 32))) do
           ,(cond (store `(f-mem-write ,bytes addr (reg fr f)))
                  ((and (eq keep :low) (= bytes 4)) `(f32-set f (f-mem-read ,bytes addr)))
                  (t `(f-put f (f-mem-read ,bytes addr))))
           (setq addr (wrap 32 (+ addr ,bytes)) f (+ f 1) left (- left 1)))
         ,@(when update `((set-reg r o1 addr)))))))

(def-fp-multi nil (fldms.32 "fldms frz-frx, (rx)") 4 :low nil)
(def-fp-multi t (fstms.32 "fstms frz-frx, (rx)") 4 :low nil)
(def-fp-multi nil (fldmd.32 "fldmd frz-frx, (rx)") 8 :low nil)
(def-fp-multi t (fstmd.32 "fstmd frz-frx, (rx)") 8 :low nil)
(def-fp-multi nil (fldmm.32 "fldmm frz-frx, (rx)") 8 :low nil)
(def-fp-multi t (fstmm.32 "fstmm frz-frx, (rx)") 8 :low nil)
