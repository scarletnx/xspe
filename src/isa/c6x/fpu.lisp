;;;; fpu.lisp - TI C67x / C674x single- and double-precision floating-point instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A single sits in one register, a double in an odd:even pair. The arithmetic is core's
;;;; (src/core/float.lisp); this file adds what the C67x does differently, from the notes
;;;; of each instruction in [TIC6X-CPU] chapter 3:
;;;;   - a denormal source counts as a zero of its sign, a result too small for a normal
;;;;     number becomes zero, or the smallest normal number when RMODE rounds away from it;
;;;;   - every NaN result is NaN_out, all fraction bits 1, and only a product gives it a sign;
;;;;   - the rounding mode comes from, and warning bits go to, the unit's half of a
;;;;     configuration register: FADCR for .L and for the additions of .S, FMCR for .M and
;;;;     FAUCR for the rest of .S.

(in-package :isa.c6x)

(defconstant +fw-nan1+  #x001)
(defconstant +fw-nan2+  #x002)
(defconstant +fw-den1+  #x004)
(defconstant +fw-den2+  #x008)
(defconstant +fw-inval+ #x010)
(defconstant +fw-info+  #x020)
(defconstant +fw-over+  #x040)
(defconstant +fw-inex+  #x080)
(defconstant +fw-under+ #x100)
(defconstant +fw-unord+ #x200)
(defconstant +fw-div0+  #x400)

(defmacro fw+ (bits) "Raise warning BITS." `(setf (c6x-fpw cpu) (logior (c6x-fpw cpu) ,bits)))
(defmacro fw-when (test bits) `(when ,test (fw+ ,bits)))

(defmacro def-fp-family (tag fmt bits smallest nan-out)
  "The functions c6x-*-TAG of format FMT, BITS wide."
  (flet ((fn (name) (intern (format nil "C6X-~A-~A" name tag) :isa.c6x)))
    (let ((ty `(unsigned-byte ,bits)) (sign-shift (- bits 1)))
      `(progn
         (defun ,(fn 'warn2) (cpu a b)
           "The warnings of the sources A (src1) and B (src2)."
           (declare (type c6x-cpu cpu) (type ,ty a b))
           (fw-when (fnan-p ,fmt a) +fw-nan1+)
           (fw-when (fnan-p ,fmt b) +fw-nan2+)
           (fw-when (fsubnormal-p ,fmt a) +fw-den1+)
           (fw-when (fsubnormal-p ,fmt b) +fw-den2+)
           (when (or (fsnan-p ,fmt a) (fsnan-p ,fmt b)) (fw+ +fw-inval+))
           0)
         (defun ,(fn 'warn1) (cpu b)
           "The warnings of the only source, src2."
           (declare (type c6x-cpu cpu) (type ,ty b))
           (,(fn 'warn2) cpu 0 b))
         (defun ,(fn 'finish) (cpu rm r fl)
           "The rounded result R with core's flags FL, as the C67x gives it."
           (declare (type c6x-cpu cpu) (type ,ty r) (type (unsigned-byte 32) rm fl))
           (let ((sign (fsign ,fmt r)))
             (when (/= (logand fl +fflag-overflow+) 0) (fw+ (logior +fw-over+ +fw-inex+)))
             (when (/= (logand fl +fflag-inexact+) 0) (fw+ +fw-inex+))
             (fw-when (finf-p ,fmt r) +fw-info+)
             (the ,ty
                  (if (or (fsubnormal-p ,fmt r)
                          (and (fzero-p ,fmt r) (/= (logand fl +fflag-underflow+) 0)))
                      (progn
                        (fw+ (logior +fw-under+ +fw-inex+))
                        (logior (ash (the ,ty sign) ,sign-shift)
                                (if (or (and (= rm 3) (= sign 0)) (and (= rm 4) (= sign 1))) ,smallest 0)))
                      r))))
         ,@(loop for (name op) in '((add fadd) (sub fsub)) collect
             `(defun ,(fn name) (cpu rm a b)
                (declare (type c6x-cpu cpu) (type (unsigned-byte 32) rm) (type ,ty a b))
                (,(fn 'warn2) cpu a b)
                (the ,ty
                     (if (or (fnan-p ,fmt a) (fnan-p ,fmt b))
                         ,nan-out
                         (let* ((x (fdaz ,fmt a)) (y (fdaz ,fmt b)) (fl (fflags ,op ,fmt rm x y)))
                           (declare (type ,ty x y))
                           (when (and (or (fsubnormal-p ,fmt a) (fsubnormal-p ,fmt b))
                                      (not (finf-p ,fmt a)) (not (finf-p ,fmt b)))
                             (fw+ +fw-inex+))
                           (if (/= (logand fl +fflag-invalid+) 0)
                               (progn (fw+ +fw-inval+) ,nan-out)
                               (,(fn 'finish) cpu rm (,op ,fmt rm x y) fl)))))))
         (defun ,(fn 'mul) (cpu rm a b)
           (declare (type c6x-cpu cpu) (type (unsigned-byte 32) rm) (type ,ty a b))
           (,(fn 'warn2) cpu a b)
           (let* ((x (fdaz ,fmt a)) (y (fdaz ,fmt b))
                  (sign (logxor (fsign ,fmt a) (fsign ,fmt b)))
                  (nan (logior ,nan-out (ash (the ,ty sign) ,sign-shift)))
                  (fl (fflags fmul ,fmt rm x y)))
             (declare (type ,ty x y nan))
             (the ,ty
                  (cond
                    ((or (fnan-p ,fmt a) (fnan-p ,fmt b)) nan)
                    ((/= (logand fl +fflag-invalid+) 0) (fw+ +fw-inval+) nan)
                    (t
                     (when (or (and (fsubnormal-p ,fmt a) (not (fzero-p ,fmt b)) (not (finf-p ,fmt b)))
                               (and (fsubnormal-p ,fmt b) (not (fzero-p ,fmt a)) (not (finf-p ,fmt a))))
                       (fw+ +fw-inex+))
                     (,(fn 'finish) cpu rm (fmul ,fmt rm x y) fl))))))
         (defun ,(fn 'compare) (cpu pred a b)
           "PRED 0: A = B; 1: A < B; 2: A > B. An unordered order comparison is invalid."
           (declare (type c6x-cpu cpu) (type (unsigned-byte 32) pred) (type ,ty a b))
           (fw-when (fnan-p ,fmt a) (logior +fw-nan1+ +fw-unord+))
           (fw-when (fnan-p ,fmt b) (logior +fw-nan2+ +fw-unord+))
           (fw-when (fsubnormal-p ,fmt a) +fw-den1+)
           (fw-when (fsubnormal-p ,fmt b) +fw-den2+)
           (when (and (/= pred 0) (/= (funord ,fmt a b) 0)) (fw+ +fw-inval+))
           (let ((x (fdaz ,fmt a)) (y (fdaz ,fmt b)))
             (declare (type ,ty x y))
             (the (unsigned-byte 32) (case pred (0 (feq ,fmt x y)) (1 (flt ,fmt x y)) (t (flt ,fmt y x))))))
         (defun ,(fn 'abs) (cpu b)
           (declare (type c6x-cpu cpu) (type ,ty b))
           (,(fn 'warn1) cpu b)
           (fw-when (fsubnormal-p ,fmt b) +fw-inex+)
           (fw-when (finf-p ,fmt b) +fw-info+)
           (the ,ty (if (fnan-p ,fmt b) ,nan-out (fabs ,fmt (fdaz ,fmt b)))))
         (defun ,(fn 'seed) (r)
           "An estimate: R cut to eight fraction bits, the accuracy and the examples of RCPSP and RSQRSP."
           (declare (type ,ty r))
           (the ,ty (ash (ash r ,(if (= bits 32) -15 -44)) ,(if (= bits 32) 15 44))))
         (defun ,(fn 'rcp) (cpu b)
           (declare (type c6x-cpu cpu) (type ,ty b))
           (,(fn 'warn1) cpu b)
           (the ,ty
                (cond
                  ((fnan-p ,fmt b) ,nan-out)
                  ((fsubnormal-p ,fmt b)
                   (fw+ (logior +fw-div0+ +fw-info+ +fw-over+ +fw-inex+)) (finfinity ,fmt (fsign ,fmt b)))
                  ((fzero-p ,fmt b) (fw+ (logior +fw-div0+ +fw-info+)) (finfinity ,fmt (fsign ,fmt b)))
                  (t (let ((r (fdiv ,fmt :rtz ,(if (= bits 32) #x3F800000 #x3FF0000000000000) b)))
                       (declare (type ,ty r))
                       (if (fsubnormal-p ,fmt r)
                           (progn (fw+ (logior +fw-inex+ +fw-under+)) (fdaz ,fmt r))
                           (,(fn 'seed) r)))))))
         (defun ,(fn 'rsqr) (cpu b)
           (declare (type c6x-cpu cpu) (type ,ty b))
           (,(fn 'warn1) cpu b)
           (the ,ty
                (cond
                  ((fnan-p ,fmt b) ,nan-out)
                  ((fsubnormal-p ,fmt b)
                   (fw+ (logior +fw-div0+ +fw-inex+)) (finfinity ,fmt (fsign ,fmt b)))
                  ((fzero-p ,fmt b) (fw+ (logior +fw-div0+ +fw-info+)) (finfinity ,fmt (fsign ,fmt b)))
                  ((/= (fsign ,fmt b) 0) (fw+ +fw-inval+) ,nan-out)
                  (t (,(fn 'seed) (fdiv ,fmt :rne ,(if (= bits 32) #x3F800000 #x3FF0000000000000)
                                        (fsqrt ,fmt :rne b)))))))
         (defun ,(fn 'to-int) (cpu rm b)
           "B to a signed word. A NaN gives the largest word of its sign."
           (declare (type c6x-cpu cpu) (type (unsigned-byte 32) rm) (type ,ty b))
           (let ((limit (if (= (fsign ,fmt b) 0) #x7FFFFFFF #x80000000)))
             (cond
               ((fnan-p ,fmt b) (fw+ (logior +fw-inval+ +fw-nan2+)) limit)
               ((fsubnormal-p ,fmt b) (fw+ (logior +fw-inex+ +fw-den2+)) 0)
               (t (let ((fl (fflags fcvt-to-int ,fmt rm b -2147483648 2147483647)))
                    (cond
                      ((/= (logand fl +fflag-invalid+) 0) (fw+ (logior +fw-inex+ +fw-over+)) limit)
                      (t (when (/= (logand fl +fflag-inexact+) 0) (fw+ +fw-inex+))
                         (wrap 32 (fcvt-to-int ,fmt rm b -2147483648 2147483647)))))))))))))

(def-fp-family sp :f32 32 #x00800000 #x7FFFFFFF)
(def-fp-family dp :f64 64 #x0010000000000000 #x7FFFFFFFFFFFFFFF)

(defun c6x-sp-to-dp (cpu b)
  (declare (type c6x-cpu cpu) (type (unsigned-byte 32) b))
  (c6x-warn1-sp cpu b)
  (fw-when (fsubnormal-p :f32 b) +fw-inex+)
  (fw-when (finf-p :f32 b) +fw-info+)
  (the (unsigned-byte 64)
       (if (fnan-p :f32 b) #x7FFFFFFFFFFFFFFF (fcvt :f64 :f32 :rne (fdaz :f32 b)))))

(defun c6x-dp-to-sp (cpu rm b)
  (declare (type c6x-cpu cpu) (type (unsigned-byte 32) rm) (type (unsigned-byte 64) b))
  (c6x-warn1-dp cpu b)
  (fw-when (fsubnormal-p :f64 b) +fw-inex+)
  (let ((x (fdaz :f64 b)))
    (declare (type (unsigned-byte 64) x))
    (the (unsigned-byte 32)
         (if (fnan-p :f64 b)
             #x7FFFFFFF
             (c6x-finish-sp cpu rm (fcvt :f32 :f64 rm x) (fflags fcvt :f32 :f64 rm x))))))

(defun c6x-widen (a)
  "The single A as the double with the same value, so with the same class: a denormal stays one."
  (declare (type (unsigned-byte 32) a))
  (the (unsigned-byte 64)
       (cond
         ((fnan-p :f32 a)
          (logior (ash (the (unsigned-byte 64) (fsign :f32 a)) 63)
                  (if (fsnan-p :f32 a) #x7FF0000000000001 #x7FF8000000000000)))
         ((fsubnormal-p :f32 a) (logior (ash (the (unsigned-byte 64) (fsign :f32 a)) 63) 1))
         (t (fcvt :f64 :f32 :rne a)))))

;;; ---- Instructions ----

(defmacro with-fp (reg &body body)
  "BODY with RM the core rounding mode of the unit's half of REG; the warnings go to that half."
  `(let* ((half (* 16 s))
          (mode (ldb (byte 2 9) (ash (reg cr ,reg) (- half))))
          (rm (if (= mode 0) 0 (+ mode 1))))
     (declare (ignorable rm) (type (unsigned-byte 32) half mode rm))
     (setf (c6x-fpw cpu) 0)
     (progn ,@body)
     (when (/= (c6x-fpw cpu) 0)
       (c6x-or-cr cpu ,reg (ash (c6x-fpw cpu) half) dly))))

(defmacro def-fp-pairs (&rest rows)
  "Rows (name fn reg src1 src2): X marks the source on the cross path."
  `(progn
     ,@(loop for (name fn reg x1) in rows collect
         `(defc6x ,name (:doc ,(format nil "~(~A~) src1, src2, dst" name))
            (with-fp ,reg
              (set-rf! s dst (,fn cpu rm (rf ,(if x1 '(xside s x) 's) src1) (rf ,(if x1 's '(xside s x)) src2))))))))

(def-fp-pairs
  (addsp.l c6x-add-sp +cr-fadcr+)
  (addsp.s c6x-add-sp +cr-fadcr+)
  (subsp.l_sp_xsp_sp c6x-sub-sp +cr-fadcr+)
  (subsp.l_xsp_sp_sp c6x-sub-sp +cr-fadcr+ t)
  (subsp.s_sp_xsp_sp c6x-sub-sp +cr-fadcr+)
  (subsp.s_xsp_sp_sp c6x-sub-sp +cr-fadcr+ t)
  (mpysp.m c6x-mul-sp +cr-fmcr+))

(defmacro def-dp-pairs (&rest rows)
  "The same for doubles, whose high words are read LAG cycles after the low ones."
  `(progn
     ,@(loop for (name fn reg lag x1) in rows collect
         `(defc6x ,name (:doc ,(format nil "~(~A~) src1_64, src2_64, dst64" name))
            (with-dp-sources ,lag ((a ,(if x1 '(xside s x) 's) src1) (b ,(if x1 's '(xside s x)) src2))
              (with-fp ,reg (set-rf64! s dst (,fn cpu rm a b))))))))

(def-dp-pairs
  (adddp.l c6x-add-dp +cr-fadcr+ 1)
  (adddp.s c6x-add-dp +cr-fadcr+ 1)
  (subdp.l_dp_xdp_dp c6x-sub-dp +cr-fadcr+ 1)
  (subdp.l_xdp_dp_dp c6x-sub-dp +cr-fadcr+ 1 t)
  (subdp.s_dp_xdp_dp c6x-sub-dp +cr-fadcr+ 1)
  (subdp.s_xdp_dp_dp c6x-sub-dp +cr-fadcr+ 1 t)
  (mpydp.m c6x-mul-dp +cr-fmcr+ 2))

;; MPYSPDP reads src1 and the low word of src2 first, the high word one cycle later.
(defc6x mpyspdp.m (:doc "mpyspdp.M src1_sp, xsrc2_dp, dst64")
  (if (= (c6x-late cpu) 0)
      (setf (c6x-lat0 cpu) (rf s src1)
            (c6x-lat1 cpu) (rf (xside s x) (mcall get-pair s src2))
            (c6x-lag cpu) 1)
      (with-fp +cr-fmcr+
        (set-rf64! s dst (c6x-mul-dp cpu rm (c6x-widen (c6x-lat0 cpu))
                                     (pair (rf (xside s x) (+ (mcall get-pair s src2) 1)) (c6x-lat1 cpu)))))))
(defc6x mpysp2dp.m (:doc "mpysp2dp.M src1_sp, xsrc2_sp, dst64")
  (with-fp +cr-fmcr+
    (set-rf64! s dst (c6x-mul-dp cpu rm (c6x-widen (rf s src1)) (c6x-widen (rf (xside s x) src2))))))

(defmacro def-fp-compares (&rest rows)
  `(progn
     ,@(loop for (sp dp pred) in rows collect
         `(progn
            (defc6x ,sp (:doc ,(format nil "~(~A~) src1, xsrc2, dst" sp))
              (with-fp +cr-faucr+
                (set-rf! s dst (c6x-compare-sp cpu ,pred (rf s src1) (rf (xside s x) src2)))))
            (defc6x ,dp (:doc ,(format nil "~(~A~) src1_64, xsrc2_64, dst" dp))
              (with-dp-sources 1 ((a s src1) (b (xside s x) src2))
                (with-fp +cr-faucr+ (set-rf! s dst (c6x-compare-dp cpu ,pred a b)))))))))
(def-fp-compares
  (cmpeqsp.s cmpeqdp.s 0)
  (cmpltsp.s cmpltdp.s 1)
  (cmpgtsp.s cmpgtdp.s 2))

;; A double of a one-source instruction comes through both source ports, src2 its high word.
(defmacro dp-src () `(pair (rf s src2) (rf s src1)))

(defc6x abssp.s (:doc "abssp.S xsrc2, dst")
  (with-fp +cr-faucr+ (set-rf! s dst (c6x-abs-sp cpu (rf (xside s x) src2)))))
(defc6x absdp.s (:doc "absdp.S src2_64, dst64")
  (with-fp +cr-faucr+ (set-rf64! s dst (c6x-abs-dp cpu (dp-src)))))
(defc6x rcpsp.s (:doc "rcpsp.S xsrc2, dst (estimate of 1/x)")
  (with-fp +cr-faucr+ (set-rf! s dst (c6x-rcp-sp cpu (rf (xside s x) src2)))))
(defc6x rcpdp.s (:doc "rcpdp.S src2_64, dst64 (estimate of 1/x)")
  (with-fp +cr-faucr+ (set-rf64! s dst (c6x-rcp-dp cpu (dp-src)))))
(defc6x rsqrsp.s (:doc "rsqrsp.S xsrc2, dst (estimate of 1/sqrt(x))")
  (with-fp +cr-faucr+ (set-rf! s dst (c6x-rsqr-sp cpu (rf (xside s x) src2)))))
(defc6x rsqrdp.s (:doc "rsqrdp.S src2_64, dst64 (estimate of 1/sqrt(x))")
  (with-fp +cr-faucr+ (set-rf64! s dst (c6x-rsqr-dp cpu (dp-src)))))
(defc6x spdp.s (:doc "spdp.S xsrc2, dst64")
  (with-fp +cr-faucr+ (set-rf64! s dst (c6x-sp-to-dp cpu (rf (xside s x) src2)))))
(defc6x dpsp.l (:doc "dpsp.L src2_64, dst")
  (with-fp +cr-fadcr+ (set-rf! s dst (c6x-dp-to-sp cpu rm (dp-src)))))

(defmacro from-int (fmt i)
  "I as FMT, with the inexact warning."
  `(let ((n ,i))
     (declare (type (signed-byte 64) n))
     (when (/= (logand (fflags int-to-f ,fmt rm n) +fflag-inexact+) 0) (fw+ +fw-inex+))
     (int-to-f ,fmt rm n)))
(defc6x intsp.l (:doc "intsp.L xsrc2, dst")
  (with-fp +cr-fadcr+ (set-rf! s dst (from-int :f32 (sext 32 (rf (xside s x) src2))))))
(defc6x intspu.l (:doc "intspu.L xsrc2, dst")
  (with-fp +cr-fadcr+ (set-rf! s dst (from-int :f32 (rf (xside s x) src2)))))
(defc6x intdp.l (:doc "intdp.L xsrc2, dst64")
  (with-fp +cr-fadcr+ (set-rf64! s dst (from-int :f64 (sext 32 (rf (xside s x) src2))))))
(defc6x intdpu.l (:doc "intdpu.L xsrc2, dst64")
  (with-fp +cr-fadcr+ (set-rf64! s dst (from-int :f64 (rf (xside s x) src2)))))

(defc6x spint.l (:doc "spint.L xsrc2, dst (rounded by RMODE)")
  (with-fp +cr-fadcr+ (set-rf! s dst (c6x-to-int-sp cpu rm (rf (xside s x) src2)))))
(defc6x sptrunc.l (:doc "sptrunc.L xsrc2, dst (toward zero)")
  (with-fp +cr-fadcr+ (set-rf! s dst (c6x-to-int-sp cpu 2 (rf (xside s x) src2)))))
(defc6x dpint.l (:doc "dpint.L src2_64, dst (rounded by RMODE)")
  (with-fp +cr-fadcr+ (set-rf! s dst (c6x-to-int-dp cpu rm (dp-src)))))
(defc6x dptrunc.l (:doc "dptrunc.L src2_64, dst (toward zero)")
  (with-fp +cr-fadcr+ (set-rf! s dst (c6x-to-int-dp cpu 2 (dp-src)))))
