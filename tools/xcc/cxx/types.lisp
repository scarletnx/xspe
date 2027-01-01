;;;; types.lisp - the C++ checker's types, hash-consed, target-derived from xcc::*targets* [N4950] 6.8
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A type is a number: an entry of the table times 4, plus the cv-qualifiers (1 const, 2 volatile), so
;;;; that two types are the same when their numbers are. An entry has a kind, a word A and a list of
;;;; types. The qualifiers of an array are its element's ([basic.type.qualifier]): an array entry has
;;;; none of its own. All sizes, alignments and signedness are derived from *CXX-TG* (xcc::tg-*).

(in-package :xcc.cxx)
;; *cxx-tg* is defined in parse.lisp and set by cxx-preprocess.

(def-enum-consts 1
  (+tk-error+ "after a reason")
  +tk-void+ +tk-nullptr+
  (+tk-arith+ "A: the arithmetic type, +A-...+")
  (+tk-ptr+ "the list: the pointee")
  +tk-lref+ +tk-rref+
  (+tk-array+ "A: the bound, or +NO-BOUND+; the list: the element")
  (+tk-func+ "A: +FN-...+; the list: the result and the parameters")
  (+tk-class+ "A: the class's entity")
  (+tk-enum+ "A: the enumeration's entity"))
(def-enum-consts 13
  (+tk-tparam+ "A: the place of a template's type parameter")
  (+tk-dep+ "a type-dependent type or expression in a template body")
  (+tk-memptr+ "A: class entity; the list: member type")
  (+tk-vector+ "GNU vector type: A is lane count; the list: element type")
  (+tk-complex+ "C99/GNU _Complex type; the list: element type"))

;; the arithmetic types; the integral ones in the order of their ranks
(def-enum-consts 0
  +a-bool+ +a-char+ +a-schar+ +a-uchar+ +a-char8+ +a-char16+ +a-char32+ +a-wchar+
  +a-short+ +a-ushort+ +a-int+ +a-uint+ +a-long+ +a-ulong+ +a-llong+ +a-ullong+
  +a-int128+ +a-uint128+ +a-float+ +a-double+ +a-ldouble+ +a-float128+
  +a-float16+ +a-bfloat16+ +a-float32+ +a-float64+ +a-float32x+ +a-float64x+
  +a-cfloat+ +a-cdouble+ +a-cldouble+)

(def-bit-flags +fn-variadic+ +fn-noexcept+ (+fn-const+ "a const member function's type")
               +fn-lref+ +fn-rref+ +fn-volatile+)

(defconstant +no-bound+ #xFFFFFFFF)
(defconstant +dep-bound+ #xFFFFFFFE "a value-dependent array bound in a template body")

(defconstant +const+ 1)
(defconstant +volatile+ 2)

(defconstant +ty-cap+ 262144)
(defconstant +ty-hash+ 524288)
(defarray8 *ty-kind* +ty-cap+)
(defarray *ty-a* +ty-cap+)
(defarray *ty-first* +ty-cap+)
(defarray *ty-n* +ty-cap+)
(defarray *ty-hash* +ty-hash+)
(defvar *nty* 0)
(defvar *types-dirty* 0)
(declaim (type (unsigned-byte 32) *nty* *types-dirty*))

(defun tkind (ty) (declare (type (unsigned-byte 32) ty)) (aref *ty-kind* (ash ty -2)))
(defun ta (ty) (declare (type (unsigned-byte 32) ty)) (aref *ty-a* (ash ty -2)))
(defun tn (ty) (declare (type (unsigned-byte 32) ty)) (aref *ty-n* (ash ty -2)))
(defun targ (ty i)
  (declare (type (unsigned-byte 32) ty i))
  (pl (aref *ty-first* (ash ty -2)) i))
(defun elem (ty) (declare (type (unsigned-byte 32) ty)) (targ ty 0))
(defun cv (ty) (declare (type (unsigned-byte 32) ty)) (logand ty 3))
(defun unqual (ty) (declare (type (unsigned-byte 32) ty)) (logandc2 ty 3))

(defun mk-type (kind a from)
  "the type of KIND and A whose list is the entries of *TMP* from FROM, which are popped"
  (declare (type (unsigned-byte 32) kind a from))
  (let ((n (- *ntmp* from)) (h 0))
    (declare (type (unsigned-byte 32) n h))
    (setq h (wrap 32 (+ (* kind 2654435761) (* a 40503))))
    (dotimes (i n)
      (setq h (wrap 32 (* (logxor h (aref *tmp* (+ from i))) 16777619))))
    (let ((slot (logand h (- +ty-hash+ 1))))
      (declare (type (unsigned-byte 32) slot))
      (loop
        (let ((e (aref *ty-hash* slot)))
          (declare (type (unsigned-byte 32) e))
          (when (= e 0) (return))
          (when (and (= (aref *ty-kind* e) kind) (= (aref *ty-a* e) a) (= (aref *ty-n* e) n))
            (let ((same 1) (at (aref *ty-first* e)))
              (declare (type (unsigned-byte 32) same at))
              (dotimes (i n)
                (when (/= (pl at i) (aref *tmp* (+ from i))) (setq same 0)))
              (when (= same 1)
                (setq *ntmp* from)
                (return-from mk-type (ash e 2))))))
        (setq slot (logand (+ slot 1) (- +ty-hash+ 1))))
      (when (>= *nty* (- +ty-cap+ 1))
        (fail-name +r-full+ 0 (xcc::lit-sym "ty"))
        (setq *ntmp* from)
        (return-from mk-type 4))
      (let ((e (+ *nty* 1)))
        (declare (type (unsigned-byte 32) e))
        (setq *nty* e)
        (setf (aref *ty-kind* e) kind (aref *ty-a* e) a (aref *ty-n* e) n)
        (setf (aref *ty-first* e) (lp-take-perm from))
        (setf (aref *ty-hash* slot) e)
        (ash e 2)))))

(defun mk0 (kind a) (declare (type (unsigned-byte 32) kind a)) (mk-type kind a *ntmp*))

(defun mk1 (kind a x)
  (declare (type (unsigned-byte 32) kind a x))
  (let ((from *ntmp*))
    (declare (type (unsigned-byte 32) from))
    (tmp-push x)
    (mk-type kind a from)))

(defconstant +t-error+ 4 "the first entry")
(defconstant +t-void+ 8)
(defconstant +t-nullptr+ 12)
(defconstant +t-dep+ 16)

(defun types-reset ()
  (when (/= *types-dirty* 0)
    (dotimes (i +ty-hash+) (setf (aref *ty-hash* i) 0)))
  (setq *types-dirty* 1 *nty* 0)
  (mk0 +tk-error+ 0)
  (mk0 +tk-void+ 0)
  (mk0 +tk-nullptr+ 0)
  (mk0 +tk-dep+ 0))

(defun arith (a) (declare (type (unsigned-byte 32) a)) (mk0 +tk-arith+ a))
(defun t-int () (arith +a-int+))
(defun t-bool () (arith +a-bool+))
(defun t-char () (arith +a-char+))
(defun t-ulong () (arith +a-ulong+))
(defun t-long () (arith +a-long+))
(defun t-size ()
  "target std::size_t type derived from *CXX-TG*"
  (let ((ps (xcc::tg-size-ptr *cxx-tg*)))
    (declare (type (unsigned-byte 32) ps))
    (cond ((= ps (a-size +a-int+)) (arith +a-uint+))
          ((= ps (a-size +a-long+)) (t-ulong))
          (t (arith +a-ullong+)))))

(defun add-cv (ty q)
  "TY with the qualifiers Q too"
  (declare (type (unsigned-byte 32) ty q))
  (let ((k (tkind ty)))
    (declare (type (unsigned-byte 32) k))
    (cond ((= q 0) ty)
          ((or (= k +tk-lref+) (= k +tk-rref+) (= k +tk-func+)) ty)
          ((= k +tk-array+) (array-of (add-cv (elem ty) q) (ta ty)))
          (t (logior ty q)))))

(defun array-of (e bound)
  (declare (type (unsigned-byte 32) e bound))
  (mk1 +tk-array+ bound e))
(defun vector-of (e lanes)
  (declare (type (unsigned-byte 32) e lanes))
  (mk1 +tk-vector+ lanes e))
(defun complex-of (e)
  (declare (type (unsigned-byte 32) e))
  (mk1 +tk-complex+ 0 e))
(defun ptr-to (x) (declare (type (unsigned-byte 32) x)) (mk1 +tk-ptr+ 0 x))
(defun memptr-of (cls x) (declare (type (unsigned-byte 32) cls x)) (mk1 +tk-memptr+ cls x))
(defun lref-to (x) (declare (type (unsigned-byte 32) x)) (mk1 +tk-lref+ 0 x))
(defun rref-to (x) (declare (type (unsigned-byte 32) x)) (mk1 +tk-rref+ 0 x))

(defun cv-of (ty)
  "the qualifiers of TY, of an array its element's"
  (declare (type (unsigned-byte 32) ty))
  (let ((x ty))
    (declare (type (unsigned-byte 32) x))
    (loop while (= (tkind x) +tk-array+) do (setq x (elem x)))
    (cv x)))

(defun strip-cv (ty)
  "TY without its qualifiers, also those of an array's elements"
  (declare (type (unsigned-byte 32) ty))
  (if (= (tkind ty) +tk-array+)
      (array-of (strip-cv (elem ty)) (ta ty))
      (unqual ty)))

(defun const-p (ty) (declare (type (unsigned-byte 32) ty)) (/= (logand (cv-of ty) +const+) 0))

(defun ref-p (ty)
  (declare (type (unsigned-byte 32) ty))
  (let ((k (tkind ty)))
    (declare (type (unsigned-byte 32) k))
    (or (= k +tk-lref+) (= k +tk-rref+))))

(defun deref-type (ty)
  "TY, or what the reference TY refers to"
  (declare (type (unsigned-byte 32) ty))
  (if (ref-p ty) (elem ty) ty))

(defun arith-p (ty) (declare (type (unsigned-byte 32) ty)) (= (tkind ty) +tk-arith+))
(defun integral-p (ty)
  (declare (type (unsigned-byte 32) ty))
  (and (= (tkind ty) +tk-arith+) (< (ta ty) +a-float+)))
(defun float-p (ty)
  (declare (type (unsigned-byte 32) ty))
  (and (= (tkind ty) +tk-arith+) (>= (ta ty) +a-float+)))
(defun ptr-p (ty) (declare (type (unsigned-byte 32) ty)) (= (tkind ty) +tk-ptr+))
(defun memptr-p (ty) (declare (type (unsigned-byte 32) ty)) (= (tkind ty) +tk-memptr+))
(defun class-p (ty) (declare (type (unsigned-byte 32) ty)) (= (tkind ty) +tk-class+))
(defun enum-p (ty) (declare (type (unsigned-byte 32) ty)) (= (tkind ty) +tk-enum+))
(defun func-p (ty) (declare (type (unsigned-byte 32) ty)) (= (tkind ty) +tk-func+))
(defun array-p (ty) (declare (type (unsigned-byte 32) ty)) (= (tkind ty) +tk-array+))
(defun vector-p (ty) (declare (type (unsigned-byte 32) ty)) (= (tkind ty) +tk-vector+))
(defun complex-p (ty) (declare (type (unsigned-byte 32) ty)) (= (tkind ty) +tk-complex+))
(defun void-p (ty) (declare (type (unsigned-byte 32) ty)) (= (tkind ty) +tk-void+))

(defun a-size (a)
  "size in bytes of arithmetic type A, derived from *CXX-TG*"
  (declare (type (unsigned-byte 32) a))
  (cond ((<= a +a-char8+) 1)
        ((= a +a-char16+) 2)
        ((or (= a +a-short+) (= a +a-ushort+)) (xcc::tg-size-short *cxx-tg*))
        ((= a +a-char32+) 4)
        ((= a +a-wchar+) (xcc::tg-size-wchar *cxx-tg*))
        ((or (= a +a-int+) (= a +a-uint+)) (xcc::tg-size-int *cxx-tg*))
        ((or (= a +a-long+) (= a +a-ulong+)) (xcc::tg-size-long *cxx-tg*))
        ((or (= a +a-llong+) (= a +a-ullong+)) (xcc::tg-size-llong *cxx-tg*))
        ((or (= a +a-int128+) (= a +a-uint128+)) 16)
        ((= a +a-float+) 4)
        ((= a +a-double+) 8)
        ((= a +a-ldouble+) (xcc::tg-size-ldouble *cxx-tg*))
        ((or (= a +a-float128+) (= a +a-float64x+)) 16)
        ((or (= a +a-float16+) (= a +a-bfloat16+)) 2)
        ((= a +a-float32+) 4)
        ((or (= a +a-float64+) (= a +a-float32x+)) 8)
        ((= a +a-cfloat+) 8)
        ((= a +a-cdouble+) 16)
        ((= a +a-cldouble+) (* 2 (xcc::tg-size-ldouble *cxx-tg*)))
        (t 8)))

(defun a-signed (a)
  "whether arithmetic type A is signed, derived from *CXX-TG*"
  (declare (type (unsigned-byte 32) a))
  (cond ((= a +a-char+) (/= (xcc::tg-plain-char-signed *cxx-tg*) 0))
        ((= a +a-wchar+) (not (xcc::tg-wchar-unsigned-p *cxx-tg*)))
        (t (or (= a +a-schar+) (= a +a-short+) (= a +a-int+) (= a +a-long+)
               (= a +a-llong+) (= a +a-int128+)))))

(defun a-rank (a)
  (declare (type (unsigned-byte 32) a))
  (cond ((= a +a-bool+) 0)
        ((<= a +a-char8+) 1)
        ((or (= a +a-char16+) (= a +a-short+) (= a +a-ushort+)) 2)
        ((or (= a +a-char32+) (= a +a-wchar+) (= a +a-int+) (= a +a-uint+)) 3)
        ((or (= a +a-long+) (= a +a-ulong+)) 4)
        ((or (= a +a-llong+) (= a +a-ullong+)) 5)
        (t 6)))

(defun a-bits (a) (declare (type (unsigned-byte 32) a)) (if (= a +a-bool+) 1 (* (xcc::tg-char-bits *cxx-tg*) (a-size a))))

(defun a-promoted (a)
  "the integral promotion of the integral type A ([conv.prom])"
  (declare (type (unsigned-byte 32) a))
  (cond ((>= a +a-int+) a)
        ((= a +a-char32+) +a-uint+)
        ((and (= a +a-wchar+) (xcc::tg-wchar-unsigned-p *cxx-tg*) (>= (a-size a) (a-size +a-int+))) +a-uint+)
        (t +a-int+)))

(defun a-unsigned-of (a)
  (declare (type (unsigned-byte 32) a))
  (cond ((= a +a-int+) +a-uint+)
        ((= a +a-long+) +a-ulong+)
        ((= a +a-llong+) +a-ullong+)
        ((= a +a-int128+) +a-uint128+)
        (t a)))

(defun a-common (x y)
  "the usual arithmetic conversions of the arithmetic types X and Y ([expr.arith.conv])"
  (declare (type (unsigned-byte 32) x y))
  (cond ((or (= x +a-cldouble+) (= y +a-cldouble+)) +a-cldouble+)
        ((or (= x +a-cdouble+) (= y +a-cdouble+)) +a-cdouble+)
        ((or (= x +a-cfloat+) (= y +a-cfloat+)) +a-cfloat+)
        ((or (= x +a-float128+) (= y +a-float128+)) +a-float128+)
        ((or (= x +a-float64x+) (= y +a-float64x+)) +a-float64x+)
        ((or (= x +a-ldouble+) (= y +a-ldouble+)) +a-ldouble+)
        ((or (= x +a-float64+) (= y +a-float64+)) +a-float64+)
        ((or (= x +a-float32x+) (= y +a-float32x+)) +a-float32x+)
        ((or (= x +a-double+) (= y +a-double+)) +a-double+)
        ((or (= x +a-float32+) (= y +a-float32+)) +a-float32+)
        ((or (= x +a-float+) (= y +a-float+)) +a-float+)
        ((or (= x +a-float16+) (= y +a-float16+)) +a-float16+)
        ((or (= x +a-bfloat16+) (= y +a-bfloat16+)) +a-bfloat16+)
        (t (let ((a (a-promoted x)) (b (a-promoted y)))
             (declare (type (unsigned-byte 32) a b))
             (cond ((= a b) a)
                   ((eq (a-signed a) (a-signed b)) (if (>= (a-rank a) (a-rank b)) a b))
                   (t (let ((s (if (a-signed a) a b)) (u (if (a-signed a) b a)))
                        (declare (type (unsigned-byte 32) s u))
                        (cond ((>= (a-rank u) (a-rank s)) u)
                              ((> (a-size s) (a-size u)) s)
                              (t (a-unsigned-of s))))))))))

;;; ---- writing ------------------------------------------------------------------------------------

(defun a-write (a)
  (declare (type (unsigned-byte 32) a))
  (case a
    (0 (host-write-string "bool")) (1 (host-write-string "char")) (2 (host-write-string "signed char"))
    (3 (host-write-string "unsigned char")) (4 (host-write-string "char8_t"))
    (5 (host-write-string "char16_t")) (6 (host-write-string "char32_t"))
    (7 (host-write-string "wchar_t")) (8 (host-write-string "short"))
    (9 (host-write-string "unsigned short")) (10 (host-write-string "int"))
    (11 (host-write-string "unsigned")) (12 (host-write-string "long"))
    (13 (host-write-string "unsigned long")) (14 (host-write-string "long long"))
    (15 (host-write-string "unsigned long long")) (16 (host-write-string "__int128"))
    (17 (host-write-string "unsigned __int128")) (18 (host-write-string "float"))
    (19 (host-write-string "double")) (20 (host-write-string "long double"))
    (21 (host-write-string "__float128")) (22 (host-write-string "_Float16"))
    (23 (host-write-string "__bf16")) (24 (host-write-string "_Float32"))
    (25 (host-write-string "_Float64")) (26 (host-write-string "_Float32x"))
    (27 (host-write-string "_Float64x")) (28 (host-write-string "_Complex float"))
    (29 (host-write-string "_Complex double")) (30 (host-write-string "_Complex long double"))
    (t (host-write-string "long double"))))
