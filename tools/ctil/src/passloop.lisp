;;;; passloop.lisp - rewritings of loops: byte gathers and scatters, byte copies, fission, widening, unswitching
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Each takes a DOTIMES as written and gives a form that does the same, or ABSENT. The memo (tag by tag) keeps the
;;;; form made, so that a loop lowered again gives the same one, whose gensyms keep their types. Tag 5 marks a loop that
;;;; no rewriting takes, tag 24 one that is not unswitched.

(in-package :ctil)

(defconstant +mt-plain+ 5 "a loop these rewritings made and leave as it is")
(defconstant +mt-be+ 6)
(defconstant +mt-copy+ 9)
(defconstant +mt-unswitch+ 23)
(defconstant +mt-switched+ 24 "a loop that is not unswitched (again)")
(defconstant +mt-fission+ 25)
(defconstant +mt-widen+ 26)

(defun dotimes-spec-p (form most)
  "FORM's spec is (var count) or, with MOST 3, (var count result)"
  (declare (type u32 form most))
  (let* ((spec (arg1 form)) (n (hp-length spec)))
    (declare (type u32 spec n))
    (and (h-consp spec) (>= n 2) (<= n most) (h-symbolp (hp-car spec)))))

(defun int-or-symbol-p (x) (declare (type u32 x)) (or (h-intp x) (h-symbolp x)))

(defun mask-size (mk)
  "M + 1 when the form MK is a constant M = 2^k - 1, k from 1 to 32; else 0"
  (declare (type u32 mk))
  (let ((v (const-int mk)))
    (declare (type u32 v))
    (if (and (/= v +absent+) (/= (hp-u64-p v) 0))
        (let ((m (hp-u64 v)))
          (declare (type u64 m))
          (if (and (/= m 0) (<= m #xFFFFFFFF))
              (let ((k (the u32 m)))
                (declare (type u32 k))
                (if (= (logand k (+ k 1)) 0) (+ k 1) 0))
              0))
        0)))

(defun const-form-p (f) (declare (type u32 f)) (/= (const-int f) +absent+))

(defun plus-i (f i)
  "the base B of F, (+ B I) or (+ I B): an integer or a symbol; else ABSENT"
  (declare (type u32 f i))
  (if (op2-is f (nm "+"))
      (let* ((x (arg1 f)) (y (arg2 f)) (b (cond ((= x i) y) ((= y i) x) (t +absent+))))
        (declare (type u32 x y b))
        (if (and (/= b +absent+) (int-or-symbol-p b) (/= b i)) b +absent+))
      +absent+))

(defun ldb-low-p (f width)
  "F is (ldb (byte WIDTH 0) x)"
  (declare (type u32 f width))
  (and (op2-is f (nm "LDB")) (op2-is (arg1 f) (nm "BYTE"))
       (/= (hp-int-is (arg1 (arg1 f)) width) 0) (/= (hp-int-is (arg2 (arg1 f)) 0) 0)))

(defun ldb32 (x) (declare (type u32 x)) (mk "LDB" (mk "BYTE" (hp-int 32) (hp-int 0)) x))

(defun plain-loop (form i n body)
  "(dotimes (I N) . BODY) at FORM's place, which no rewriting takes"
  (declare (type u32 form i n body))
  (let ((r (hp-copy-loc (hp-cons (cl-sym "DOTIMES") (hp-cons (hp-list i n) body)) form)))
    (declare (type u32 r))
    (memo-put r +mt-plain+ (cl-sym "T"))
    r))

;;; ---- byte gathers and scatters ------------------------------------------------------------------
;;;
;;; A loop that gathers N bytes of a byte array big-endian, a byte at a time, wrapping at the array's end (an SPU local
;;; store's load):
;;;   (dotimes (i n) (setq v (wrap w (logior (ash v 8) BYTE))))
;;; where BYTE expands to (aref a (logand (+ base i) m)), M = 2^k - 1 a constant and A a byte array of M + 1 elements,
;;; is lowered as
;;;   (let* ((#:n n) (#:b (logand base m)))
;;;     (if (and (<= #:n 16) (<= (+ #:b #:n) (+ m 1)))
;;;         (setq v (%be-gather w v a #:b #:n))    ; the bytes in one load and a byte swap
;;;         (dotimes (i #:n) BODY)))               ; the loop, where they wrap
;;; A and BASE (a symbol or an integer) are evaluated once: the loop changes only V. A store's loop,
;;;   (dotimes (i n) (setf BYTE (ldb (byte 8 (* 8 (- n 1 i))) v)))
;;; with N the loop's count, is lowered the same way with (%be-scatter a #:b #:n v), one byte swap and one store.

(defun wrapped-byte (f i)
  "the list (array base mask) of F, (aref array (logand (+ base I) mask)), when the mask fits; else NIL"
  (declare (type u32 f i))
  (if (and (op2-is f (nm "AREF")) (op2-is (arg2 f) (nm "LOGAND")))
      (let ((s (arg1 (arg2 f))) (mk (arg2 (arg2 f))))
        (declare (type u32 s mk))
        (unless (const-form-p mk) (let ((x s)) (declare (type u32 x)) (setq s mk mk x)))
        (if (= (mask-size mk) 0)
            +nil+
            (let ((b (plus-i s i)))
              (declare (type u32 b))
              (if (= b +absent+) +nil+ (hp-list (arg1 f) b mk)))))
      +nil+))

(defun be-rewrite (form i n place set op w v)
  "the loop FORM whose body SET moves the N bytes at PLACE, (array base mask), from V or, OP 1, into it (W wide)"
  (declare (type u32 form i n place set op w v))
  (let ((arr (hp-car place)) (base (arg1 place)) (mk (arg2 place)))
    (declare (type u32 arr base mk))
    (if (/= (byte-array-size arr 0) (mask-size mk))
        +absent+
        (let* ((nn (hp-gensym (nm "N"))) (bb (hp-gensym (nm "B")))
               (loop1 (plain-loop form i nn (hp-list set)))
               (test (mk "AND" (mk "<=" nn (hp-int 16))
                               (mk "<=" (mk "+" bb nn) (hp-int (the s64 (mask-size mk))))))
               (fast (if (= op 1)
                         (mk "SETQ" v (mk "%BE-GATHER" w v arr bb nn))
                         (mk "%BE-SCATTER" arr bb nn v)))
               (r (hp-copy-loc (mk "LET*" (hp-list (hp-list nn n) (hp-list bb (mk "LOGAND" base mk)))
                                          (mk "IF" test fast loop1))
                               form)))
          (declare (type u32 nn bb loop1 test fast r))
          (memo-put form +mt-be+ r)
          r))))

(defun shifted-left-8-p (f v)
  "F is (ash V 8)"
  (declare (type u32 f v))
  (and (op2-is f (nm "ASH")) (= (arg1 f) v) (/= (hp-int-is (arg2 f) 8) 0)))

(defun gather-rewrite (form i n set)
  (declare (type u32 form i n set))
  (let* ((v (arg1 set)) (wr (arg2 set)) (y (if (op2-is wr (nm "WRAP")) (arg2 wr) +nil+)))
    (declare (type u32 v wr y))
    (if (and (h-symbolp v) (/= v i) (op2-is wr (nm "WRAP")) (op2-is y (nm "LOGIOR")))
        (let* ((w (const-int (arg1 wr))) (swap (shifted-left-8-p (arg2 y) v))
               (p (if swap (arg2 y) (arg1 y))) (q (if swap (arg1 y) (arg2 y))))
          (declare (type u32 w p q) (type boolean swap))
          (if (and (/= w +absent+) (/= (hp-u64-p w) 0) (<= 1 (hp-u64 w) 128) (shifted-left-8-p p v))
              (let ((place (wrapped-byte (expand-to q (nm "AREF") (nm "AREF")) i)))
                (declare (type u32 place))
                (if (and (/= place +nil+) (/= (arg1 place) v) (not (tree-has (hp-car place) v))
                         (not (tree-has (hp-car place) i)) (not (tree-has n v)))
                    (be-rewrite form i n place set 1 (arg1 wr) v)
                    +absent+))
              +absent+))
        +absent+)))

(defun be-byte-shift-p (f n i)
  "F is (* 8 (- N 1 I)), either factor first"
  (declare (type u32 f n i))
  (if (op2-is f (nm "*"))
      (let ((d (cond ((/= (hp-int-is (arg1 f) 8) 0) (arg2 f)) ((/= (hp-int-is (arg2 f) 8) 0) (arg1 f)) (t +nil+))))
        (declare (type u32 d))
        (and (op-is d (nm "-")) (= (hp-length d) 4) (= (arg1 d) n) (/= (hp-int-is (arg2 d) 1) 0) (= (arg3 d) i)))
      nil))

(defun scatter-rewrite (form i n set)
  (declare (type u32 form i n set))
  (let ((val (arg2 set)))
    (declare (type u32 val))
    (if (and (op2-is val (nm "LDB")) (op2-is (arg1 val) (nm "BYTE")) (/= (hp-int-is (arg1 (arg1 val)) 8) 0)
             (h-symbolp n) (/= n i) (be-byte-shift-p (arg2 (arg1 val)) n i) (not (tree-has (arg2 val) i)))
        (let ((place (wrapped-byte (expand-to (arg1 set) (nm "AREF") (nm "AREF")) i)))
          (declare (type u32 place))
          (if (and (/= place +nil+) (not (tree-has (hp-car place) i)))
              (be-rewrite form i n place set 2 +nil+ (arg2 val))
              +absent+))
        +absent+)))

(defun be-loop-rewrite (form)
  (declare (type u32 form))
  (cond ((/= (memo-get form +mt-plain+) +absent+) +absent+)
        ((/= (memo-get form +mt-be+) +absent+) (memo-get form +mt-be+))
        ((and (dotimes-spec-p form 2) (= (hp-length form) 3))
         (let ((i (hp-car (arg1 form))) (n (arg1 (arg1 form))) (set (arg2 form)))
           (declare (type u32 i n set))
           (cond ((op2-is set (nm "SETQ")) (gather-rewrite form i n set))
                 ((op2-is set (nm "SETF")) (scatter-rewrite form i n set))
                 (t +absent+))))
        (t +absent+)))

;;; ---- places of a byte loop ----------------------------------------------------------------------
;;;
;;; A place is the list (array base mask size) of (aref array (logand (+ base i) mask)), a byte array of mask + 1
;;; elements, or, with mask ABSENT, of (aref array (+ base i)) or (aref array i), SIZE elements.

(defun byte-place (f i)
  "the place of F, a byte array's element at I; else NIL"
  (declare (type u32 f i))
  (setq f (expand-to f (nm "AREF") (nm "AREF")))
  (if (and (op2-is f (nm "AREF")) (not (tree-has (arg1 f) i)) (form-pure-p (arg1 f)))
      (let ((arr (arg1 f)) (s (arg2 f)) (mk +absent+) (want 0) (base +absent+))
        (declare (type u32 arr s mk base) (type u64 want))
        (when (op2-is s (nm "LOGAND"))
          (setq mk (arg2 s) s (arg1 s))
          (unless (const-form-p mk) (let ((x s)) (declare (type u32 x)) (setq s mk mk x)))
          (setq want (mask-size mk)))
        (setq base (if (= s i) (hp-int 0) (plus-i s i)))
        (if (or (= base +absent+) (and (/= mk +absent+) (= want 0)))
            +nil+
            (let ((size (byte-array-size arr 1)))
              (declare (type u64 size))
              (if (or (= size 0) (and (/= mk +absent+) (/= size want)))
                  +nil+
                  (hp-list arr base mk (hp-int (the s64 size)))))))
      +nil+))

(defun place-wraps-p (p) (declare (type u32 p)) (/= (arg2 p) +absent+))
(defun place-start (p)
  "the first element's index, a form"
  (declare (type u32 p))
  (if (place-wraps-p p) (mk "LOGAND" (arg1 p) (arg2 p)) (arg1 p)))

(defun place-fits (p nn bb)
  "a test, with no overflow: NN elements from BB on are in the array and do not wrap"
  (declare (type u32 p nn bb))
  (let ((some (mk ">=" nn (hp-int 0))) (fits (mk "<=" nn (mk "-" (arg3 p) bb))))
    (declare (type u32 some fits))
    (if (place-wraps-p p)
        (mk "AND" some fits)
        (mk "AND" some (mk ">=" bb (hp-int 0)) (mk "<=" bb (arg3 p)) fits))))

(defun place-at (p a b i)
  "the element of the place at I: its array is in the variable A, its start in B"
  (declare (type u32 p a b i))
  (mk "AREF" a (cond ((place-wraps-p p) (mk "LOGAND" (mk "+" b i) (arg2 p)))
                     ((/= (hp-int-is (arg1 p) 0) 0) i)
                     (t (mk "+" b i)))))

(defun guest-byte (f name i)
  "the base E of F, (NAME (ldb (byte 32 0) (+ E I)) ...), a host's access of the guest's memory; else ABSENT"
  (declare (type u32 f name i))
  (if (op-is f name)
      (let ((addr (arg1 f)))
        (declare (type u32 addr))
        (dotimes (k 8)
          (when (and (h-consp addr) (not (op-is addr (nm "LDB")))) (setq addr (mexpand1 addr (cur-fenv)))))
        (cond ((not (ldb-low-p addr 32)) +absent+)
              ((= (arg2 addr) i) (hp-int 0))
              (t (plus-i (arg2 addr) i))))
      +absent+))

(defun guest-read (f i)
  "GUEST-BYTE of F, a read of one byte"
  (declare (type u32 f i))
  (if (= (hp-length f) 2) (guest-byte f (nm "HOST-MEM-READ8") i) +absent+))

;;; ---- byte copies: a loop that reads or writes the guest's memory a byte at a time as one copy -----

(defun copy-loop (form i n op p e)
  "the copy OP of N bytes between the place P and the guest's memory at E, and FORM's loop where they do not fit"
  (declare (type u32 form i n op p e))
  (let* ((nn (hp-gensym (nm "N"))) (bb (hp-gensym (nm "B")))
         (loop1 (plain-loop form i nn (hp-list (copy-tree-loc (arg2 form)))))
         (fast (hp-copy-loc (hp-list op (hp-car p) bb e nn) form))
         (r (hp-copy-loc (mk "LET*" (hp-list (hp-list nn n) (hp-list bb (place-start p)))
                                    (mk "IF" (place-fits p nn bb) fast loop1))
                         form)))
    (declare (type u32 nn bb loop1 fast r))
    (memo-put loop1 +mt-switched+ (cl-sym "T"))
    (memo-put form +mt-copy+ r)
    r))

(defun copy-rewrite (form)
  (declare (type u32 form))
  (cond
    ((/= (memo-get form +mt-plain+) +absent+) +absent+)
    ((/= (memo-get form +mt-copy+) +absent+) (memo-get form +mt-copy+))
    ((and (dotimes-spec-p form 2) (= (hp-length form) 3))
     (let* ((i (hp-car (arg1 form))) (n (arg1 (arg1 form)))
            (f (expand-to (arg2 form) (nm "SETF") (nm "HOST-MEM-WRITE8"))) (p +nil+) (e +absent+) (op +nil+))
       (declare (type u32 i n f p e op))
       (cond ((op2-is f (nm "SETF"))
              (let ((val (expand-to (arg2 f) (nm "HOST-MEM-READ8") (nm "HOST-MEM-READ8"))))
                (declare (type u32 val))
                (setq p (byte-place (arg1 f) i) op (cl-sym "%MEM-GET"))
                (when (/= p +nil+) (setq e (guest-read val i)))))
             ((and (= (hp-length f) 3) (/= (guest-byte f (nm "HOST-MEM-WRITE8") i) +absent+)
                   (ldb-low-p (arg2 f) 8))
              (setq e (guest-byte f (nm "HOST-MEM-WRITE8") i) op (cl-sym "%MEM-PUT")
                    p (byte-place (arg2 (arg2 f)) i))))
       (if (or (= p +nil+) (= e +absent+) (tree-has n i)) +absent+ (copy-loop form i n op p e))))
    (t +absent+)))

;;; ---- fission ------------------------------------------------------------------------------------
;;;
;;; A counted loop that reads the guest's memory a byte at a time into two or more byte arrays, provably apart:
;;;   (dotimes (i n) (let ((b (mem-read 8 (+ e i)))) (setf place1 b place2 b ...)))
;;;   (dotimes (i n) (setf place1 (mem-read 8 (+ e i))) (setf place2 place1))
;;; is a loop from the memory into place1, which COPY-REWRITE makes one copy, and a loop from place1 into each other
;;; place. The tests before them keep place1 from wrapping onto itself and a plain place from trapping out of order.

(defconstant +most-places+ 4)

(defun slot-root (name k)
  "the structure that NAME includes and that first has slot K"
  (declare (type u32 name k))
  (let ((more t))
    (declare (type boolean more))
    (loop while (and more (h-symbolp name) (/= name +nil+))
          do (let ((p (struct-parent name)))
               (declare (type u32 p))
               (if (and (/= p +nil+) (h-symbolp p) (< k (hp-length (struct-slots p)))) (setq name p) (setq more nil))))
    name))

(defun slot-of (type k)
  "(root . K) for 'TYPE's slot K, K an integer's handle; else NIL"
  (declare (type u32 type k))
  (let ((idx (small-index k)))
    (declare (type u32 idx))
    (if (and (/= idx #xFFFFFFFF) (op-is type (nm "QUOTE")) (h-symbolp (arg1 type)))
        (hp-cons (slot-root (arg1 type) idx) k)
        +nil+)))

(defun reader-slot (op)
  "(root . slot) when OP is DEFSTRUCT's reader of a slot; else NIL"
  (declare (type u32 op))
  (if (and (h-symbolp op) (/= (logand (sym-flags op) +sf-fbound+) 0) (= (h-kind (sym-fn op)) +k-fn+)
           (/= (fn-body (sym-fn op)) +absent+))
      (let* ((ps (fn-params (sym-fn op))) (forms (body-forms (fn-body (sym-fn op)))) (e (hp-car forms)))
        (declare (type u32 ps forms e))
        (if (and (h-consp ps) (= (hp-cdr ps) +nil+) (h-symbolp (hp-car ps)) (h-consp forms) (= (hp-cdr forms) +nil+))
            (progn
              (loop while (and (or (op-is e (nm "BLOCK")) (op-is e (nm "THE"))) (= (hp-length e) 3))
                    do (setq e (arg2 e)))
              (if (and (op-is e (nm "%STRUCT-REF")) (= (hp-length e) 4) (= (arg1 e) (hp-car ps)))
                  (slot-of (arg2 e) (arg3 e))
                  +nil+))
            +nil+))
      +nil+))

;; where an array is: the cons (what . K), the slot K of the structure WHAT, or K NIL and WHAT the symbol of a global or
;; of a block's own array; NIL when it may be any
(defun array-origin (a)
  (declare (type u32 a))
  (let ((more t))
    (declare (type boolean more))
    (dotimes (k 8)
      (when (and more (h-consp a))
        (let ((m (mexpand1 a (cur-fenv))))
          (declare (type u32 m))
          (if (= m a) (setq more nil) (setq a m))))))
  (cond ((h-symbolp a)
         (let ((v (cur-var a)))
           (declare (type u32 v))
           (if (or (= v 2) (and (= v 0) (/= (logand (sym-flags a) +sf-bound+) 0))) (hp-list a) +nil+)))
        ((not (h-consp a)) +nil+)
        ((not (h-symbolp (hp-car a))) +nil+)
        ((and (op-is a (nm "%STRUCT-REF")) (= (hp-length a) 4)) (slot-of (arg2 a) (arg3 a)))
        ((= (hp-length a) 2) (reader-slot (hp-car a)))
        (t +nil+)))

(defun arrays-apart-p (a b)
  "A and B are provably not the same array"
  (declare (type u32 a b))
  (let ((x (array-origin a)) (y (array-origin b)))
    (declare (type u32 x y))
    (and (/= x +nil+) (/= y +nil+) (or (/= (hp-car x) (hp-car y)) (/= (hp-cdr x) (hp-cdr y))))))

(defun setf-places (forms b)
  "the places that FORMS, each a SETF, all set to the variable B, in order; NIL when a form does another thing"
  (declare (type u32 forms b))
  (let ((r +nil+) (ok t))
    (declare (type u32 r) (type boolean ok))
    (loop while (and ok (h-consp forms))
          do (let* ((f (hp-car forms)) (p (hp-cdr f)))
               (declare (type u32 f p))
               (if (and (op-is f (nm "SETF")) (h-consp p) (= (logand (hp-length p) 1) 0))
                   (loop while (h-consp p)
                         do (cond ((= (arg1 p) b) (setq r (hp-cons (hp-car p) r) p (hp-cdr (hp-cdr p))))
                                  (t (setq ok nil p +nil+))))
                   (setq ok nil))
               (setq forms (hp-cdr forms))))
    (if ok (hp-reverse r) +nil+)))

(defun setf-chain (forms p0)
  "the places that FORMS, each (setf place P0), set, in order; NIL when a form does another thing"
  (declare (type u32 forms p0))
  (let ((r +nil+) (ok t))
    (declare (type u32 r) (type boolean ok))
    (loop while (and ok (h-consp forms))
          do (let ((f (hp-car forms)))
               (declare (type u32 f))
               (if (and (op2-is f (nm "SETF")) (/= (hp-equal (arg2 f) p0) 0))
                   (setq r (hp-cons (arg1 f) r) forms (hp-cdr forms))
                   (setq ok nil))))
    (if ok (hp-reverse r) +nil+)))

(defun fission-places (forms i b)
  "the places of the list FORMS, apart from each other; NIL when one is no byte array's, or uses B (unless NIL)"
  (declare (type u32 forms i b))
  (let ((r +nil+) (ok (<= 2 (hp-length forms) +most-places+)))
    (declare (type u32 r) (type boolean ok))
    (loop while (and ok (h-consp forms))
          do (let ((p (byte-place (hp-car forms) i)))
               (declare (type u32 p))
               (if (or (= p +nil+) (and (/= b +nil+) (or (tree-has (hp-car p) b) (= (arg1 p) b))))
                   (setq ok nil)
                   (setq r (hp-cons p r) forms (hp-cdr forms)))))
    (setq r (hp-reverse r))
    (let ((x r))
      (declare (type u32 x))
      (loop while (and ok (h-consp x))
            do (let ((y (hp-cdr x)))
                 (declare (type u32 y))
                 (loop while (and ok (h-consp y))
                       do (unless (arrays-apart-p (hp-car (hp-car x)) (hp-car (hp-car y))) (setq ok nil))
                          (setq y (hp-cdr y)))
                 (setq x (hp-cdr x)))))
    (if ok r +nil+)))

(defun fission-form (form i n e op places body)
  "FORM's loop as one from the guest's memory at E, read by OP, into the first of PLACES, and one from it into each other"
  (declare (type u32 form i n e op places body))
  (let* ((nn (hp-gensym (nm "N"))) (ee (hp-gensym (nm "E")))
         (binds (hp-list (hp-list ee e) (hp-list nn n))) ; the last first, as TESTS and LOOPS
         (tests +nil+) (loops +nil+) (from +nil+) (l places))
    (declare (type u32 nn ee binds tests loops from l))
    (loop while (h-consp l)
          do (let* ((p (hp-car l)) (a (hp-gensym (nm "A"))) (b (hp-gensym (nm "B"))) (to (place-at p a b i))
                    (one (= from +nil+))
                    (val (if one (hp-list op (ldb32 (mk "+" ee i))) (copy-tree-loc from)))
                    (set (hp-copy-loc (mk "SETF" to val) form))
                    (loop1 (if one
                               (hp-copy-loc (mk "DOTIMES" (hp-list i nn) set) form)
                               (plain-loop form i nn (hp-list set)))))
               (declare (type u32 p a b to val set loop1) (type boolean one))
               (memo-put loop1 +mt-switched+ (cl-sym "T"))
               (setq binds (hp-cons (hp-list b (place-start p)) (hp-cons (hp-list a (hp-car p)) binds))
                     loops (hp-cons loop1 loops))
               (when (or one (not (place-wraps-p p))) (setq tests (hp-cons (place-fits p nn b) tests)))
               (when one (setq from (place-at p a b i)))
               (setq l (hp-cdr l))))
    (setq tests (if (= (hp-cdr tests) +nil+) (hp-car tests) (hp-cons (cl-sym "AND") (hp-reverse tests))))
    (let* ((fast (hp-copy-loc (hp-cons (cl-sym "PROGN") (hp-reverse loops)) form))
           (slow (plain-loop form i nn (copy-tree-loc body)))
           (r (hp-copy-loc (mk "LET*" (hp-reverse binds) (mk "IF" tests fast slow)) form)))
      (declare (type u32 fast slow r))
      (memo-put slow +mt-switched+ (cl-sym "T"))
      (memo-put form +mt-fission+ r)
      r)))

(defun fission-of (form i n body)
  (declare (type u32 form i n body))
  (let* ((f (hp-car body)) (read +nil+) (e +absent+) (b +nil+) (places +nil+))
    (declare (type u32 f read e b places))
    (cond ((and (= (hp-cdr body) +nil+) (or (op-is f (nm "LET")) (op-is f (nm "LET*"))))
           (let* ((binds (arg1 f)) (x (hp-car binds)))
             (declare (type u32 binds x))
             (when (and (h-consp binds) (= (hp-cdr binds) +nil+) (h-consp x) (= (hp-length x) 2)
                        (h-symbolp (hp-car x)) (/= (hp-car x) i))
               (setq b (hp-car x) read (expand-to (arg1 x) (nm "HOST-MEM-READ8") (nm "HOST-MEM-READ8"))
                     e (guest-read read i))
               (when (and (/= e +absent+) (/= e b))
                 (setq places (setf-places (body-forms (hp-cdr (hp-cdr f))) b))))))
          ((op2-is f (nm "SETF"))
           (setq read (expand-to (arg2 f) (nm "HOST-MEM-READ8") (nm "HOST-MEM-READ8")) e (guest-read read i))
           (when (and (/= e +absent+) (h-consp (hp-cdr body)))
             (let ((more (setf-chain (hp-cdr body) (arg1 f))))
               (declare (type u32 more))
               (when (/= more +nil+) (setq places (hp-cons (arg1 f) more)))))))
    (when (/= places +nil+) (setq places (fission-places places i b)))
    (if (= places +nil+) +absent+ (fission-form form i n e (hp-car read) places body))))

(defun fission-rewrite (form)
  (declare (type u32 form))
  (cond ((/= (memo-get form +mt-plain+) +absent+) +absent+)
        ((/= (memo-get form +mt-fission+) +absent+) (memo-get form +mt-fission+))
        ((dotimes-spec-p form 2)
         (let* ((i (hp-car (arg1 form))) (n (arg1 (arg1 form))) (b (hp-cdr (hp-cdr form))) (body (body-forms b)))
           (declare (type u32 i n b body))
           (if (or (tree-has n i) (/= (body-decls b) +nil+) (not (h-consp body)))
               +absent+
               (fission-of form i n body))))
        (t +absent+)))

;;; ---- widening -----------------------------------------------------------------------------------
;;;
;;; A loop that compares a byte array with the guest's memory and leaves at the first difference (an SPU's lock line):
;;;   (dotimes (i n res) (unless (= (aref a (+ b i)) (mem-read 8 (+ e i))) (return mis)))
;;; compares 64 bits at a time (%BE-WORD64 with HOST-MEM-READ64), then the bytes left; the loop as written runs when N
;;; is below 8 or the elements wrap or are not all in the array.

(defun exit-value-ok (f i)
  "F leaves a block, with a value that does not use I"
  (declare (type u32 f i))
  (let ((n (hp-length f)))
    (declare (type u32 n))
    (cond ((op-is f (nm "RETURN")) (and (<= n 2) (not (tree-has (arg1 f) i))))
          ((op-is f (nm "RETURN-FROM")) (and (<= 2 n 3) (h-symbolp (arg1 f)) (not (tree-has (arg2 f) i))))
          (t nil))))

(defun exit-to (f done)
  "F, a RETURN or a RETURN-FROM, for a loop inside the block DONE"
  (declare (type u32 f done))
  (if (op-is f (nm "RETURN"))
      (mk "RETURN-FROM" done (copy-tree-loc (arg1 f)))
      (mk "RETURN-FROM" (if (= (arg1 f) +nil+) done (arg1 f)) (copy-tree-loc (arg2 f)))))

(defun widen-form (form p e read8 read64 out)
  "FORM's loop on the place P and the guest's memory at E, which leaves with OUT"
  (declare (type u32 form p e read8 read64 out))
  (let* ((spec (arg1 form)) (i (hp-car spec)) (n (arg1 spec)) (res (arg2 spec)) (with-res (= (hp-length spec) 3))
         (done (hp-gensym (nm "DONE"))) (nn (hp-gensym (nm "N"))) (aa (hp-gensym (nm "A"))) (bb (hp-gensym (nm "B")))
         (ee (hp-gensym (nm "E"))) (ww (hp-gensym (nm "W"))) (tt (hp-gensym (nm "T"))) (kk (hp-gensym (nm "K")))
         (jj (hp-gensym (nm "J"))) (rem1 (hp-gensym (nm "REM"))) (o (hp-gensym (nm "O"))) (o2 (hp-gensym (nm "O")))
         (words
           (plain-loop form kk ww
                       (hp-list
                        (mk "LET" (hp-list (hp-list o (mk "ASH" kk (hp-int 3))))
                            (mk "UNLESS" (mk "=" (hp-copy-loc (mk "%BE-WORD64" aa (mk "+" bb o)) form)
                                                 (hp-list read64 (ldb32 (mk "+" ee o))))
                                (exit-to out done))))))
         (bytes
           (plain-loop form jj tt
                       (hp-list
                        (mk "LET" (hp-list (hp-list o2 (mk "+" rem1 jj)))
                            (mk "UNLESS" (mk "=" (mk "AREF" aa (mk "+" bb o2)) (hp-list read8 (ldb32 (mk "+" ee o2))))
                                (exit-to out done))))))
         (tail (mk "WHEN" (mk ">" tt (hp-int 0))
                   (mk "LET" (hp-list (hp-list rem1 (mk "ASH" ww (hp-int 3)))) bytes)))
         (fast (mk "LET" (hp-list (hp-list ww (mk "ASH" nn (hp-int -3))) (hp-list tt (mk "LOGAND" nn (hp-int 7))))
                   (mk "PROGN" words tail (copy-tree-loc res))))
         (slow (hp-copy-loc (mk "DOTIMES" (if with-res (hp-list i nn (copy-tree-loc res)) (hp-list i nn))
                                (copy-tree-loc (hp-car (body-forms (hp-cdr (hp-cdr form))))))
                            form))
         (test (mk "AND" (mk ">=" nn (hp-int 8)) (place-fits p nn bb)))
         (r (hp-copy-loc
             (mk "BLOCK" done
                 (mk "LET*" (hp-list (hp-list nn n) (hp-list aa (hp-car p)) (hp-list bb (place-start p)) (hp-list ee e))
                     (mk "IF" test fast slow)))
             form)))
    (declare (type u32 spec i n res done nn aa bb ee ww tt kk jj rem1 o o2 words bytes tail fast slow test r)
             (type boolean with-res))
    (memo-put words +mt-switched+ (cl-sym "T"))
    (memo-put bytes +mt-switched+ (cl-sym "T"))
    (memo-put slow +mt-plain+ (cl-sym "T"))
    (memo-put slow +mt-switched+ (cl-sym "T"))
    (memo-put form +mt-widen+ r)
    r))

(defun widen-of (form test out equal-stays)
  "FORM's loop, which leaves with OUT where TEST, (= x y) with EQUAL-STAYS or (/= x y), says that two bytes differ"
  (declare (type u32 form test out) (type boolean equal-stays))
  (let ((i (hp-car (arg1 form))))
    (declare (type u32 i))
    (if (and (op2-is test (if equal-stays (nm "=") (nm "/="))) (exit-value-ok out i))
        (let* ((x (expand-to (arg1 test) (nm "HOST-MEM-READ8") (nm "AREF")))
               (y (expand-to (arg2 test) (nm "HOST-MEM-READ8") (nm "AREF")))
               (read y) (e (guest-read y i)) (p (if (/= e +absent+) (byte-place x i) +nil+)))
          (declare (type u32 x y read e p))
          (when (= p +nil+)
            (setq read x e (guest-read x i) p (if (/= e +absent+) (byte-place y i) +nil+)))
          (let ((read64 (if (/= p +nil+) (defhost-named (hp-car read) (nm "HOST-MEM-READ64")) +absent+)))
            (declare (type u32 read64))
            (if (= read64 +absent+) +absent+ (widen-form form p e (hp-car read) read64 out))))
        +absent+)))

(defun widen-rewrite (form)
  (declare (type u32 form))
  (cond
    ((/= (memo-get form +mt-plain+) +absent+) +absent+)
    ((/= (memo-get form +mt-widen+) +absent+) (memo-get form +mt-widen+))
    ((dotimes-spec-p form 3)
     (let* ((spec (arg1 form)) (i (hp-car spec)) (b (hp-cdr (hp-cdr form))) (body (body-forms b)) (f (hp-car body))
            (n (hp-length f)))
       (declare (type u32 spec i b body f n))
       (cond ((or (tree-has (arg1 spec) i) (tree-has (arg2 spec) i) (/= (body-decls b) +nil+)
                  (not (h-consp body)) (/= (hp-cdr body) +nil+))
              +absent+)
             ((and (op-is f (nm "UNLESS")) (= n 3)) (widen-of form (arg1 f) (arg2 f) t))
             ((and (op-is f (nm "WHEN")) (= n 3)) (widen-of form (arg1 f) (arg2 f) nil))
             ((and (op-is f (nm "IF")) (= n 4) (= (arg2 f) +nil+)) (widen-of form (arg1 f) (arg3 f) t))
             ((and (op-is f (nm "IF")) (or (= n 3) (and (= n 4) (= (arg3 f) +nil+))))
              (widen-of form (arg1 f) (arg2 f) nil))
             ((and (op-is f (nm "COND")) (= n 2) (h-consp (arg1 f)) (= (hp-length (arg1 f)) 2)
                   (/= (hp-car (arg1 f)) (cl-sym "T")))
              (widen-of form (hp-car (arg1 f)) (arg1 (arg1 f)) nil))
             ((and (op-is f (nm "COND")) (= n 3) (h-consp (arg1 f)) (= (hp-length (arg1 f)) 2)
                   (= (arg1 (arg1 f)) +nil+) (h-consp (arg2 f)) (= (hp-length (arg2 f)) 2)
                   (= (hp-car (arg2 f)) (cl-sym "T")))
              (widen-of form (hp-car (arg1 f)) (arg1 (arg2 f)) t))
             ((and (op-is f (nm "CASE")) (= n 3) (h-consp (arg2 f)) (= (hp-length (arg2 f)) 2)
                   (h-intp (hp-car (arg2 f))))
              (widen-of form (mk "=" (arg1 f) (hp-car (arg2 f))) (arg1 (arg2 f)) nil))
             (t +absent+))))
    (t +absent+)))

;;; ---- unswitching --------------------------------------------------------------------------------
;;;
;;; A branch (IF, WHEN, UNLESS) of a loop's body whose condition no iteration changes leaves the loop:
;;;   (let ((#:n count))
;;;     (if (> #:n 0)
;;;         (if cond (dotimes (i #:n [res]) body-true) (dotimes (i #:n [res]) body-false))
;;;         [nil or (dotimes (i 0 res))]))
;;; The condition must be pure and free of traps, and read variables, globals and structures' slots that the body, with
;;; the functions it calls, does not set. The loops made are not unswitched again (+MT-SWITCHED+), so the code at most
;;; doubles. What a condition reads is a list (vars slots global): the variables, the slots as (root . index), and T when
;;; a variable is a global.

(defconstant +most-body+ 256 "conses of a loop's body")

(defun reads-var (rd v) (declare (type u32 rd v)) (hp-memq v (hp-car rd)))
(defun reads-slot (rd slot)
  "RD has the slot (root . index) SLOT"
  (declare (type u32 rd slot))
  (let ((l (arg1 rd)) (r nil))
    (declare (type u32 l) (type boolean r))
    (loop while (and (not r) (h-consp l))
          do (when (and (= (hp-car (hp-car l)) (hp-car slot)) (= (hp-cdr (hp-car l)) (hp-cdr slot))) (setq r t))
             (setq l (hp-cdr l)))
    r))
(defun add-var (rd v)
  (declare (type u32 rd v))
  (unless (reads-var rd v) (hp-set-car rd (hp-cons v (hp-car rd))))
  0)
(defun add-slot (rd slot)
  (declare (type u32 rd slot))
  (unless (reads-slot rd slot) (hp-set-car (hp-cdr rd) (hp-cons slot (arg1 rd))))
  0)
(defun reads-global-p (rd) (declare (type u32 rd)) (/= (arg2 rd) +nil+))
(defun reads-state-p (rd) (declare (type u32 rd)) (or (reads-global-p rd) (/= (arg1 rd) +nil+)))

(defun literal-p (f)
  (declare (type u32 f))
  (or (= f +nil+) (= f (cl-sym "T")) (h-intp f) (= (h-kind f) +k-flt+) (/= (sym-keyword-p f) 0)))

(defun constant-form-p (f fenv depth)
  "F is a constant the lowering folds: a branch on it is none"
  (declare (type u32 f fenv depth))
  (cond ((> depth 32) nil)
        ((literal-p f) t)
        ((h-symbolp f) (or (const-form-p f) (/= (const-kw-p f) 0)))
        ((not (and (h-consp f) (h-symbolp (hp-car f)))) nil)
        ((op-is f (nm "QUOTE")) t)
        ((or (const-form-p f) (/= (const-kw-p f) 0)) t)
        (t
         (let ((m (if (= (logand (sym-flags (hp-car f)) +sf-specop+) 0) (mexpand1 f fenv) f)) (a (hp-cdr f)) (ok t))
           (declare (type u32 m a) (type boolean ok))
           (cond ((/= m f) (constant-form-p m fenv (+ depth 1)))
                 ((or (op-is f (nm "LET")) (op-is f (nm "LET*"))) nil)
                 (t (loop while (and ok (h-consp a))
                          do (setq ok (constant-form-p (hp-car a) fenv (+ depth 1)) a (hp-cdr a)))
                    ok))))))

(defun small-constant (f)
  "the constant F when it is from 0 to 100000; else #xFFFFFFFF"
  (declare (type u32 f))
  (let* ((v (const-int f)) (k (if (= v +absent+) #xFFFFFFFF (small-index v))))
    (declare (type u32 v k))
    (if (> k 100000) #xFFFFFFFF k)))

(defun plain-op-p (n)
  "N names a function of integers that never traps"
  (declare (type u32 n))
  (or (= n (nm "=")) (= n (nm "/=")) (= n (nm "<")) (= n (nm "<=")) (= n (nm ">")) (= n (nm ">=")) (= n (nm "EQ"))
      (= n (nm "EQL")) (= n (nm "NOT")) (= n (nm "NULL")) (= n (nm "ZEROP")) (= n (nm "PLUSP")) (= n (nm "MINUSP"))
      (= n (nm "EVENP")) (= n (nm "ODDP")) (= n (nm "LOGAND")) (= n (nm "LOGIOR")) (= n (nm "LOGXOR"))
      (= n (nm "LOGNOT")) (= n (nm "LOGTEST")) (= n (nm "LOGCOUNT")) (= n (nm "INTEGER-LENGTH"))))

;; the condition's walk: SHADOWED are the variables that the loop's body binds around it, LOCALS its own, RD what it
;; reads
(defun cond-all-ok (l fenv shadowed locals rd depth)
  (declare (type u32 l fenv shadowed locals rd depth))
  (let ((ok t))
    (declare (type boolean ok))
    (loop while (and ok (h-consp l))
          do (setq ok (cond-ok (hp-car l) fenv shadowed locals rd depth) l (hp-cdr l)))
    ok))

(defun cond-var-ok (v shadowed locals rd)
  (declare (type u32 v shadowed locals rd))
  (cond ((hp-memq v locals) t)
        ((hp-memq v shadowed) nil)
        ((/= (logand (sym-flags v) +sf-const+) 0) t)
        ((/= (cur-var v) 0) (add-var rd v) t)
        ((= (logand (sym-flags v) (logior +sf-special+ +sf-bound+)) (logior +sf-special+ +sf-bound+))
         (add-var rd v)
         (hp-set-car (hp-cdr (hp-cdr rd)) (cl-sym "T"))
         t)
        (t nil)))

(defun cond-let-ok (f fenv shadowed locals rd depth)
  (declare (type u32 f fenv shadowed locals rd depth))
  (let ((l (arg1 f)) (lv locals) (ok t) (seq (op-is f (nm "LET*"))))
    (declare (type u32 l lv) (type boolean ok seq))
    (loop while (and ok (h-consp l))
          do (let ((x (hp-car l)))
               (declare (type u32 x))
               (cond ((not (h-symbolp (binding-name x))) (setq ok nil))
                     ((h-consp x) (setq ok (cond-ok (arg1 x) fenv shadowed (if seq lv locals) rd depth))))
               (setq lv (hp-cons (binding-name x) lv) l (hp-cdr l))))
    (and ok (cond-all-ok (body-forms (hp-cdr (hp-cdr f))) fenv shadowed lv rd depth))))

(defun cond-ok (f fenv shadowed locals rd depth)
  "the condition F is pure and free of traps and reads no variable of SHADOWED; what it reads goes to RD"
  (declare (type u32 f fenv shadowed locals rd depth))
  (cond
    ((> depth 64) nil)
    ((literal-p f) t)
    ((h-symbolp f) (cond-var-ok f shadowed locals rd))
    ((not (and (h-consp f) (h-symbolp (hp-car f)))) nil)
    (t
     (let* ((op (hp-car f)) (n (sym-name op)) (a (hp-cdr f)) (na (hp-length a)) (d (+ depth 1)))
       (declare (type u32 op n a na d))
       (cond
         ((= n (nm "QUOTE")) t)
         ((/= (logand (sym-flags op) +sf-specop+) 0)
          (cond ((or (and (= n (nm "IF")) (<= 2 na 3)) (= n (nm "PROGN")))
                 (cond-all-ok a fenv shadowed locals rd d))
                ((or (= n (nm "LET")) (= n (nm "LET*"))) (cond-let-ok f fenv shadowed locals rd d))
                ((= n (nm "MACROLET"))
                 (cond-all-ok (body-forms (hp-cdr a)) (fenv-macrolet (hp-car a) fenv) shadowed locals rd d))
                (t nil)))
         ((and (= n (nm "LOGBITP")) (= na 2))
          (and (/= (small-constant (hp-car a)) #xFFFFFFFF) (cond-ok (arg1 a) fenv shadowed locals rd d)))
         ((and (= n (nm "LDB")) (= na 2))
          (let ((bs (hp-car a)))
            (declare (type u32 bs))
            (and (op2-is bs (nm "BYTE")) (<= (small-constant (arg1 bs)) 64)
                 (/= (small-constant (arg2 bs)) #xFFFFFFFF) (cond-ok (arg1 a) fenv shadowed locals rd d))))
         ((and (= n (nm "%STRUCT-REF")) (= na 3))
          (let ((slot (slot-of (arg1 a) (arg2 a))))
            (declare (type u32 slot))
            (cond ((= slot +nil+) nil)
                  ((cond-ok (hp-car a) fenv shadowed locals rd d) (add-slot rd slot) t)
                  (t nil))))
         ((plain-op-p n) (cond-all-ok a fenv shadowed locals rd d))
         (t
          (let ((m (mexpand1 f fenv)))
            (declare (type u32 m))
            (if (/= m f)
                (cond-ok m fenv shadowed locals rd d)
                (let ((slot (if (= na 1) (reader-slot op) +nil+)))
                  (declare (type u32 slot))
                  (cond ((= slot +nil+) nil)
                        ((cond-ok (hp-car a) fenv shadowed locals rd d) (add-slot rd slot) t)
                        (t nil)))))))))))

(defun host-keeps-state-p (op)
  "the host's function OP sets no global and no slot"
  (declare (type u32 op))
  (let ((n (sym-name op)))
    (declare (type u32 n))
    (or (hp-memq op (core-value (nm "*CTIL-STORELESS-HOSTS*")))
        (name-starts-p n (nm "HOST-MEM-READ")) (name-starts-p n (nm "HOST-MEM-WRITE")) (name-starts-p n (nm "HOST-WMEM-READ"))
        (name-starts-p n (nm "HOST-WMEM-WRITE")))))

;; the body's walk: it sets nothing of RD. BOUND are the variables it binds, VISITED the functions walked already
(defun body-all-safe (l fenv bound rd visited depth)
  (declare (type u32 l fenv bound rd visited depth))
  (let ((ok t))
    (declare (type boolean ok))
    (loop while (and ok (h-consp l))
          do (setq ok (body-safe (hp-car l) fenv bound rd visited depth) l (hp-cdr l)))
    ok))

(defun setq-safe (a fenv bound rd visited depth)
  (declare (type u32 a fenv bound rd visited depth))
  (let ((ok t))
    (declare (type boolean ok))
    (loop while (and ok (h-consp a) (h-consp (hp-cdr a)))
          do (setq ok (and (or (hp-memq (hp-car a) bound) (not (reads-var rd (hp-car a))))
                           (body-safe (arg1 a) fenv bound rd visited depth))
                   a (hp-cdr (hp-cdr a))))
    ok))

(defun let-safe (f fenv bound rd visited depth)
  (declare (type u32 f fenv bound rd visited depth))
  (let ((l (arg1 f)) (nb bound) (ok t) (seq (op-is f (nm "LET*"))))
    (declare (type u32 l nb) (type boolean ok seq))
    (loop while (and ok (h-consp l))
          do (let ((x (hp-car l)))
               (declare (type u32 x))
               (when (h-consp x) (setq ok (body-safe (arg1 x) fenv (if seq nb bound) rd visited depth)))
               (setq nb (hp-cons (binding-name x) nb) l (hp-cdr l))))
    (and ok (body-all-safe (hp-cdr (hp-cdr f)) fenv nb rd visited depth))))

(defun special-form-safe (f fenv bound rd visited d)
  (declare (type u32 f fenv bound rd visited d))
  (let ((n (sym-name (hp-car f))) (a (hp-cdr f)))
    (declare (type u32 n a))
    (cond ((= n (nm "SETQ")) (setq-safe a fenv bound rd visited d))
          ((or (= n (nm "LET")) (= n (nm "LET*"))) (let-safe f fenv bound rd visited d))
          ((= n (nm "MULTIPLE-VALUE-BIND"))
           (and (body-safe (arg1 a) fenv bound rd visited d)
                (body-all-safe (hp-cdr (hp-cdr a)) fenv (bind-lambda-list (hp-car a) bound) rd visited d)))
          ((= n (nm "MACROLET"))
           (body-all-safe (hp-cdr a) (fenv-macrolet (hp-car a) fenv) bound rd visited d))
          ((or (= n (nm "BLOCK")) (= n (nm "RETURN-FROM")) (= n (nm "THE")) (= n (nm "EVAL-WHEN")))
           (body-all-safe (hp-cdr a) fenv bound rd visited d))
          ((or (= n (nm "IF")) (= n (nm "PROGN")) (= n (nm "LOCALLY")) (= n (nm "TAGBODY"))
               (= n (nm "MULTIPLE-VALUE-PROG1")) (= n (nm "VALUES")))
           (body-all-safe a fenv bound rd visited d))
          (t nil))))

(defun callee-safe (op rd visited d)
  "a call of the function OP sets nothing of RD"
  (declare (type u32 op rd visited d))
  (cond ((not (reads-state-p rd)) t) ; no function sets a variable of its caller
        ((/= (defhost-entry op) +absent+) (host-keeps-state-p op))
        ((= (logand (sym-flags op) +sf-fbound+) 0) nil)
        ((= (h-kind (sym-fn op)) +k-prim+)
         (let ((n (prim-name (sym-fn op))))
           (declare (type u32 n))
           (and (/= n (nm "SET")) (/= n (nm "FUNCALL")) (/= n (nm "APPLY")) (/= n (nm "EVAL")))))
        ((/= (h-kind (sym-fn op)) +k-fn+) nil)
        ((hp-memq op (hp-car visited)) t)
        (t (let ((fn (sym-fn op)))
             (declare (type u32 fn))
             (hp-set-car visited (hp-cons op (hp-car visited)))
             (and (/= (fn-body fn) +absent+)
                  (body-all-safe (body-forms (fn-body fn)) (fn-fenv fn) (bind-lambda-list (fn-params fn) (hp-empty)) rd
                                 visited d))))))

(defun struct-set-safe (a rd)
  "(%struct-set object 'type slot value), its arguments A, sets no slot of RD"
  (declare (type u32 a rd))
  (or (= (arg1 rd) +nil+)
      (let ((slot (slot-of (arg1 a) (arg2 a))))
        (declare (type u32 slot))
        (and (/= slot +nil+) (not (reads-slot rd slot))))))

(defun body-safe (f fenv bound rd visited depth)
  "the form F sets no variable and no slot of RD"
  (declare (type u32 f fenv bound rd visited depth))
  (cond
    ((not (h-consp f)) t)
    ((or (> depth 1500) (not (h-symbolp (hp-car f)))) nil)
    (t
     (let* ((op (hp-car f)) (n (sym-name op)) (a (hp-cdr f)) (d (+ depth 1)))
       (declare (type u32 op n a d))
       (cond
         ((or (= n (nm "QUOTE")) (= n (nm "FUNCTION")) (= n (nm "DECLARE")) (= n (nm "GO"))) t)
         ((/= (logand (sym-flags op) +sf-specop+) 0) (special-form-safe f fenv bound rd visited d))
         (t
          (let ((m (mexpand1 f fenv)))
            (declare (type u32 m))
            (cond
              ((/= m f) (body-safe m fenv bound rd visited d))
              ((= n (nm "%STRUCT-SET")) (and (body-all-safe a fenv bound rd visited d) (struct-set-safe a rd)))
              ((= n (nm "FUNCALL"))
               (let* ((g (hp-car a))
                      (name (if (or (op-is g (nm "FUNCTION")) (op-is g (nm "QUOTE"))) (setf-name (arg1 g)) +absent+)))
                 (declare (type u32 g name))
                 (and (/= name +absent+) (body-all-safe (hp-cdr a) fenv bound rd visited d)
                      (or (= (sym-name name) (nm "(SETF AREF)")) (= (sym-name name) (nm "(SETF SVREF)"))
                          (= (sym-name name) (nm "(SETF ELT)")) (callee-safe name rd visited d)))))
              (t (and (body-all-safe a fenv bound rd visited d) (callee-safe op rd visited d)))))))))))

(defun find-branch-in (l fenv shadowed body)
  (declare (type u32 l fenv shadowed body))
  (let ((r +absent+))
    (declare (type u32 r))
    (loop while (and (= r +absent+) (h-consp l))
          do (setq r (find-branch (hp-car l) fenv shadowed body) l (hp-cdr l)))
    r))

(defun cond-default-p (x)
  "only T is an unconditional default test in CL COND (OTHERWISE is an ordinary variable)"
  (declare (type u32 x))
  (= x (cl-sym "T")))

(defun case-default-p (x)
  "T or OTHERWISE is the default clause head in CL CASE"
  (declare (type u32 x))
  (or (= x (cl-sym "T")) (and (h-symbolp x) (= (sym-name x) (nm "OTHERWISE")))))

(defun case-key-ok-p (k)
  (declare (type u32 k))
  (or (h-intp k) (= k +nil+) (= k (cl-sym "T")) (h-symbolp k)))

(defun case-keys-ok-p (ks)
  (declare (type u32 ks))
  (cond ((not (h-consp ks)) (and (/= ks +nil+) (not (case-default-p ks)) (case-key-ok-p ks)))
        (t (let ((p ks) (ok t))
             (declare (type u32 p) (type boolean ok))
             (loop while (and ok (h-consp p))
                   do (setq ok (case-key-ok-p (hp-car p)) p (hp-cdr p)))
             (and ok (= p +nil+))))))

(defun case-keys-int-p (ks)
  (declare (type u32 ks))
  (cond ((not (h-consp ks)) (h-intp ks))
        (t (let ((p ks) (ok t))
             (declare (type u32 p) (type boolean ok))
             (loop while (and ok (h-consp p))
                   do (setq ok (h-intp (hp-car p)) p (hp-cdr p)))
             (and ok (= p +nil+))))))

(defun case-all-int-p (cls)
  "true when every non-default clause of CASE/ECASE clauses CLS uses only integer keys"
  (declare (type u32 cls))
  (let ((p cls) (ok t))
    (declare (type u32 p) (type boolean ok))
    (loop while (and ok (h-consp p))
          do (let ((cl (hp-car p)))
               (declare (type u32 cl))
               (if (not (h-consp cl))
                   (setq ok nil)
                   (let ((ks (hp-car cl)))
                     (declare (type u32 ks))
                     (unless (or (= ks +nil+) (case-default-p ks))
                       (setq ok (case-keys-int-p ks))))))
             (setq p (hp-cdr p)))
    ok))

(defun case-one-test (key k all-int)
  (declare (type u32 key k) (type boolean all-int))
  (cond ((and all-int (h-intp k)) (mk "=" key (copy-tree-loc k)))
        ((h-intp k) (mk "EQL" key (copy-tree-loc k)))
        (t (mk "EQL" key (mk "QUOTE" (copy-tree-loc k))))))

(defun case-keys-test (key ks all-int)
  (declare (type u32 key ks) (type boolean all-int))
  (cond ((not (h-consp ks)) (case-one-test key ks all-int))
        ((= (hp-cdr ks) +nil+) (case-one-test key (hp-car ks) all-int))
        (t (let ((p ks) (acc (hp-empty)))
             (declare (type u32 p acc))
             (loop while (h-consp p)
                   do (setq acc (hp-cons (case-one-test (copy-tree-loc key) (hp-car p) all-int) acc)
                            p (hp-cdr p)))
             (hp-cons (cl-sym "OR") (hp-reverse acc))))))

(defun branch-body-form (body loc)
  (declare (type u32 body loc))
  (cond ((not (h-consp body)) +nil+)
        ((= (hp-cdr body) +nil+) (copy-tree-loc (hp-car body)))
        (t (hp-copy-loc (hp-cons (cl-sym "PROGN") (copy-tree-loc body)) loc))))

(defun find-branch-clauses (cls fenv shadowed body)
  (declare (type u32 cls fenv shadowed body))
  (let ((r +absent+))
    (declare (type u32 r))
    (loop while (and (= r +absent+) (h-consp cls))
          do (let ((cl (hp-car cls)))
               (declare (type u32 cl))
               (when (h-consp cl) (setq r (find-branch-in (hp-cdr cl) fenv shadowed body))))
             (setq cls (hp-cdr cls)))
    r))

(defun find-branch (f fenv shadowed body)
  "the first branch of F whose condition no iteration of BODY changes, or ABSENT"
  (declare (type u32 f fenv shadowed body))
  (if (not (and (h-consp f) (h-symbolp (hp-car f))))
      +absent+
      (let ((a (hp-cdr f)))
        (declare (type u32 a))
        (cond
          ((or (and (op-is f (nm "IF")) (<= 2 (hp-length a) 3))
               (and (or (op-is f (nm "WHEN")) (op-is f (nm "UNLESS"))) (h-consp a)))
           (let ((rd (hp-list +nil+ +nil+ +nil+)) (top (hp-length (hp-empty)))) ; the depth 0
             (declare (type u32 rd top))
             (if (and (not (constant-form-p (hp-car a) fenv top)) (cond-ok (hp-car a) fenv shadowed (hp-empty) rd top)
                      (body-all-safe body fenv (hp-empty) rd (hp-cons +nil+ +nil+) top))
                 f
                 (find-branch-in (hp-cdr a) fenv shadowed body))))
          ((and (op-is f (nm "COND")) (h-consp a))
           (let ((cl (hp-car a)))
             (declare (type u32 cl))
             (if (and (h-consp cl) (h-consp (hp-cdr cl)) (not (cond-default-p (hp-car cl))))
                 (let ((rd (hp-list +nil+ +nil+ +nil+)) (top (hp-length (hp-empty))))
                   (declare (type u32 rd top))
                   (if (and (not (constant-form-p (hp-car cl) fenv top))
                            (cond-ok (hp-car cl) fenv shadowed (hp-empty) rd top)
                            (body-all-safe body fenv (hp-empty) rd (hp-cons +nil+ +nil+) top))
                       f
                       (find-branch-clauses a fenv shadowed body)))
                 (find-branch-clauses a fenv shadowed body))))
          ((and (or (op-is f (nm "CASE")) (op-is f (nm "ECASE"))) (h-consp a) (h-consp (hp-cdr a)))
           (let ((key (hp-car a)) (cls (hp-cdr a)) (cl (arg2 f)))
             (declare (type u32 key cls cl))
             (if (and (h-consp cl) (case-keys-ok-p (hp-car cl)))
                 (let ((rd (hp-list +nil+ +nil+ +nil+)) (top (hp-length (hp-empty))))
                   (declare (type u32 rd top))
                   (if (and (not (constant-form-p key fenv top))
                            (cond-ok key fenv shadowed (hp-empty) rd top)
                            (body-all-safe body fenv (hp-empty) rd (hp-cons +nil+ +nil+) top))
                       f
                       (find-branch-clauses cls fenv shadowed body)))
                 (find-branch-clauses cls fenv shadowed body))))
          ((op-is f (nm "PROGN")) (find-branch-in a fenv shadowed body))
          ((or (op-is f (nm "LET")) (op-is f (nm "LET*")))
           (let ((l (hp-car a)))
             (declare (type u32 l))
             (loop while (h-consp l)
                   do (let ((v (binding-name (hp-car l))))
                        (declare (type u32 v))
                        (when (h-symbolp v) (setq shadowed (hp-cons v shadowed)))
                        (setq l (hp-cdr l))))
             (find-branch-in (body-forms (hp-cdr a)) fenv shadowed body)))
          (t +absent+)))))

(defun branch-cond (br)
  "the hoisted condition expression for branch BR"
  (declare (type u32 br))
  (cond ((op-is br (nm "COND")) (copy-tree-loc (hp-car (arg1 br))))
        ((or (op-is br (nm "CASE")) (op-is br (nm "ECASE")))
         (case-keys-test (copy-tree-loc (arg1 br)) (hp-car (arg2 br)) (case-all-int-p (hp-cdr (hp-cdr br)))))
        (t (copy-tree-loc (arg1 br)))))

(defun branch-taken (br yes)
  "what the branch BR does when its condition is true (YES) or false"
  (declare (type u32 br) (type boolean yes))
  (cond ((op-is br (nm "IF")) (copy-tree-loc (if yes (arg2 br) (arg3 br))))
        ((op-is br (if yes (nm "UNLESS") (nm "WHEN"))) +nil+)
        ((op-is br (nm "COND"))
         (if yes
             (branch-body-form (hp-cdr (arg1 br)) br)
             (let ((rest (hp-cdr (hp-cdr br))))
               (declare (type u32 rest))
               (cond ((not (h-consp rest)) +nil+)
                     ((and (= (hp-cdr rest) +nil+) (h-consp (hp-car rest)) (cond-default-p (hp-car (hp-car rest))))
                      (branch-body-form (hp-cdr (hp-car rest)) br))
                     (t (hp-copy-loc (hp-cons (hp-car br) (copy-tree-loc rest)) br))))))
        ((or (op-is br (nm "CASE")) (op-is br (nm "ECASE")))
         (if yes
             (branch-body-form (hp-cdr (arg2 br)) br)
             (let ((rest (hp-cdr (hp-cdr (hp-cdr br)))))
               (declare (type u32 rest))
               (cond ((and (not (h-consp rest)) (op-is br (nm "CASE"))) +nil+)
                     ((and (op-is br (nm "CASE")) (h-consp rest) (= (hp-cdr rest) +nil+)
                           (h-consp (hp-car rest)) (case-default-p (hp-car (hp-car rest))))
                      (branch-body-form (hp-cdr (hp-car rest)) br))
                     (t (hp-copy-loc (hp-cons (hp-car br) (hp-cons (copy-tree-loc (arg1 br)) (copy-tree-loc rest))) br))))))
        (t (branch-body-form (hp-cdr (hp-cdr br)) br))))

(defun copy-with (x old new)
  "a copy of the tree X, each cell at its place, with NEW for the cell OLD"
  (declare (type u32 x old new))
  (cond ((= x old) new)
        ((h-consp x) (hp-copy-loc (hp-cons (copy-with (hp-car x) old new) (copy-with (hp-cdr x) old new)) x))
        (t x)))

(defun all-nil-p (l)
  (declare (type u32 l))
  (loop while (and (h-consp l) (= (hp-car l) +nil+)) do (setq l (hp-cdr l)))
  (not (h-consp l)))

(defun jumps-p (forms)
  "one of FORMS is a tag, a TAGBODY or a GO"
  (declare (type u32 forms))
  (let ((r nil))
    (declare (type boolean r))
    (loop while (and (not r) (h-consp forms))
          do (let ((f (hp-car forms)))
               (declare (type u32 f))
               (setq r (or (not (h-consp f)) (op-is f (nm "TAGBODY")) (op-is f (nm "GO"))) forms (hp-cdr forms))))
    r))

(defun switched-loop (form nn body)
  "FORM's loop NN times with BODY in place of its own; NIL when that does nothing"
  (declare (type u32 form nn body))
  (let* ((spec (arg1 form)) (i (hp-car spec)) (with-res (= (hp-length spec) 3)))
    (declare (type u32 spec i) (type boolean with-res))
    (if (and (not with-res) (all-nil-p body))
        +nil+
        (let ((r (hp-copy-loc
                  (hp-cons (cl-sym "DOTIMES")
                           (hp-cons (if with-res (hp-list i nn (copy-tree-loc (arg2 spec))) (hp-list i nn))
                                    (hp-append (copy-tree-loc (body-decls (hp-cdr (hp-cdr form)))) body)))
                  form)))
          (declare (type u32 r))
          (memo-put r +mt-switched+ (cl-sym "T"))
          r))))

(defun unswitch-form (form forms br)
  "FORM's loop, whose body is FORMS, with the branch BR taken out"
  (declare (type u32 form forms br))
  (let* ((nn (hp-gensym (nm "N"))) (spec (arg1 form))
         (on (switched-loop form nn (copy-with forms br (branch-taken br t))))
         (off (switched-loop form nn (copy-with forms br (branch-taken br nil))))
         (none (if (= (hp-length spec) 3) (switched-loop form (hp-int 0) (hp-empty)) +nil+))
         (r (hp-copy-loc
             (mk "LET" (hp-list (hp-list nn (arg1 spec)))
                 (mk "IF" (mk ">" nn (hp-int 0)) (mk "IF" (branch-cond br) on off) none))
             form)))
    (declare (type u32 nn spec on off none r))
    (when (/= none +nil+) (memo-put none +mt-plain+ (cl-sym "T")))
    (memo-put form +mt-unswitch+ r)
    r))

(defun one-pass-p (n)
  "the count N is a constant and no more than 1"
  (declare (type u32 n))
  (let ((v (const-int n)))
    (declare (type u32 v))
    (and (/= v +absent+) (or (= (hp-u64-p v) 0) (<= (hp-u64 v) 1)))))

(defun unswitch-rewrite (form)
  (declare (type u32 form))
  (cond
    ((or (/= (memo-get form +mt-plain+) +absent+) (/= (memo-get form +mt-switched+) +absent+)) +absent+)
    ((/= (memo-get form +mt-unswitch+) +absent+) (memo-get form +mt-unswitch+))
    ((dotimes-spec-p form 3)
     (let* ((spec (arg1 form)) (i (hp-car spec)) (n (arg1 spec)))
       (declare (type u32 spec i n))
       (if (or (tree-has n i) (one-pass-p n))
           +absent+
           (let ((forms (body-forms (hp-cdr (hp-cdr form)))))
             (declare (type u32 forms))
             (if (or (not (h-consp forms)) (> (hp-conses forms) +most-body+) (jumps-p forms))
                 +absent+
                 (let ((br (find-branch-in forms (cur-fenv) (hp-list i) forms)))
                   (declare (type u32 br))
                   (if (= br +absent+) +absent+ (unswitch-form form forms br))))))))
    (t +absent+)))
