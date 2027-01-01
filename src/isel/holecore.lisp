;;;; holecore.lisp - the term bank, the snippet DBs and the constant-hole solvers, in the static subset.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Ruler's enumeration [RULER21] as ucas src/find.c [UCAS] does it: every bit-vector term
;;;; of 1 to 3 inputs, cost level by cost level, is evaluated on 32 fixed test points; a term whose
;;;; column of 32 values is new goes into the bank, and a dearer term whose column is in the bank
;;;; already is a candidate rule (dearer term -> the bank's term). rules.lisp proves each candidate by
;;;; SAT before it uses it. The bank of a (nin width max-cost bmi1) is also a snippet DB: a column
;;;; gives its cheapest term in O(1) (holes.lisp), or a bank term with a constant hole around it
;;;; (xor, and, or, affine a * t + b, pext, pdep of a constant mask: ucas's src/find.c holes and
;;;; pdep_pext).
;;;;
;;;; The store keeps every bank that a call asked for, each one a DB with a handle: one DB for each
;;;; (nin width max-cost bmi1), made the first time and kept until the process stops. A DB is a
;;;; range of the terms, of the hash slots and of the candidates. The steps and their order are
;;;; those of tools/ctil/src/rules.c and holes.c, which this file replaces; the hash tables differ,
;;;; but a bank holds each column once, so a lookup finds the same term.
;;;;
;;;; This file is an engine (docs/ctil.md, "Engines"). ctil lowers the entries (HLC-...) to C and runs
;;;; that C in their place; ECL runs this Lisp. Entries take and give integers only: holes.lisp and
;;;; rules.lisp put a column in with one call for each value and read an expression out with one
;;;; call for each node (HLC-E-...), as the FEG expressions (:add x y) ... that their callers get.
;;;;
;;;; When a capacity is full, the entry answers its "no answer" code and HLC-FAILED gives the cause
;;;; (+HL-FULL-...+); the Lisp side then answers NIL, as the C did for no answer, and says so with
;;;; WARN. A DB that fills a capacity while it is made is not kept.

(in-package :isel)

;;; ---- capacities ---------------------------------------------------------------------------

;; Measured with the C, on the isel tests that use it (holes, rules, port; the PPU -> x86-64
;; search asks for none): at most 4 DBs in one process, all of max-cost 2 with BMI1: (2 16) for the
;; rules, then of (1 16), (1 32), (1 64), (2 32) and (2 64): 194 terms for 1 input, 813 for 2; with
;; 2 inputs, 1066 candidates found. A column of HOLES-SOLVE-CONST had 6 or 32 values. The capacities
;; are 4 times that: 16 DBs (as the C's table), 16384 terms (4 DBs of 813 are 3252), 65536 slots,
;; 16384 candidates, 128 values. The bank of max-cost 3 and 2 inputs (18504 terms) does not fit: its
;; DB is not made, and the caller gets NIL.
(defconstant +hl-p+ 32 "test points: the values of a column")
(defconstant +hl-maxlv+ 16 "cost levels of a bank and 1")
(defconstant +hl-dbs+ 16 "DBs")
(defconstant +hl-lvls+ (* 16 (+ 16 1)) "the levels' first terms, +HL-MAXLV+ + 1 for each of +HL-DBS+")
(defconstant +hl-terms+ 16384 "terms of all DBs")
(defconstant +hl-cols+ (* 16384 32) "their columns")
(defconstant +hl-slots+ 65536 "hash slots of all DBs: of one, a power of two, twice its terms at least")
(defconstant +hl-cands+ 16384 "candidate rules of all DBs")
(defconstant +hl-chunk+ 4096 "terms that one pass of the enumeration tries")
(defconstant +hl-chunk-cols+ (* 4096 32) "their columns")
(defconstant +hl-points+ (* 3 32) "the points of 3 inputs")
(defconstant +hl-np+ 128 "the values of a column of HLC-SOLVE")
(defconstant +hl-scan+ 512 "the bank terms that a hole lookup tries: those of the cost levels 0 to 2")
(defconstant +hl-hits+ 32 "hits of a hole lookup")
(defconstant +hl-reach+ (* 65 65) "PDEP's table of reached prefixes")
(defconstant +hl-expr+ 4096 "the nodes of an expression")
(defconstant +hl-bits+ 64 "the bits that a pext or pdep moves")

;;; ---- codes ----------------------------------------------------------------------------------

;; why the store cannot answer (HLC-FAILED)
(defconstant +hl-full-dbs+ 1 "+HL-DBS+ or +HL-LVLS+")
(defconstant +hl-full-terms+ 2 "+HL-TERMS+")
(defconstant +hl-full-slots+ 3 "+HL-SLOTS+")
(defconstant +hl-full-cands+ 4 "+HL-CANDS+: the DB kept fewer candidates than asked")
(defconstant +hl-full-expr+ 5 "+HL-EXPR+")
(defconstant +hl-full-np+ 6 "+HL-NP+")

;; a bank term's operation (rules.c's enum ctil_rop)
(defconstant +hlr-var+ 0 "A: the input")
(defconstant +hlr-const+ 1 "its column: the constant")
(defconstant +hlr-add+ 2)
(defconstant +hlr-sub+ 3)
(defconstant +hlr-mul+ 4)
(defconstant +hlr-and+ 5)
(defconstant +hlr-or+ 6)
(defconstant +hlr-xor+ 7)
(defconstant +hlr-shl+ 8)
(defconstant +hlr-shr+ 9)
(defconstant +hlr-neg+ 10)
(defconstant +hlr-not+ 11)
(defconstant +hlr-andn+ 12 "~a & b")
(defconstant +hlr-blsr+ 13 "a & (a - 1)")
(defconstant +hlr-blsi+ 14 "a & -a")
(defconstant +hlr-blsmsk+ 15 "a ^ (a - 1)")

;; an expression node's operation (feg.h's enum ctil_feg_op)
(defconstant +hle-const+ 1 "K: the value")
(defconstant +hle-var+ 2 "A: the input")
(defconstant +hle-add+ 3)
(defconstant +hle-sub+ 4)
(defconstant +hle-mul+ 5)
(defconstant +hle-and+ 6)
(defconstant +hle-or+ 7)
(defconstant +hle-xor+ 8)
(defconstant +hle-shl+ 9)
(defconstant +hle-shr+ 10)
(defconstant +hle-neg+ 12)
(defconstant +hle-not+ 13)
(defconstant +hle-andn+ 14)

;; a hit's kind (holes.h's enum ctil_snip_kind)
(defconstant +hlh-exact+ 0)
(defconstant +hlh-affine+ 1)
(defconstant +hlh-xor+ 2)
(defconstant +hlh-and+ 3)
(defconstant +hlh-or+ 4)
(defconstant +hlh-pext+ 5)
(defconstant +hlh-pdep+ 6)

;; an item of the enumeration (HLK-TRY-ITEM)
(defconstant +hli-skip+ 0 "constants only, or a shift by the width or more")
(defconstant +hli-found+ 1 "its column is the bank's term I-EX")
(defconstant +hli-new+ 2 "its column was not in the bank")

(defconstant +hl-m64+ #xFFFFFFFFFFFFFFFF)

;;; ---- the store ----------------------------------------------------------------------------

(defstore hlcs *hlcs*
  (failed)
  ;; the DBs, and the first free term, slot and candidate
  (ndb) (tnext) (snext) (cnext)
  (db-nin +hl-dbs+ (signed-byte 64)) (db-width +hl-dbs+ (signed-byte 64)) ; as asked: the key
  (db-cost +hl-dbs+ (signed-byte 64)) (db-bmi1 +hl-dbs+)
  (db-in +hl-dbs+) (db-w +hl-dbs+)      ; the inputs (1 to 3) and the width (8, 16, 32 or 64)
  (db-t0 +hl-dbs+) (db-n +hl-dbs+)      ; its terms: the first, and how many
  (db-h0 +hl-dbs+) (db-hcap +hl-dbs+)   ; its hash slots: the first, and how many
  (db-c0 +hl-dbs+) (db-nc +hl-dbs+)     ; its candidates kept: the first, and how many
  (db-call +hl-dbs+)                    ; the candidates found, kept or not
  (db-nlv +hl-dbs+)                     ; its levels made, and 1
  (db-lvl +hl-lvls+)                    ; per DB, +HL-MAXLV+ + 1: a level's first term
  ;; the terms
  (t-op +hl-terms+ (unsigned-byte 8)) (t-cost +hl-terms+ (unsigned-byte 8))
  (t-a +hl-terms+) (t-b +hl-terms+)     ; the operands (terms); a VAR's A: the input
  (t-hash +hl-terms+ (unsigned-byte 64))
  (t-col +hl-cols+ (unsigned-byte 64))  ; +HL-P+ values a term
  (slot +hl-slots+)                     ; a term + 1, or 0
  ;; the candidates: OP(A, B) of cost COST has the column of term EX, which is cheaper
  (c-op +hl-cands+ (unsigned-byte 8)) (c-cost +hl-cands+ (unsigned-byte 8))
  (c-a +hl-cands+) (c-b +hl-cands+) (c-ex +hl-cands+)
  ;; the DB being made
  (bdb) (bw) (bmask nil (unsigned-byte 64)) (blevel)
  ;; the items of one pass of the enumeration
  (nitem)
  (i-op +hl-chunk+ (unsigned-byte 8)) (i-st +hl-chunk+ (unsigned-byte 8))
  (i-a +hl-chunk+) (i-b +hl-chunk+) (i-ex +hl-chunk+)
  (i-hash +hl-chunk+ (unsigned-byte 64)) (i-col +hl-chunk-cols+ (unsigned-byte 64))
  ;; the points of HLC-POINTS
  (pt +hl-points+ (unsigned-byte 64))
  ;; the column a lookup asks for
  (tcol +hl-p+ (unsigned-byte 64))
  ;; HLC-SOLVE's columns, and what fits
  (s-c +hl-np+ (unsigned-byte 64)) (s-y +hl-np+ (unsigned-byte 64))
  (fit-xor nil (unsigned-byte 64)) (fit-and nil (unsigned-byte 64)) (fit-or nil (unsigned-byte 64))
  (fit-aa nil (unsigned-byte 64)) (fit-ab nil (unsigned-byte 64))
  (fit-pext nil (unsigned-byte 64)) (fit-pdep nil (unsigned-byte 64))
  (reach +hl-reach+ (unsigned-byte 8)) (how +hl-reach+ (unsigned-byte 8))
  ;; a hole lookup: what fits each of the first bank terms, then the hits
  (f-xor +hl-scan+ (unsigned-byte 64)) (f-and +hl-scan+ (unsigned-byte 64))
  (f-or +hl-scan+ (unsigned-byte 64))
  (f-aa +hl-scan+ (unsigned-byte 64)) (f-ab +hl-scan+ (unsigned-byte 64))
  (nhit)
  (h-kind +hl-hits+ (unsigned-byte 8)) (h-term +hl-hits+) (h-cost +hl-hits+)
  (h-a +hl-hits+ (unsigned-byte 64)) (h-b +hl-hits+ (unsigned-byte 64))
  ;; the bits that a pext or pdep moves: from SRC to DST
  (bsrc +hl-bits+) (bdst +hl-bits+)
  ;; the expression: nodes in the order made, operands before their users
  (en)
  (e-op +hl-expr+ (unsigned-byte 8))
  (e-a +hl-expr+ (signed-byte 32)) (e-b +hl-expr+ (signed-byte 32))
  (e-k +hl-expr+ (unsigned-byte 64)))

(defmacro hlcs (slot &optional (index nil index-p))
  "the store's counter SLOT, or element INDEX of its array SLOT"
  (let ((reader (intern (format nil "HLCS-~A" slot) :isel)))
    (if index-p `(aref (,reader *hlcs*) ,index) `(,reader *hlcs*))))

(defmacro hlk-u64 (x)
  "X modulo 2^64"
  `(logand +hl-m64+ ,x))

(defun hlk-fail (why)
  "the store cannot answer, because of WHY; the first cause is kept"
  (declare (type u32 why))
  (when (= (hlcs failed) 0) (setf (hlcs failed) why))
  0)

(defun hlk-mask (w)
  "the mask of W bits, W from 0 to 64"
  (declare (type u32 w))
  (if (>= w 64) +hl-m64+ (ldb (byte w 0) +hl-m64+)))

(defun hlk-popcount (x)
  (declare (type u64 x))
  (let ((n 0))
    (declare (type u32 n))
    (loop while (/= x 0)
          do (setq x (logand x (hlk-u64 (1- x))) n (1+ n)))
    n))

;;; ---- the points ---------------------------------------------------------------------------

(defun hlk-splitmix (st)
  "the output of splitmix64 for the state ST that it advanced to [SPLITMIX]"
  (declare (type u64 st))
  (let ((z st))
    (declare (type u64 z))
    (setq z (hlk-u64 (* (logxor z (ash z -30)) #xbf58476d1ce4e5b9)))
    (setq z (hlk-u64 (* (logxor z (ash z -27)) #x94d049bb133111eb)))
    (logxor z (ash z -31))))

(defun hlk-edge (k m hi)
  "edge value K (0 to 7) of a width of mask M and top bit HI"
  (declare (type u32 k) (type u64 m hi))
  (case k
    (0 0)
    (1 1)
    (2 2)
    (3 m)
    (4 hi)
    (5 (1- hi))
    (6 (logand #x5555555555555555 m))
    (t (logand #xaaaaaaaaaaaaaaaa m))))

(defun hlk-points (nin w)
  "the 32 points of each of NIN inputs of W bits (1 to 64) into PT: rules.c's ctil_rules_points"
  (declare (type u32 nin w))
  (let ((m (hlk-mask w)) (hi (ash 1 (the (unsigned-byte 6) (1- w))))
        (rng (logxor #x243f6a8885a308d3 (ash nin 8) w)))
    (declare (type u64 m hi rng))
    (dotimes (j nin)
      (dotimes (i +hl-p+)
        (let ((v 0))
          (declare (type u64 v))
          (cond ((< i 8) (setq v (hlk-edge (logand (+ i (* j 3)) 7) m hi)))
                ((< i 12) (setq v (logxor (hlk-edge (logand i 7) m hi) (* j #x13579bdf))))
                (t (setq rng (hlk-u64 (+ rng #x9e3779b97f4a7c15))
                         v (hlk-splitmix rng))))
          (setf (hlcs pt (+ (* j +hl-p+) i)) (logand v m)))))
    0))

;;; ---- the bank -----------------------------------------------------------------------------

(defun hlk-arity (op)
  (declare (type u32 op))
  (cond ((or (= op +hlr-neg+) (= op +hlr-not+) (= op +hlr-blsr+) (= op +hlr-blsi+) (= op +hlr-blsmsk+)) 1)
        ((and (>= op +hlr-add+) (<= op +hlr-andn+)) 2)
        (t 0)))

(defun hlk-comm-p (op)
  (declare (type u32 op))
  (or (= op +hlr-add+) (= op +hlr-mul+) (= op +hlr-and+) (= op +hlr-or+) (= op +hlr-xor+)))

(defun hlk-hash-of (src base)
  "FNV-1a of a column [FNV]: of I-COL from BASE (SRC 1), of TCOL (SRC 0)"
  (declare (type u32 src base))
  (let ((h #xcbf29ce484222325))
    (declare (type u64 h))
    (dotimes (i +hl-p+)
      (setq h (hlk-u64 (* (logxor h (if (= src 1) (hlcs i-col (+ base i)) (hlcs tcol i)))
                          #x100000001b3))))
    h))

(defun hlk-same-col (term src base)
  "T when the column of TERM is that of HLK-HASH-OF's SRC and BASE"
  (declare (type u32 term src base))
  (let ((same t) (at (* term +hl-p+)))
    (declare (type u32 at))
    (dotimes (i +hl-p+)
      (when (/= (hlcs t-col (+ at i)) (if (= src 1) (hlcs i-col (+ base i)) (hlcs tcol i)))
        (setq same nil)))
    same))

(defun hlk-home (db h)
  "the first slot of hash H in DB's table"
  (declare (type u32 db) (type u64 h))
  (logand (logxor h (ash h -32)) (- (hlcs db-hcap db) 1)))

(defun hlk-find (db h src base)
  "the term of DB whose column is that of SRC and BASE, of hash H, + 1; 0: none"
  (declare (type u32 db src base) (type u64 h))
  (let ((s (hlk-home db h)) (mask (- (hlcs db-hcap db) 1)) (h0 (hlcs db-h0 db)) (r 0) (more t))
    (declare (type u32 s mask h0 r))
    (loop while more
          do (let ((e (hlcs slot (+ h0 s))))
               (declare (type u32 e))
               (cond ((= e 0) (setq more nil))
                     ((and (= (hlcs t-hash (1- e)) h) (hlk-same-col (1- e) src base))
                      (setq r e more nil))
                     (t (setq s (logand (1+ s) mask))))))
    r))

(defun hlk-place (db term)
  "TERM into the first empty slot of DB's table from its own"
  (declare (type u32 db term))
  (let ((s (hlk-home db (hlcs t-hash term))) (mask (- (hlcs db-hcap db) 1)) (h0 (hlcs db-h0 db)))
    (declare (type u32 s mask h0))
    (loop while (/= (hlcs slot (+ h0 s)) 0) do (setq s (logand (1+ s) mask)))
    (setf (hlcs slot (+ h0 s)) (1+ term))
    0))

(defun hlk-grow (db)
  "DB's table at twice its slots (DB is the one being made: its slots are the last); 0 when full"
  (declare (type u32 db))
  (let ((cap (* 2 (hlcs db-hcap db))) (h0 (hlcs db-h0 db)) (t0 (hlcs db-t0 db)))
    (declare (type u32 cap h0 t0))
    (if (> (+ h0 cap) +hl-slots+)
        (hlk-fail +hl-full-slots+)
        (progn
          (setf (hlcs db-hcap db) cap)
          (dotimes (s cap) (setf (hlcs slot (+ h0 s)) 0))
          (dotimes (i (hlcs db-n db)) (hlk-place db (+ t0 i)))
          1))))

(defun hlk-insert (db op a b cost h base)
  "the term OP(A, B) of COST, whose column is I-COL's from BASE, of hash H, into DB, when no term
   has its column -> 1 when added"
  (declare (type u32 db op a b cost base) (type u64 h))
  (cond ((/= (hlk-find db h 1 base) 0) 0)
        ((and (>= (* 2 (hlcs db-n db)) (hlcs db-hcap db)) (= (hlk-grow db) 0)) 0)
        ((>= (+ (hlcs db-t0 db) (hlcs db-n db)) +hl-terms+) (hlk-fail +hl-full-terms+))
        (t (let ((term (+ (hlcs db-t0 db) (hlcs db-n db))))
             (declare (type u32 term))
             (setf (hlcs t-op term) op (hlcs t-a term) a (hlcs t-b term) b (hlcs t-cost term) cost
                   (hlcs t-hash term) h (hlcs db-n db) (+ (hlcs db-n db) 1))
             (dotimes (i +hl-p+) (setf (hlcs t-col (+ (* term +hl-p+) i)) (hlcs i-col (+ base i))))
             (hlk-place db term)
             1))))

(defun hlk-eval (op ua ub w)
  "OP of UA and UB at W bits, unmasked; a shift by W or more is not asked"
  (declare (type u32 op w) (type u64 ua ub))
  (cond ((= op +hlr-add+) (hlk-u64 (+ ua ub)))
        ((= op +hlr-sub+) (hlk-u64 (- ua ub)))
        ((= op +hlr-mul+) (hlk-u64 (* ua ub)))
        ((= op +hlr-and+) (logand ua ub))
        ((= op +hlr-or+) (logior ua ub))
        ((= op +hlr-xor+) (logxor ua ub))
        ((= op +hlr-neg+) (hlk-u64 (- ua)))
        ((= op +hlr-not+) (hlk-u64 (lognot ua)))
        ((= op +hlr-andn+) (logand (hlk-u64 (lognot ua)) ub))
        ((= op +hlr-blsr+) (logand ua (hlk-u64 (1- ua))))
        ((= op +hlr-blsi+) (logand ua (hlk-u64 (- ua))))
        ((= op +hlr-blsmsk+) (logxor ua (hlk-u64 (1- ua))))
        ((= op +hlr-shl+) (hlk-u64 (ash ua (the (unsigned-byte 6) ub))))
        ((= op +hlr-shr+) (hlk-u64 (ash ua (- (the (unsigned-byte 6) ub)))))
        (t 0)))

;; kernel: one item per I
(defun hlk-try-item (i)
  "item I of the pass: its column into I-COL (rules.c's eval_col), and whether the bank has it"
  (declare (type u32 i))
  (let* ((db (hlcs bdb)) (op (hlcs i-op i)) (a (hlcs i-a i)) (b (hlcs i-b i)) (ar (hlk-arity op))
         (w (hlcs bw)) (m (hlcs bmask)) (base (* i +hl-p+)) (st +hli-new+))
    (declare (type u32 db op a b ar w base st) (type u64 m))
    (when (or (and (= ar 1) (= (hlcs t-op a) +hlr-const+))
              (and (= ar 2) (= (hlcs t-op a) +hlr-const+) (= (hlcs t-op b) +hlr-const+)))
      (setq st +hli-skip+))
    (dotimes (p +hl-p+)
      (when (/= st +hli-skip+)
        (let* ((ua (logand (hlcs t-col (+ (* a +hl-p+) p)) m))
               (ub (if (> ar 1) (logand (hlcs t-col (+ (* b +hl-p+) p)) m) ua)))
          (declare (type u64 ua ub))
          (if (and (or (= op +hlr-shl+) (= op +hlr-shr+)) (>= ub w))
              (setq st +hli-skip+)
              (setf (hlcs i-col (+ base p)) (logand (hlk-eval op ua ub w) m))))))
    (when (/= st +hli-skip+)
      (let* ((h (hlk-hash-of 1 base)) (e (hlk-find db h 1 base)))
        (declare (type u64 h) (type u32 e))
        (setf (hlcs i-hash i) h)
        (when (/= e 0) (setf st +hli-found+ (hlcs i-ex i) (1- e)))))
    (setf (hlcs i-st i) st)
    0))

(defun hlk-cand (db op a b ex cost)
  "the candidate OP(A, B) of COST -> term EX: kept while the store has room (rules.c's record_cand)"
  (declare (type u32 db op a b ex cost))
  (let ((c (+ (hlcs db-c0 db) (hlcs db-nc db))))
    (declare (type u32 c))
    (when (and (= (hlcs db-nc db) (hlcs db-call db)) (< c +hl-cands+))
      (setf (hlcs c-op c) op (hlcs c-a c) a (hlcs c-b c) b (hlcs c-ex c) ex (hlcs c-cost c) cost
            (hlcs db-nc db) (+ (hlcs db-nc db) 1)))
    (setf (hlcs db-call db) (+ (hlcs db-call db) 1))
    0))

(defun hlk-flush ()
  "the items of the pass, tried (a kernel), then put into the bank in their order (rules.c's
   try_term): an item whose column the bank has is a candidate when the bank's term is cheaper"
  (let ((db (hlcs bdb)) (cost (hlcs blevel)))
    (declare (type u32 db cost))
    (dotimes (i (hlcs nitem)) (hlk-try-item i))
    (dotimes (i (hlcs nitem))
      (when (= (hlcs failed) 0)
        (let ((st (hlcs i-st i)))
          (declare (type u32 st))
          (when (/= st +hli-skip+)
            (let ((e (if (= st +hli-found+)
                         (+ (hlcs i-ex i) 1)
                         (hlk-find db (hlcs i-hash i) 1 (* i +hl-p+)))))
              (declare (type u32 e))
              (if (/= e 0)
                  (when (< (hlcs t-cost (1- e)) cost)
                    (hlk-cand db (hlcs i-op i) (hlcs i-a i) (hlcs i-b i) (1- e) cost))
                  (hlk-insert db (hlcs i-op i) (hlcs i-a i) (hlcs i-b i) cost (hlcs i-hash i)
                              (* i +hl-p+))))))))
    (setf (hlcs nitem) 0)
    0))

(defun hlk-item (op a b)
  "OP(A, B) to try in this pass; a full pass is tried first"
  (declare (type u32 op a b))
  (when (>= (hlcs nitem) +hl-chunk+) (hlk-flush))
  (let ((i (hlcs nitem)))
    (declare (type u32 i))
    (setf (hlcs i-op i) op (hlcs i-a i) a (hlcs i-b i) b (hlcs nitem) (1+ i))
    0))

(defun hlk-lvl (db c)
  "the first term of DB's level C"
  (declare (type u32 db c))
  (hlcs db-lvl (+ (* db (+ +hl-maxlv+ 1)) c)))

(defun hlk-op-at (k bmi1)
  "the Kth operation that the enumeration tries (rules.c's base_ops, then bmi_ops); 0: no more"
  (declare (type u32 k bmi1))
  (cond ((< k 10)
         (case k
           (0 +hlr-add+) (1 +hlr-sub+) (2 +hlr-mul+) (3 +hlr-and+) (4 +hlr-or+) (5 +hlr-xor+)
           (6 +hlr-shl+) (7 +hlr-shr+) (8 +hlr-neg+) (t +hlr-not+)))
        ((and (= bmi1 1) (< k 14))
         (case k (10 +hlr-andn+) (11 +hlr-blsr+) (12 +hlr-blsi+) (t +hlr-blsmsk+)))
        (t 0)))

(defun hlk-level (db c)
  "DB's terms of cost C, from those of lower costs (rules.c's ctil_rbank_enumerate)"
  (declare (type u32 db c))
  (let ((rem (1- c)) (nops (if (= (hlcs db-bmi1 db) 1) 14 10)))
    (declare (type u32 rem nops))
    (setf (hlcs blevel) c (hlcs nitem) 0)
    (dotimes (k nops)
      (let ((op (hlk-op-at k (hlcs db-bmi1 db))))
        (declare (type u32 op))
        (if (= (hlk-arity op) 1)
            (loop for a from (hlk-lvl db rem) below (hlk-lvl db (1+ rem))
                  do (hlk-item op a 0))
            (loop for ca from 0 to rem
                  do (let ((cb (- rem ca)))
                       (declare (type u32 cb))
                       (unless (and (hlk-comm-p op) (> ca cb))
                         (loop for a from (hlk-lvl db ca) below (hlk-lvl db (1+ ca))
                               do (loop for b from (if (and (hlk-comm-p op) (= ca cb)) a (hlk-lvl db cb))
                                          below (hlk-lvl db (1+ cb))
                                        do (hlk-item op a b)))))))))
    (hlk-flush)
    (setf (hlcs db-lvl (+ (* db (+ +hl-maxlv+ 1)) (1+ c))) (+ (hlcs db-t0 db) (hlcs db-n db))
          (hlcs db-nlv db) (1+ c))
    0))

(defun hlk-const-col (v)
  "the column of constant V into I-COL's first item"
  (declare (type u64 v))
  (dotimes (i +hl-p+) (setf (hlcs i-col i) v))
  0)

(defun hlk-db-make (nin width cost bmi1)
  "a new DB: the bank of NIN inputs of WIDTH bits, of costs up to COST, with BMI1's operations or
   not (rules.c's ctil_rbank_init and ctil_rbank_enumerate) -> the DB + 1; 0 when full"
  (declare (type (signed-byte 64) nin width cost) (type u32 bmi1))
  (let ((db (hlcs ndb)))
    (declare (type u32 db))
    (if (>= db +hl-dbs+)
        (hlk-fail +hl-full-dbs+)
        (let ((in (cond ((< nin 1) 1) ((> nin 3) 3) (t nin)))
              (w (if (or (= width 8) (= width 16) (= width 32) (= width 64)) width 32))
              (top (cond ((< cost 0) 0) ((> cost (- +hl-maxlv+ 1)) (- +hl-maxlv+ 1)) (t cost))))
          (declare (type u32 in w top))
          (setf (hlcs db-nin db) nin (hlcs db-width db) width (hlcs db-cost db) cost
                (hlcs db-bmi1 db) bmi1 (hlcs db-in db) in (hlcs db-w db) w
                (hlcs db-t0 db) (hlcs tnext) (hlcs db-n db) 0
                (hlcs db-h0 db) (hlcs snext) (hlcs db-hcap db) 64
                (hlcs db-c0 db) (hlcs cnext) (hlcs db-nc db) 0 (hlcs db-call db) 0
                (hlcs bdb) db (hlcs bw) w (hlcs bmask) (hlk-mask w) (hlcs nitem) 0)
          (if (> (+ (hlcs snext) 64) +hl-slots+)
              (hlk-fail +hl-full-slots+)
              (dotimes (s 64) (setf (hlcs slot (+ (hlcs snext) s)) 0)))
          (setf (hlcs db-lvl (* db (+ +hl-maxlv+ 1))) (hlcs tnext))
          (hlk-points in w)
          (dotimes (j in)
            (when (= (hlcs failed) 0)
              (dotimes (i +hl-p+) (setf (hlcs i-col i) (hlcs pt (+ (* j +hl-p+) i))))
              (hlk-insert db +hlr-var+ j 0 0 (hlk-hash-of 1 0) 0)))
          (dotimes (k 3)
            (when (= (hlcs failed) 0)
              (hlk-const-col (logand (case k (0 0) (1 1) (t +hl-m64+)) (hlcs bmask)))
              (hlk-insert db +hlr-const+ 0 0 0 (hlk-hash-of 1 0) 0)))
          (setf (hlcs db-lvl (+ (* db (+ +hl-maxlv+ 1)) 1)) (+ (hlcs tnext) (hlcs db-n db))
                (hlcs db-nlv db) 1)
          (loop for c from 1 to top
                do (when (= (hlcs failed) 0) (hlk-level db c)))
          (if (/= (hlcs failed) 0)
              0
              (progn
                (setf (hlcs tnext) (+ (hlcs tnext) (hlcs db-n db))
                      (hlcs snext) (+ (hlcs snext) (hlcs db-hcap db))
                      (hlcs cnext) (+ (hlcs cnext) (hlcs db-nc db))
                      (hlcs ndb) (1+ db))
                (1+ db)))))))

;;; ---- expressions --------------------------------------------------------------------------

(defun hlk-push (op a b k)
  "a node of the expression -> its index; 0 when full (the store then fails)"
  (declare (type u32 op) (type (signed-byte 32) a b) (type u64 k))
  (let ((n (hlcs en)))
    (declare (type u32 n))
    (if (>= n +hl-expr+)
        (hlk-fail +hl-full-expr+)
        (progn
          (setf (hlcs e-op n) op (hlcs e-a n) a (hlcs e-b n) b (hlcs e-k n) k (hlcs en) (1+ n))
          n))))

(defun hlk-feg-op (op)
  "the expression's operation for bank operation OP (rules.c's rop_to_feg)"
  (declare (type u32 op))
  (case op
    (2 +hle-add+) (3 +hle-sub+) (4 +hle-mul+) (5 +hle-and+) (6 +hle-or+) (7 +hle-xor+)
    (8 +hle-shl+) (9 +hle-shr+) (10 +hle-neg+) (11 +hle-not+) (12 +hle-andn+) (t 0)))

(defun hlk-op-expr (op ea eb)
  "OP of nodes EA and EB (BMI1's operations as what they compute) -> the node (rules.c's build_op_expr)"
  (declare (type u32 op) (type (signed-byte 32) ea eb))
  (cond ((= op +hlr-blsr+)
         (let ((k1 (hlk-push +hle-const+ 0 0 1)))
           (declare (type u32 k1))
           (hlk-push +hle-and+ ea (hlk-push +hle-sub+ ea k1 0) 0)))
        ((= op +hlr-blsi+)
         (hlk-push +hle-and+ ea (hlk-push +hle-neg+ ea -1 0) 0))
        ((= op +hlr-blsmsk+)
         (let ((k1 (hlk-push +hle-const+ 0 0 1)))
           (declare (type u32 k1))
           (hlk-push +hle-xor+ ea (hlk-push +hle-sub+ ea k1 0) 0)))
        (t (hlk-push (hlk-feg-op op) ea (if (> (hlk-arity op) 1) eb -1) 0))))

(defun hlk-term-expr (term)
  "the nodes of bank term TERM -> its root (rules.c's build_entry)"
  (declare (type u32 term))
  (let ((op (hlcs t-op term)))
    (declare (type u32 op))
    (cond ((= op +hlr-var+) (hlk-push +hle-var+ (hlcs t-a term) 0 0))
          ((= op +hlr-const+) (hlk-push +hle-const+ 0 0 (hlcs t-col (* term +hl-p+))))
          (t (let* ((ea (hlk-term-expr (hlcs t-a term)))
                    (eb (if (> (hlk-arity op) 1) (hlk-term-expr (hlcs t-b term)) -1)))
               (declare (type (signed-byte 32) ea eb))
               (hlk-op-expr op ea eb))))))

;;; ---- the constant-hole solvers ------------------------------------------------------------
;;; A solver relates column C (S-C, or a bank term's column from CB) to column Y (S-Y, or TCOL)
;;; of NP values, at W bits (holes.c's ctil_holes_...). Each answers its constant, or 0 when
;;; nothing fits: the constant of a fit is never 0.

(defun hlk-c (cb i)
  "value I of column C: of S-C (CB #xFFFFFFFF), or of the bank's column from CB"
  (declare (type u32 cb i))
  (if (= cb #xFFFFFFFF) (hlcs s-c i) (hlcs t-col (+ cb i))))

(defun hlk-y (cb i)
  "value I of column Y: of S-Y when C is S-C (CB #xFFFFFFFF), else of TCOL"
  (declare (type u32 cb i))
  (if (= cb #xFFFFFFFF) (hlcs s-y i) (hlcs tcol i)))

(defun hlk-inv-odd (x)
  "the inverse of odd X modulo 2^64, by Newton's steps"
  (declare (type u64 x))
  (let ((r x))
    (declare (type u64 r))
    (dotimes (k 5) (setq r (hlk-u64 (* r (hlk-u64 (- 2 (hlk-u64 (* x r))))))))
    r))

(defun hlk-affine-a (cb np w)
  "A of y = (a * c + b) mod 2^W; 0: no fit (holes.c's ctil_holes_affine)"
  (declare (type u32 cb np w))
  (block fit
    (when (or (< np 2) (< w 1) (> w 64)) (return-from fit 0))
    (let ((m (hlk-mask w)) (p 0) (found 0) (a 0) (b 0) (c0 (hlk-c cb 0)) (y0 (hlk-y cb 0)))
      (declare (type u64 m a b c0 y0) (type u32 p found))
      ;; a pair whose difference of C is odd, else the first that is not 0
      (loop for i from 1 below np
            while (/= found 2)
            do (let ((d (logand (hlk-u64 (- (hlk-c cb i) c0)) m)))
                 (declare (type u64 d))
                 (cond ((= (logand d 1) 1) (setq p i found 2))
                       ((and (= found 0) (/= d 0)) (setq p i found 1)))))
      (when (= found 0) (return-from fit 0))
      (let ((dc (logand (hlk-u64 (- (hlk-c cb p) c0)) m))
            (dy (logand (hlk-u64 (- (hlk-y cb p) y0)) m)))
        (declare (type u64 dc dy))
        (if (= (logand dc 1) 1)
            (setq a (logand (hlk-u64 (* dy (hlk-inv-odd dc))) m))
            (let ((tz 0))
              (declare (type u32 tz))
              (loop while (and (< tz w) (= (logand dc 1) 0))
                    do (when (= (logand dy 1) 1) (return-from fit 0))
                       (setq dc (ash dc -1) dy (ash dy -1) tz (1+ tz)))
              (when (= (logand dc 1) 0) (return-from fit 0))
              (setq a (logand (hlk-u64 (* dy (hlk-inv-odd dc))) (hlk-mask (- w tz)))))))
      (setq b (logand (hlk-u64 (- y0 (hlk-u64 (* a c0)))) m))
      (dotimes (i np)
        (when (/= (logand (hlk-u64 (+ (hlk-u64 (* a (hlk-c cb i))) b)) m) (logand (hlk-y cb i) m))
          (return-from fit 0)))
      (if (or (= a 0) (and (= a 1) (= b 0))) 0 a))))

(defun hlk-affine-b (cb a w)
  "B of the affine fit of A"
  (declare (type u32 cb w) (type u64 a))
  (logand (hlk-u64 (- (hlk-y cb 0) (hlk-u64 (* a (hlk-c cb 0))))) (hlk-mask w)))

(defun hlk-xor-k (cb np w)
  "K of y = c ^ K (holes.c's ctil_holes_xor)"
  (declare (type u32 cb np w))
  (block fit
    (when (or (< np 1) (< w 1) (> w 64)) (return-from fit 0))
    (let* ((m (hlk-mask w)) (k (logand (logxor (hlk-c cb 0) (hlk-y cb 0)) m)))
      (declare (type u64 m k))
      (when (= k 0) (return-from fit 0))
      (loop for i from 1 below np
            do (when (/= (logand (logxor (hlk-c cb i) (hlk-y cb i)) m) k) (return-from fit 0)))
      k)))

(defun hlk-and-k (cb np w)
  "K of y = c & K, K not all ones (holes.c's ctil_holes_and)"
  (declare (type u32 cb np w))
  (block fit
    (when (or (< np 1) (< w 1) (> w 64)) (return-from fit 0))
    (let ((m (hlk-mask w)) (acc 0) (k 0))
      (declare (type u64 m acc k))
      (dotimes (i np)
        (setq acc (logior acc (logand (hlk-c cb i) (hlk-u64 (lognot (hlk-y cb i))) m))))
      (setq k (logand (hlk-u64 (lognot acc)) m))
      (when (or (= k m) (= k 0)) (return-from fit 0))
      (dotimes (i np)
        (when (/= (logand (hlk-c cb i) k m) (logand (hlk-y cb i) m)) (return-from fit 0)))
      k)))

(defun hlk-or-k (cb np w)
  "K of y = c | K, K not all ones (holes.c's ctil_holes_or)"
  (declare (type u32 cb np w))
  (block fit
    (when (or (< np 1) (< w 1) (> w 64)) (return-from fit 0))
    (let ((m (hlk-mask w)) (k 0))
      (declare (type u64 m k))
      (setq k m)
      (dotimes (i np) (setq k (logand k (hlk-y cb i) m)))
      (when (or (= k 0) (= k m)) (return-from fit 0))
      (dotimes (i np)
        (when (/= (logand (logior (hlk-c cb i) k) m) (logand (hlk-y cb i) m)) (return-from fit 0)))
      k)))

(defun hlk-bit-eq (cb ia ib np)
  "T when bit IA of each C is bit IB of its Y"
  (declare (type u32 cb ia ib np))
  (let ((eq t))
    (dotimes (i np)
      (when (/= (logand (ash (hlk-c cb i) (- (the (unsigned-byte 6) ia))) 1)
                (logand (ash (hlk-y cb i) (- (the (unsigned-byte 6) ib))) 1))
        (setq eq nil)))
    eq))

(defun hlk-bit-zero (cb ib np)
  "T when bit IB of each Y is 0"
  (declare (type u32 cb ib np))
  (let ((zero t))
    (dotimes (i np)
      (when (/= (logand (ash (hlk-y cb i) (- (the (unsigned-byte 6) ib))) 1) 0) (setq zero nil)))
    zero))

(defun hlk-pext-k (cb np w)
  "the mask K of y = pext(c, K): each bit of Y, from the lowest, is the next bit of C that is equal
   on every point (holes.c's ctil_holes_pext)"
  (declare (type u32 cb np w))
  (block fit
    (when (or (< np 1) (< w 8) (> w 64)) (return-from fit 0))
    (let ((top -1) (k 0) (p 0))
      (declare (type (signed-byte 32) top) (type u64 k) (type u32 p))
      (dotimes (i np)
        (let ((j (1- w)) (more t))
          (declare (type (signed-byte 32) j))
          (loop while (and more (> j top))
                do (if (= (logand (ash (hlk-y cb i) (- (the (unsigned-byte 6) j))) 1) 1)
                       (setq top j more nil)
                       (setq j (1- j))))))
      (when (< top 0) (return-from fit 0))
      (loop for j from 0 to top
            do (loop while (and (< p w) (not (hlk-bit-eq cb p j np))) do (setq p (1+ p)))
               (when (= p w) (return-from fit 0))
               (setq k (logior k (ash 1 (the (unsigned-byte 6) p))) p (1+ p)))
      (if (<= (hlk-popcount k) 1) 0 k))))

(defun hlk-pdep-k (cb np w)
  "the mask K of y = pdep(c, K): REACH[p][q] when the first P bits of Y are the first Q bits of C
   deposited (holes.c's ctil_holes_pdep)"
  (declare (type u32 cb np w))
  (block fit
    (when (or (< np 1) (< w 8) (> w 64)) (return-from fit 0))
    (dotimes (i +hl-reach+) (setf (hlcs reach i) 0 (hlcs how i) 0))
    (setf (hlcs reach 0) 1)
    (dotimes (p w)
      (loop for q from 0 to p
            do (when (= (hlcs reach (+ (* p 65) q)) 1)
                 (when (and (hlk-bit-zero cb p np) (= (hlcs reach (+ (* (1+ p) 65) q)) 0))
                   (setf (hlcs reach (+ (* (1+ p) 65) q)) 1 (hlcs how (+ (* (1+ p) 65) q)) 0))
                 (when (and (< q w) (hlk-bit-eq cb q p np) (= (hlcs reach (+ (* (1+ p) 65) q 1)) 0))
                   (setf (hlcs reach (+ (* (1+ p) 65) q 1)) 1 (hlcs how (+ (* (1+ p) 65) q 1)) 1)))))
    (let ((q 0) (k 0))
      (declare (type u32 q) (type u64 k))
      (loop while (and (<= q w) (= (hlcs reach (+ (* w 65) q)) 0)) do (setq q (1+ q)))
      (when (or (<= q 1) (> q w)) (return-from fit 0))
      (let ((pp w) (qq q))
        (declare (type u32 pp qq))
        (loop while (> pp 0)
              do (when (= (hlcs how (+ (* pp 65) qq)) 1)
                   (setq k (logior k (ash 1 (the (unsigned-byte 6) (1- pp)))) qq (1- qq)))
                 (setq pp (1- pp))))
      k)))

;;; ---- hole lookups -------------------------------------------------------------------------

;; kernel: one item per I
(defun hlk-fit-item (i)
  "the fits of the DB's term I (from its first) around TCOL: xor, and, or, affine"
  (declare (type u32 i))
  (let* ((db (hlcs bdb)) (term (+ (hlcs db-t0 db) i)) (w (hlcs db-w db)) (cb (* term +hl-p+)))
    (declare (type u32 db term w cb))
    (if (= (hlcs t-op term) +hlr-const+)
        (setf (hlcs f-xor i) 0 (hlcs f-and i) 0 (hlcs f-or i) 0 (hlcs f-aa i) 0 (hlcs f-ab i) 0)
        (let ((a (hlk-affine-a cb +hl-p+ w)))
          (declare (type u64 a))
          (setf (hlcs f-xor i) (hlk-xor-k cb +hl-p+ w)
                (hlcs f-and i) (hlk-and-k cb +hl-p+ w)
                (hlcs f-or i) (hlk-or-k cb +hl-p+ w)
                (hlcs f-aa i) a
                (hlcs f-ab i) (if (= a 0) 0 (hlk-affine-b cb a w)))))
    0))

(defun hlk-hit (max kind term cost a b)
  "a hit, when fewer than MAX"
  (declare (type u32 max kind term cost) (type u64 a b))
  (let ((n (hlcs nhit)))
    (declare (type u32 n))
    (when (< n max)
      (setf (hlcs h-kind n) kind (hlcs h-term n) term (hlcs h-cost n) cost (hlcs h-a n) a
            (hlcs h-b n) b (hlcs nhit) (1+ n)))
    0))

(defun hlk-holes (db max)
  "the exact hit of TCOL, then the hole fits of the DB's cheapest terms, MAX hits at most
   (holes.c's ctil_snipdb_lookup_holes)"
  (declare (type u32 db max))
  (let* ((h (hlk-hash-of 0 0)) (e (hlk-find db h 0 0))
         (lim (min (hlcs db-n db) +hl-scan+)) (w (hlcs db-w db)))
    (declare (type u64 h) (type u32 e lim w))
    (setf (hlcs nhit) 0 (hlcs bdb) db)
    (when (/= e 0) (hlk-hit max +hlh-exact+ (1- e) (hlcs t-cost (1- e)) 0 0))
    (when (< (hlcs nhit) max)
      (dotimes (i lim) (hlk-fit-item i))
      (loop for i from 0 below lim
            while (< (hlcs nhit) max)
            do (let* ((term (+ (hlcs db-t0 db) i)) (base (hlcs t-cost term)) (cb (* term +hl-p+)))
                 (declare (type u32 term base cb))
                 (unless (= (hlcs t-op term) +hlr-const+)
                   (when (/= (hlcs f-xor i) 0) (hlk-hit max +hlh-xor+ term (1+ base) (hlcs f-xor i) 0))
                   (when (/= (hlcs f-and i) 0) (hlk-hit max +hlh-and+ term (1+ base) (hlcs f-and i) 0))
                   (when (/= (hlcs f-or i) 0) (hlk-hit max +hlh-or+ term (1+ base) (hlcs f-or i) 0))
                   (when (/= (hlcs f-aa i) 0)
                     (hlk-hit max +hlh-affine+ term
                              (+ base (if (/= (hlcs f-aa i) 1) 1 0) (if (/= (hlcs f-ab i) 0) 1 0))
                              (hlcs f-aa i) (hlcs f-ab i)))
                   (when (and (= (hlcs t-op term) +hlr-var+) (>= w 8))
                     (when (< (hlcs nhit) max)
                       (let ((k (hlk-pext-k cb +hl-p+ w)))
                         (declare (type u64 k))
                         (when (/= k 0) (hlk-hit max +hlh-pext+ term (+ base 3) k 0))))
                     (when (< (hlcs nhit) max)
                       (let ((k (hlk-pdep-k cb +hl-p+ w)))
                         (declare (type u64 k))
                         (when (/= k 0) (hlk-hit max +hlh-pdep+ term (+ base 3) k 0)))))))))
    (hlcs nhit)))

(defun hlk-bitmoves (x w k kind)
  "the bits that mask K moves, from node X: the runs of bits that move together, each shifted and
   masked, joined by OR -> the root (holes.c's emit_bitmoves)"
  (declare (type (signed-byte 32) x) (type u32 w kind) (type u64 k))
  (let ((n 0) (acc -1) (wm (hlk-mask w)) (j 0))
    (declare (type u32 n j) (type (signed-byte 32) acc) (type u64 wm))
    ;; pext: bit j of the result is the j-th set bit of K; pdep: the j-th set bit of K is bit j of X
    (dotimes (p 64)
      (when (= (logand (ash k (- p)) 1) 1)
        (if (= kind +hlh-pext+)
            (setf (hlcs bsrc n) p (hlcs bdst n) n)
            (setf (hlcs bsrc n) n (hlcs bdst n) p))
        (setq n (1+ n))))
    (loop while (< j n)
          do (let ((e (1+ j)) (cur x) (sh 0) (m 0))
               (declare (type u32 e) (type (signed-byte 32) cur sh) (type u64 m))
               (loop while (and (< e n) (= (hlcs bsrc e) (+ (hlcs bsrc (1- e)) 1))
                                (= (hlcs bdst e) (+ (hlcs bdst (1- e)) 1)))
                     do (setq e (1+ e)))
               (setq m (logand (hlk-u64 (ash (hlk-mask (- e j)) (the (unsigned-byte 6) (hlcs bdst j)))) wm)
                     sh (- (hlcs bdst j) (hlcs bsrc j)))
               (cond ((> sh 0) (setq cur (hlk-push +hle-shl+ cur (hlk-push +hle-const+ -1 -1 sh) 0)))
                     ((< sh 0) (setq cur (hlk-push +hle-shr+ cur (hlk-push +hle-const+ -1 -1 (- sh)) 0))))
               (setq cur (hlk-push +hle-and+ cur (hlk-push +hle-const+ -1 -1 m) 0))
               (setq acc (if (< acc 0) cur (hlk-push +hle-or+ acc cur 0)))
               (setq j e)))
    (if (>= acc 0) acc (hlk-push +hle-const+ -1 -1 0))))

(defun hlk-hit-expr (db n)
  "the nodes of hit N -> its root (holes.c's ctil_snip_hit_expr)"
  (declare (type u32 db n))
  (let ((root (hlk-term-expr (hlcs h-term n))) (kind (hlcs h-kind n)) (w (hlcs db-w db)))
    (declare (type (signed-byte 32) root) (type u32 kind w))
    (cond ((= kind +hlh-xor+) (hlk-push +hle-xor+ root (hlk-push +hle-const+ -1 -1 (hlcs h-a n)) 0))
          ((= kind +hlh-and+) (hlk-push +hle-and+ root (hlk-push +hle-const+ -1 -1 (hlcs h-a n)) 0))
          ((= kind +hlh-or+) (hlk-push +hle-or+ root (hlk-push +hle-const+ -1 -1 (hlcs h-a n)) 0))
          ((= kind +hlh-affine+)
           (let ((m (hlk-mask w)) (cur root))
             (declare (type u64 m) (type (signed-byte 32) cur))
             (let ((ua (logand (hlcs h-a n) m)) (ub (logand (hlcs h-b n) m)))
               (declare (type u64 ua ub))
               (cond ((= ua m) (setq cur (hlk-push +hle-neg+ cur -1 0)))
                     ((/= ua 1) (setq cur (hlk-push +hle-mul+ cur (hlk-push +hle-const+ -1 -1 ua) 0))))
               (when (/= ub 0) (setq cur (hlk-push +hle-add+ cur (hlk-push +hle-const+ -1 -1 ub) 0))))
             cur))
          ((or (= kind +hlh-pext+) (= kind +hlh-pdep+)) (hlk-bitmoves root w (hlcs h-a n) kind))
          (t root))))

;;; ---- the entries: what holes.lisp and rules.lisp call -------------------------------------

(defmacro hl-entry (name c-name lambda-list &body body)
  "an entry of the store, for holes.lisp and rules.lisp: ctil lowers it into itself, as hlc_C-NAME
   (core's DEFINE-ENGINE-ENTRY), and runs that C in its place"
  `(define-engine-entry holecore ,name ,c-name ,lambda-list ,@body))

(hl-entry hlc-failed "failed" ()
  "0, or why the last entry could not answer (+HL-FULL-...+); each entry that can fail clears it first"
  (hlcs failed))

(hl-entry hlc-db "db" (nin width cost bmi1)
  "the DB of NIN inputs of WIDTH bits, of costs up to COST, with BMI1's operations (1) or not (0),
   made the first time -> its handle + 1; 0 when full"
  (declare (type (signed-byte 64) nin width cost) (type u32 bmi1))
  (setf (hlcs failed) 0)
  (let ((r 0))
    (declare (type u32 r))
    (dotimes (d (hlcs ndb))
      (when (and (= r 0) (= (hlcs db-nin d) nin) (= (hlcs db-width d) width) (= (hlcs db-cost d) cost)
                 (= (hlcs db-bmi1 d) bmi1))
        (setq r (1+ d))))
    (if (/= r 0) r (hlk-db-make nin width cost bmi1))))

(hl-entry hlc-db-terms "db_terms" (db)
  "the terms of DB"
  (declare (type u32 db))
  (hlcs db-n db))

(hl-entry hlc-dbs "dbs" ()
  "the DBs made"
  (hlcs ndb))

(hl-entry hlc-points "points" (nin w)
  "the 32 points of each of NIN inputs (1 to 3) of W bits (1 to 64), for HLC-POINT"
  (declare (type u32 nin w))
  (hlk-points nin w))

(hl-entry hlc-point "point" (j i)
  "point I of input J"
  (declare (type u32 j i))
  (hlcs pt (+ (* j +hl-p+) i)))

(hl-entry hlc-cands "cands" (db max)
  "the first MAX candidate rules of DB (0: 4096), or all when fewer -> how many; #xFFFFFFFF when
   the DB kept fewer"
  (declare (type u32 db max))
  (setf (hlcs failed) 0)
  (let ((want (min (if (= max 0) 4096 max) (hlcs db-call db))))
    (declare (type u32 want))
    (if (> want (hlcs db-nc db))
        (progn (hlk-fail +hl-full-cands+) #xFFFFFFFF)
        want)))

(hl-entry hlc-cand-lhs "cand_lhs" (db i)
  "the expression of candidate I's left side -> its root"
  (declare (type u32 db i))
  (setf (hlcs failed) 0 (hlcs en) 0)
  (let* ((c (+ (hlcs db-c0 db) i)) (op (hlcs c-op c))
         (ea (hlk-term-expr (hlcs c-a c)))
         (eb (if (> (hlk-arity op) 1) (hlk-term-expr (hlcs c-b c)) -1)))
    (declare (type u32 c op) (type (signed-byte 32) ea eb))
    (hlk-op-expr op ea eb)))

(hl-entry hlc-cand-rhs "cand_rhs" (db i)
  "the expression of candidate I's right side, the bank's term -> its root"
  (declare (type u32 db i))
  (setf (hlcs failed) 0 (hlcs en) 0)
  (hlk-term-expr (hlcs c-ex (+ (hlcs db-c0 db) i))))

(hl-entry hlc-cand-cost "cand_cost" (db i side)
  "the cost of candidate I's left side (SIDE 0) or right side (1)"
  (declare (type u32 db i side))
  (let ((c (+ (hlcs db-c0 db) i)))
    (declare (type u32 c))
    (if (= side 0) (hlcs c-cost c) (hlcs t-cost (hlcs c-ex c)))))

(hl-entry hlc-col "col" (i v)
  "value I of the column to look up"
  (declare (type u32 i) (type u64 v))
  (setf (hlcs tcol i) v)
  0)

(hl-entry hlc-lookup "lookup" (db)
  "the term of DB whose column is the column to look up -> its expression's root + 1; 0: none"
  (declare (type u32 db))
  (let ((e (hlk-find db (hlk-hash-of 0 0) 0 0)))
    (declare (type u32 e))
    (setf (hlcs failed) 0 (hlcs en) 0 (hlcs nhit) 0)
    (if (= e 0)
        0
        (progn (hlk-hit 1 +hlh-exact+ (1- e) (hlcs t-cost (1- e)) 0 0)
               (+ (hlk-term-expr (1- e)) 1)))))

(hl-entry hlc-holes "holes" (db max)
  "the hits of the column to look up in DB, MAX (1 to +HL-HITS+) at most -> how many"
  (declare (type u32 db max))
  (hlk-holes db max))

(hl-entry hlc-hit-expr "hit_expr" (db n)
  "the expression of hit N -> its root"
  (declare (type u32 db n))
  (setf (hlcs failed) 0 (hlcs en) 0)
  (hlk-hit-expr db n))

(hl-entry hlc-hit-cost "hit_cost" (n)
  (declare (type u32 n))
  (hlcs h-cost n))

(hl-entry hlc-hit-kind "hit_kind" (n)
  "+HLH-EXACT+, +HLH-AFFINE+, ..."
  (declare (type u32 n))
  (hlcs h-kind n))

(hl-entry hlc-e-op "e_op" (i) "+HLE-...+" (declare (type u32 i)) (hlcs e-op i))
(hl-entry hlc-e-a "e_a" (i) (declare (type u32 i)) (hlcs e-a i))
(hl-entry hlc-e-b "e_b" (i) (declare (type u32 i)) (hlcs e-b i))
(hl-entry hlc-e-k "e_k" (i) (declare (type u32 i)) (hlcs e-k i))

(hl-entry hlc-solve-in "solve_in" (i c y)
  "value I of HLC-SOLVE's columns C and Y; 0 when I is past +HL-NP+"
  (declare (type u32 i) (type u64 c y))
  (if (>= i +hl-np+)
      (hlk-fail +hl-full-np+)
      (progn (setf (hlcs s-c i) c (hlcs s-y i) y) 1)))

(hl-entry hlc-solve "solve" (np w)
  "the constant-hole fits of Y around C, NP values at W bits: 1 xor, 2 and, 4 or, 8 affine, 16 pext,
   32 pdep, for HLC-FIT"
  (declare (type u32 np w))
  (let ((cb #xFFFFFFFF) (r 0))
    (declare (type u32 cb r))
    (setf (hlcs fit-xor) (hlk-xor-k cb np w) (hlcs fit-and) (hlk-and-k cb np w)
          (hlcs fit-or) (hlk-or-k cb np w) (hlcs fit-aa) (hlk-affine-a cb np w)
          (hlcs fit-ab) (if (= (hlcs fit-aa) 0) 0 (hlk-affine-b cb (hlcs fit-aa) w))
          (hlcs fit-pext) (hlk-pext-k cb np w) (hlcs fit-pdep) (hlk-pdep-k cb np w))
    (when (/= (hlcs fit-xor) 0) (setq r (logior r 1)))
    (when (/= (hlcs fit-and) 0) (setq r (logior r 2)))
    (when (/= (hlcs fit-or) 0) (setq r (logior r 4)))
    (when (/= (hlcs fit-aa) 0) (setq r (logior r 8)))
    (when (/= (hlcs fit-pext) 0) (setq r (logior r 16)))
    (when (/= (hlcs fit-pdep) 0) (setq r (logior r 32)))
    r))

(hl-entry hlc-fit "fit" (k)
  "HLC-SOLVE's constant K: 0 xor, 1 and, 2 or, 3 affine a, 4 affine b, 5 pext, 6 pdep"
  (declare (type u32 k))
  (case k
    (0 (hlcs fit-xor)) (1 (hlcs fit-and)) (2 (hlcs fit-or)) (3 (hlcs fit-aa)) (4 (hlcs fit-ab))
    (5 (hlcs fit-pext)) (t (hlcs fit-pdep))))

;; the evaluator runs ctil's C of the entries above from here on, when ctil was built from this file
#+ctil (%engine 'holecore)
