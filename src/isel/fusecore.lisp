;;;; fusecore.lisp - the DAG fusion cover, in the static subset.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The cover of a DAG of operations by the fusions that a host declares (after ucas's src/fuse.c
;;;; [UCAS]): an exact cost over trees, which the DAG makes at its shared and pinned
;;;; nodes, by dynamic programming from the operands to their users. A node is its own operation
;;;; (its OWN cost), the root of a pattern fusion that absorbs the nodes of the pattern, or the
;;;; root of a k-input LUT that absorbs a cut of bitwise logic (k-feasible cuts [CONG94]). A
;;;; pattern fusion can have operands of a width (proved by a range, or by the demanded bits and a
;;;; pattern that only low bits go into), a shift that matches a multiply or a divide by a power of
;;;; two, and commuted operands. A source modifier (USERS) is free in a user of the classes it
;;;; names, when all users are of those classes; a result modifier (MAKERS) only takes operands
;;;; that an operation of its classes makes. Then: the registers of each class that the covered
;;;; DAG needs at once, in the Sethi-Ullman order of each root's operands [SETHI70], their price
;;;; past the registers there are, and the critical path of the covered DAG. The steps are those of
;;;; what was tools/ctil/src/fuse.c, in the same order, and the costs are single floats, as its C
;;;; floats were.
;;;;
;;;; This file is an engine (docs/ctil.md, "Engines"). ctil lowers the entries (FUSG-...) to C and
;;;; runs that C in their place; ECL runs this Lisp. Entries take and give integers only: a float
;;;; goes in and out as its IEEE bits. fuse.lisp's FUSE-COVER gives the entries the nodes and the
;;;; fusions, and reads the cover back.
;;;;
;;;; A node's operands are node numbers, -1 for none. The op codes are +FUSK-NONE+ to +FUSK-WRAP+.
;;;; When a capacity is full, FUSG-FAILED gives the cause and the cover is not made.

(in-package :isel)

;;; ---- capacities ---------------------------------------------------------------------------

;; Measured on the callers of FUSE-COVER, which are tests (isel_mcaregs, isel_fuse; the PPU x86 search
;; does not call it): at most 26 nodes and 5 pattern nodes in one cover. The random covers of
;; fusenative.lisp have at most 91 nodes and 29 pattern nodes (all its fusions at once). A full
;; capacity gives no cover: FUSE-COVER warns (one line on stderr) and gives NIL.
(defconstant +fusk-nodes+ 96 "nodes of one graph: 3.7 times 26")
(defconstant +fusk-pats+ 64 "pattern nodes of the fusions of one cover: 2.2 times 29")
;; the limits of tools/ctil/src/fuse.c, which are part of what the cover answers
(defconstant +fusk-fusions+ 64 "fusions of one cover: FUSE-COVER ignores the ones past these")
(defconstant +fusk-maxp+ 6 "operands of a fusion")
(defconstant +fusk-maxcut+ 24 "cuts of a node")
(defconstant +fusk-inter+ 32 "nodes that one pattern absorbs, its root not included")
(defconstant +fusk-cone+ 32 "nodes of a cut's cone")
(defconstant +fusk-cone-stack+ 64 "the stack of the walk of a cut's cone: an operand past it is not walked")
;; the cuts: each node's +FUSK-MAXCUT+, then those of one node's work (ACC, TMP, SUB, R, LEAF) and
;; each node's best cut
(defconstant +fusk-cut-acc+ (* +fusk-nodes+ +fusk-maxcut+))
(defconstant +fusk-cut-tmp+ (+ +fusk-cut-acc+ +fusk-maxcut+))
(defconstant +fusk-cut-sub+ (+ +fusk-cut-tmp+ +fusk-maxcut+))
(defconstant +fusk-cut-r+ (+ +fusk-cut-sub+ +fusk-maxcut+ 1))
(defconstant +fusk-cut-leaf+ (+ +fusk-cut-r+ 1))
(defconstant +fusk-cut-best+ (+ +fusk-cut-leaf+ 1))
(defconstant +fusk-cuts+ (+ +fusk-cut-best+ +fusk-nodes+))
;; the sizes of the arrays of more than one element per node, fusion, pattern node or cut
(defconstant +fusk-node-args+ (* 3 +fusk-nodes+) "three per node: its operands; its registers of each class")
(defconstant +fusk-operands+ (* +fusk-maxp+ +fusk-fusions+))
(defconstant +fusk-inters+ (* +fusk-inter+ +fusk-fusions+))
(defconstant +fusk-pat-args+ (* 3 +fusk-pats+))
(defconstant +fusk-cut-leaves+ (* 6 +fusk-cuts+))
(defconstant +fusk-cone-stacks+ (* +fusk-cone-stack+ +fusk-maxcut+))
(defconstant +fusk-cones+ (* +fusk-cone+ +fusk-maxcut+))

;;; ---- codes ----------------------------------------------------------------------------------

;; the operations (tools/ctil/src/fuse.h's enum ctil_fop)
(defconstant +fusk-none+ 0)
(defconstant +fusk-const+ 1)
(defconstant +fusk-var+ 2)
(defconstant +fusk-add+ 3)
(defconstant +fusk-sub+ 4)
(defconstant +fusk-mul+ 5)
(defconstant +fusk-div+ 6)
(defconstant +fusk-mod+ 7)
(defconstant +fusk-and+ 8)
(defconstant +fusk-or+ 9)
(defconstant +fusk-xor+ 10)
(defconstant +fusk-shl+ 11)
(defconstant +fusk-shr+ 12)
(defconstant +fusk-neg+ 13)
(defconstant +fusk-not+ 14)
(defconstant +fusk-min+ 15)
(defconstant +fusk-max+ 16)
(defconstant +fusk-sel+ 17)
(defconstant +fusk-wrap+ 18)

;; the kinds of a fusion's operand
(defconstant +fusk-p-int+ 0)
(defconstant +fusk-p-float+ 1)
(defconstant +fusk-p-const+ 2)
(defconstant +fusk-p-any+ 3)
(defconstant +fusk-p-lane+ 4)

;; a node's choice in the cover
(defconstant +fusk-plain+ 0)
(defconstant +fusk-pat+ 1)
(defconstant +fusk-lut+ 2)

;; why there is no cover (FUSG-FAILED)
(defconstant +fusk-full-nodes+ 1 "+FUSK-NODES+")
(defconstant +fusk-full-pats+ 2 "+FUSK-PATS+")
(defconstant +fusk-full-fusions+ 3 "+FUSK-FUSIONS+")

;;; ---- the store ----------------------------------------------------------------------------

(defstore fuskg *fuskg*
  (failed)
  ;; the graph: N nodes
  (n) (has-ranged) (has-dem)
  (op +fusk-nodes+ (unsigned-byte 8)) (isk +fusk-nodes+ (unsigned-byte 8))
  (fp +fusk-nodes+ (unsigned-byte 8)) (f64 +fusk-nodes+ (unsigned-byte 8))
  (uns +fusk-nodes+ (unsigned-byte 8)) (isbool +fusk-nodes+ (unsigned-byte 8))
  (nocontract +fusk-nodes+ (unsigned-byte 8)) (pinned +fusk-nodes+ (unsigned-byte 8))
  (islane +fusk-nodes+ (unsigned-byte 8)) (ranged +fusk-nodes+ (unsigned-byte 8))
  (kv +fusk-nodes+ (signed-byte 64)) (kr +fusk-nodes+ double-float)
  (arg +fusk-node-args+ (signed-byte 32))       ; node I's operand K at 3 * I + K
  (uses +fusk-nodes+) (cls +fusk-nodes+ (signed-byte 32))
  (lo +fusk-nodes+ (signed-byte 64)) (hi +fusk-nodes+ (signed-byte 64)) (dem +fusk-nodes+ (unsigned-byte 64))
  (own +fusk-nodes+ single-float) (own0 +fusk-nodes+ single-float)
  ;; the cover: each node's cost in it, the fusion that covers it and the root that absorbed it
  (eff +fusk-nodes+ single-float) (fz +fusk-nodes+ (signed-byte 32)) (by +fusk-nodes+ (signed-byte 32))
  (total nil single-float) (live1) (live2) (spills)
  ;; the fusions: NFL of them
  (nfl)
  (np +fusk-fusions+ (signed-byte 32)) (lut +fusk-fusions+ (signed-byte 32)) (pat-root +fusk-fusions+)
  (pkind +fusk-operands+ (unsigned-byte 8))   ; operand K of fusion Q at 6 * Q + K
  (pbits +fusk-operands+ (unsigned-byte 8))
  (psgn +fusk-operands+ (unsigned-byte 8))
  (price +fusk-fusions+ single-float) (price64 +fusk-fusions+ single-float)
  (latency +fusk-fusions+ single-float) (contract +fusk-fusions+ (unsigned-byte 8))
  (users +fusk-fusions+ (unsigned-byte 64)) (makers +fusk-fusions+ (unsigned-byte 64))
  ;; the pattern nodes of all fusions: NPAT of them, operands before their users
  (npat)
  (pop +fusk-pats+ (unsigned-byte 8)) (pfp +fusk-pats+ (unsigned-byte 8)) (pisbool +fusk-pats+ (unsigned-byte 8))
  (pa +fusk-pat-args+ (signed-byte 32))         ; a VAR's operand slot is its first
  (pki +fusk-pats+ (signed-byte 64)) (pkr +fusk-pats+ double-float)
  ;; a match of fusion Q: the node bound to each operand, and the nodes the pattern absorbs
  (bind +fusk-operands+ (signed-byte 32))
  (inter +fusk-inters+ (signed-byte 32)) (ninter +fusk-fusions+)
  ;; the dynamic programme
  (cur) (lutk) (lutf nil (signed-byte 32))
  (best +fusk-nodes+ single-float) (choice +fusk-nodes+ (unsigned-byte 8)) (which +fusk-nodes+)
  (bad +fusk-nodes+ (unsigned-byte 8)) (stack +fusk-nodes+)
  ;; each fusion's match at the node CUR (FUSK-PAT-ITEM): the nodes whose costs it adds
  (pat-ok +fusk-fusions+ (unsigned-byte 8)) (pat-nb +fusk-fusions+)
  (pat-b +fusk-operands+ (signed-byte 32))
  ;; the cuts (+FUSK-ACC+ ...): a cut is its NCUT-N leaves
  (ncut +fusk-nodes+) (cut-n +fusk-cuts+) (cut-l +fusk-cut-leaves+ (signed-byte 32))
  ;; each cut of the node CUR (FUSK-CUT-ITEM): 1 when its cone has 2 nodes or more
  (cut-ok +fusk-maxcut+ (unsigned-byte 8))
  (cone-st +fusk-cone-stacks+ (signed-byte 32))
  (cone +fusk-cones+ (signed-byte 32))
  ;; the registers live at once
  (need +fusk-node-args+) (kids +fusk-nodes+ (signed-byte 32)) (cn +fusk-nodes+ (signed-byte 32))
  (hold +fusk-nodes+ (signed-byte 32)) (seen +fusk-nodes+ (unsigned-byte 8))
  ;; the critical path: each node's latency (NLAT, when HAS-NLAT) and when its value is ready
  (has-nlat) (nlat +fusk-nodes+ single-float) (at +fusk-nodes+ single-float))

(defmacro fuskg (slot &optional (index nil index-p))
  "the store's counter SLOT, or element INDEX of its array SLOT"
  (let ((reader (intern (format nil "FUSKG-~A" slot) :isel)))
    (if index-p `(aref (,reader *fuskg*) ,index) `(,reader *fuskg*))))

(defun fusk-fail (why)
  "the cover cannot be made, because of WHY; the first cause is kept"
  (declare (type u32 why))
  (when (= (fuskg failed) 0) (setf (fuskg failed) why))
  0)

;; the IEEE bits of a single float, and the float of bits: an entry gives and takes integers only
(defun fusk-bits (x)
  (declare (type single-float x))
  #+ctil (ldb (byte 32 0) (%float-bits x))
  #-ctil (ldb (byte 32 0) (si:single-float-bits x)))

(defun fusk-float (u)
  (declare (type u32 u))
  #+ctil (%bits-float u nil)
  #-ctil (si:bits-single-float u))

(defun fusk-double (u)
  (declare (type u64 u))
  #+ctil (%bits-float u t)
  #-ctil (si:bits-double-float u))

(defun fusk-arg (i k)
  (declare (type s32 i k))
  (fuskg arg (+ (* 3 i) k)))

(defun fusk-arity (op)
  (declare (type u32 op))
  (cond ((or (= op +fusk-neg+) (= op +fusk-not+) (= op +fusk-wrap+)) 1)
        ((or (and (>= op +fusk-add+) (<= op +fusk-shr+)) (= op +fusk-min+) (= op +fusk-max+)) 2)
        ((= op +fusk-sel+) 3)
        (t 0)))

(defun fusk-comm (op)
  (declare (type u32 op))
  (or (= op +fusk-add+) (= op +fusk-mul+) (= op +fusk-and+) (= op +fusk-or+) (= op +fusk-xor+)
      (= op +fusk-min+) (= op +fusk-max+)))

(defun fusk-cost (q dbl)
  "fusion Q's price, for a node of doubles when DBL is 1"
  (declare (type s32 q) (type u32 dbl))
  (if (and (/= dbl 0) (> (fuskg price64 q) 0.0)) (fuskg price64 q) (fuskg price q)))

;;; ---- the graph ----------------------------------------------------------------------------

(defun fusk-inner-ok (i)
  "T when node I can be inside a tree: one user, not pinned"
  (declare (type s32 i))
  (and (= (fuskg uses i) 1) (= (fuskg pinned i) 0)))

(defun fusk-logic-p (i)
  "T when node I is integer bitwise logic, which a LUT can take"
  (declare (type s32 i))
  (let ((op (fuskg op i)))
    (declare (type u32 op))
    (and (= (fuskg fp i) 0) (= (fuskg isbool i) 0)
         (or (= op +fusk-and+) (= op +fusk-or+) (= op +fusk-xor+) (= op +fusk-not+)))))

(defun fusk-log2 (v)
  "K when V is 2^K, else -1"
  (declare (type s64 v))
  (if (or (<= v 0) (/= (logand v (1- v)) 0))
      -1
      (let ((k 0))
        (declare (type s32 k))
        (loop while (> v 1) do (setq v (ash v -1) k (1+ k)))
        k)))

;;; ---- pattern fusions: the match ---------------------------------------------------------

(defun fusk-pa (p k)
  (declare (type s32 p k))
  (fuskg pa (+ (* 3 p) k)))

(defun fusk-low-closed (p)
  "T when the low bits of pattern node P's value come only from the low bits of its operands"
  (declare (type s32 p))
  (let ((op (fuskg pop p)))
    (declare (type u32 op))
    (cond ((or (= op +fusk-var+) (= op +fusk-const+)) t)
          ((or (= op +fusk-add+) (= op +fusk-sub+) (= op +fusk-mul+) (= op +fusk-and+) (= op +fusk-or+)
               (= op +fusk-xor+))
           (and (fusk-low-closed (fusk-pa p 0)) (fusk-low-closed (fusk-pa p 1))))
          ((or (= op +fusk-neg+) (= op +fusk-not+)) (fusk-low-closed (fusk-pa p 0)))
          ((= op +fusk-shl+)
           (and (= (fuskg pop (fusk-pa p 1)) +fusk-const+) (fusk-low-closed (fusk-pa p 0))))
          (t nil))))

(defun fusk-match-start (q)
  "an empty match of fusion Q"
  (declare (type s32 q))
  (dotimes (k +fusk-maxp+) (setf (fuskg bind (+ (* +fusk-maxp+ q) k)) -1))
  (setf (fuskg ninter q) 0)
  0)

(defun fusk-match-back (q b0 b1 b2 b3 b4 b5 ni)
  "fusion Q's match as it was: its binds B0 to B5 and NI absorbed nodes (a match only adds to them)"
  (declare (type s32 q b0 b1 b2 b3 b4 b5) (type u32 ni))
  (let ((at (* +fusk-maxp+ q)))
    (declare (type s32 at))
    (setf (fuskg bind at) b0 (fuskg bind (1+ at)) b1 (fuskg bind (+ at 2)) b2
          (fuskg bind (+ at 3)) b3 (fuskg bind (+ at 4)) b4 (fuskg bind (+ at 5)) b5
          (fuskg ninter q) ni))
  0)

(defmacro fusk-saving (q &body body)
  "BODY, where (FUSK-RESTORE Q) puts fusion Q's match back as it was before BODY"
  (let ((at (gensym "AT")))
    `(let* ((,at (* +fusk-maxp+ ,q))
            (sb0 (fuskg bind ,at)) (sb1 (fuskg bind (+ ,at 1))) (sb2 (fuskg bind (+ ,at 2)))
            (sb3 (fuskg bind (+ ,at 3))) (sb4 (fuskg bind (+ ,at 4))) (sb5 (fuskg bind (+ ,at 5)))
            (sni (fuskg ninter ,q)))
       (declare (type s32 ,at sb0 sb1 sb2 sb3 sb4 sb5) (type u32 sni))
       ,@body)))

(defmacro fusk-restore (q)
  "in FUSK-SAVING's body: fusion Q's match as it was before it"
  `(fusk-match-back ,q sb0 sb1 sb2 sb3 sb4 sb5 sni))

(defun fusk-bind (q sl x)
  "operand SL of fusion Q is node X: T when it was free, or X already"
  (declare (type s32 q sl x))
  (let ((at (+ (* +fusk-maxp+ q) sl)))
    (declare (type s32 at))
    (if (>= (fuskg bind at) 0)
        (= (fuskg bind at) x)
        (progn (setf (fuskg bind at) x) t))))

(defun fusk-match-amount (q p kn e)
  "pattern node P of fusion Q against a shift amount E, the log2 of the constant node KN"
  (declare (type s32 q p kn e))
  (let ((op (fuskg pop p)))
    (declare (type u32 op))
    (cond ((= op +fusk-const+) (= (fuskg pki p) e))
          ((and (= op +fusk-var+)
                (let ((kind (fuskg pkind (+ (* +fusk-maxp+ q) (fusk-pa p 0)))))
                  (declare (type u32 kind))
                  (or (= kind +fusk-p-const+) (= kind +fusk-p-any+))))
           (fusk-bind q (fusk-pa p 0) kn))
          (t nil))))

(defun fusk-var-ok (q sl i root)
  "T when node I can be operand SL of fusion Q, whose match is at node ROOT"
  (declare (type s32 q sl i root))
  (let* ((at (+ (* +fusk-maxp+ q) sl)) (kind (fuskg pkind at)) (bits (fuskg pbits at)) (sgn (fuskg psgn at)))
    (declare (type s32 at) (type u32 kind bits sgn))
    (cond ((= kind +fusk-p-int+)
           (cond ((or (/= (fuskg fp i) 0) (/= (fuskg isbool i) 0)) nil)
                 ((= bits 0) t)
                 (t (let ((top (ash 1 (- bits sgn))))
                      (declare (type s64 top))
                      ;; of the width by the range, or by the demanded bits of the root and a pattern
                      ;; that only low bits go into
                      (not (and (or (= (fuskg has-ranged) 0) (= (fuskg ranged i) 0) (>= (fuskg hi i) top)
                                    (< (fuskg lo i) (if (/= sgn 0) (- top) 0)))
                                (or (/= sgn 0) (= (fuskg has-dem) 0) (/= (ash (fuskg dem root) (- bits)) 0)
                                    (not (fusk-low-closed (fuskg pat-root q))))))))))
          ((= kind +fusk-p-float+) (/= (fuskg fp i) 0))
          ((= kind +fusk-p-const+)
           (and (/= (fuskg isk i) 0)
                (or (= bits 0)
                    (not (or (/= (fuskg fp i) 0) (< (fuskg kv i) 0) (>= (fuskg kv i) (ash 1 bits)))))))
          ((= kind +fusk-p-lane+) (/= (fuskg islane i) 0))
          (t t))))

(defun fusk-match-args (q p i root swap)
  "the operands of pattern node P against node I's (the first two swapped when SWAP is 1)"
  (declare (type s32 q p i root) (type u32 swap))
  (let ((ar (fusk-arity (fuskg pop p))) (ok t))
    (declare (type u32 ar))
    (dotimes (k (min ar 3))
      (when ok
        (let ((x (fusk-arg i (if (and (= swap 1) (< k 2)) (- 1 k) k))) (pk (fusk-pa p k)))
          (declare (type s32 x pk))
          (when (or (< x 0) (< pk 0) (not (fusk-match q pk x root)))
            (setq ok nil)))))
    ok))

(defun fusk-match (q p i root)
  "T when pattern node P of fusion Q matches node I, in the match at node ROOT: the binds of the
   operands and the absorbed nodes are added to Q's match (on NIL, some can stay)"
  (declare (type s32 q p i root))
  (let ((op (fuskg pop p)))
    (declare (type u32 op))
    (block match
      (when (= op +fusk-var+)
        (let ((sl (fusk-pa p 0)))
          (declare (type s32 sl))
          (return-from match
            (and (>= sl 0) (< sl (fuskg np q)) (fusk-var-ok q sl i root) (fusk-bind q sl i)))))
      (when (= op +fusk-const+)
        (return-from match
          (and (/= (fuskg isk i) 0)
               (if (/= (fuskg pfp p) 0)
                   (and (/= (fuskg fp i) 0) (= (fuskg kr i) (fuskg pkr p)))
                   (and (= (fuskg fp i) 0) (= (fuskg kv i) (fuskg pki p)))))))
      (when (or (/= (fuskg isk i) 0) (and (/= i root) (not (fusk-inner-ok i)))) (return-from match nil))
      (when (or (/= (if (/= (fuskg fp i) 0) 1 0) (if (/= (fuskg pfp p) 0) 1 0))
                (/= (if (/= (fuskg isbool i) 0) 1 0) (if (/= (fuskg pisbool p) 0) 1 0)))
        (return-from match nil))
      (when (and (/= (fuskg contract q) 0) (/= (fuskg nocontract i) 0)) (return-from match nil))
      (when (/= i root)
        (when (= (fuskg ninter q) +fusk-inter+) (return-from match nil))
        (setf (fuskg inter (+ (* +fusk-inter+ q) (fuskg ninter q))) i (fuskg ninter q) (+ (fuskg ninter q) 1)))
      (when (/= (fuskg op i) op)
        ;; a shift left by K is a multiply by 2^K; a shift right, an unsigned divide
        (when (or (and (= op +fusk-shl+) (= (fuskg op i) +fusk-mul+) (= (fuskg fp i) 0))
                  (and (= op +fusk-shr+) (= (fuskg op i) +fusk-div+) (/= (fuskg uns i) 0)))
          (loop for j from (if (= op +fusk-shl+) 0 1) below 2
                do (let ((kn (fusk-arg i j)) (xn (fusk-arg i (- 1 j))))
                     (declare (type s32 kn xn))
                     (fusk-saving q
                       (unless (or (< kn 0) (< xn 0) (= (fuskg isk kn) 0) (< (fusk-log2 (fuskg kv kn)) 0))
                         (when (and (fusk-match q (fusk-pa p 0) xn root)
                                    (fusk-match-amount q (fusk-pa p 1) kn (fusk-log2 (fuskg kv kn))))
                           (return-from match t))
                         (fusk-restore q))))))
        (return-from match nil))
      (fusk-saving q
        (when (fusk-match-args q p i root 0) (return-from match t))
        (fusk-restore q)
        (when (and (fusk-comm op) (= (fusk-arity op) 2) (fusk-match-args q p i root 1))
          (return-from match t))
        (fusk-restore q))
      nil)))

(defun fusk-bind-first (q l)
  "T when operand L of fusion Q's match is bound to no node that an operand before it is"
  (declare (type s32 q l))
  (let ((b (fuskg bind (+ (* +fusk-maxp+ q) l))) (first t))
    (declare (type s32 b))
    (dotimes (d l) (when (= (fuskg bind (+ (* +fusk-maxp+ q) d)) b) (setq first nil)))
    first))

;; kernel: one item per Q
(defun fusk-pat-item (q)
  "fusion Q as the root of node CUR: PAT-OK 1 when it matches, PAT-B the nodes whose costs it adds"
  (declare (type s32 q))
  (let ((i (fuskg cur)) (ok 0) (nb 0))
    (declare (type s32 i) (type u32 ok nb))
    (when (and (= (fuskg lut q) 0) (= (fuskg users q) 0))
      (fusk-match-start q)
      (when (fusk-match q (fuskg pat-root q) i i)
        (setq ok 1)
        ;; a result modifier: each operand is made by an operation of its classes
        (when (/= (fuskg makers q) 0)
          (block makers
            (dotimes (l (max 0 (fuskg np q)))
              (let ((b (fuskg bind (+ (* +fusk-maxp+ q) l))))
                (declare (type s32 b))
                (unless (= (fuskg pkind (+ (* +fusk-maxp+ q) l)) +fusk-p-const+)
                  (when (or (< b 0) (/= (fuskg isk b) 0) (not (fusk-inner-ok b))
                            (< (fuskg cls b) 0) (>= (fuskg cls b) 64)
                            (= (logand (ash (fuskg makers q) (- (fuskg cls b))) 1) 0))
                    (setq ok 0)
                    (return-from makers 0)))))))
        (when (= ok 1)
          (dotimes (l (max 0 (fuskg np q)))
            (let ((b (fuskg bind (+ (* +fusk-maxp+ q) l))))
              (declare (type s32 b))
              (when (and (>= b 0) (fusk-bind-first q l) (fusk-inner-ok b))
                (setf (fuskg pat-b (+ (* +fusk-maxp+ q) nb)) b nb (1+ nb))))))))
    (setf (fuskg pat-ok q) ok (fuskg pat-nb q) nb)
    0))

;;; ---- k-feasible LUT cuts ------------------------------------------------------------------

(defun fusk-cut-copy (from to)
  (declare (type u32 from to))
  (setf (fuskg cut-n to) (fuskg cut-n from))
  (dotimes (k 6) (setf (fuskg cut-l (+ (* 6 to) k)) (fuskg cut-l (+ (* 6 from) k))))
  0)

(defun fusk-cut-has (c x)
  "T when cut C has leaf X"
  (declare (type u32 c) (type s32 x))
  (let ((has nil))
    (dotimes (k (fuskg cut-n c)) (when (= (fuskg cut-l (+ (* 6 c) k)) x) (setq has t)))
    has))

(defun fusk-cut-merge (a b k r)
  "cut R, the leaves of cuts A and B: 0 when they are more than K"
  (declare (type u32 a b k r))
  (fusk-cut-copy a r)
  (block merge
    (dotimes (j (fuskg cut-n b))
      (let ((x (fuskg cut-l (+ (* 6 b) j))))
        (declare (type s32 x))
        (unless (fusk-cut-has r x)
          (when (= (fuskg cut-n r) k) (return-from merge 0))
          (setf (fuskg cut-l (+ (* 6 r) (fuskg cut-n r))) x (fuskg cut-n r) (+ (fuskg cut-n r) 1)))))
    1))

(defun fusk-cut-same (a b)
  "T when cuts A and B have the same leaves"
  (declare (type u32 a b))
  (and (= (fuskg cut-n a) (fuskg cut-n b))
       (let ((same t))
         (dotimes (i (fuskg cut-n a))
           (unless (fusk-cut-has b (fuskg cut-l (+ (* 6 a) i))) (setq same nil)))
         same)))

(defun fusk-cut-cone (root c slot)
  "the nodes from ROOT down to the leaves of cut C, in CONE from SLOT's place -> their number (at
   most +FUSK-CONE+), or -1 when they are more"
  (declare (type s32 root) (type u32 c slot))
  (let ((sp 0) (n 0) (st (* +fusk-cone-stack+ slot)) (out (* +fusk-cone+ slot)))
    (declare (type u32 sp n st out))
    (setf (fuskg cone-st st) root sp 1)
    (block cone
      (loop while (> sp 0)
            do (setq sp (1- sp))
               (let ((x (fuskg cone-st (+ st sp))) (seen nil))
                 (declare (type s32 x))
                 (when (fusk-cut-has c x) (setq seen t))
                 (unless seen
                   (dotimes (i n) (when (= (fuskg cone (+ out i)) x) (setq seen t))))
                 (unless seen
                   (when (= n +fusk-cone+) (return-from cone -1))
                   (setf (fuskg cone (+ out n)) x n (1+ n))
                   (dotimes (k 3)
                     (when (and (>= (fusk-arg x k) 0) (< sp +fusk-cone-stack+))
                       (setf (fuskg cone-st (+ st sp)) (fusk-arg x k) sp (1+ sp)))))))
      n)))

;; kernel: one item per J
(defun fusk-cut-item (j)
  "cut J of the node CUR (in ACC): CUT-OK 1 when its cone has two nodes or more"
  (declare (type u32 j))
  (setf (fuskg cut-ok j) (if (>= (fusk-cut-cone (fuskg cur) (+ +fusk-cut-acc+ j) j) 2) 1 0))
  0)

(defun fusk-cut-add (r nt)
  "cut R into TMP's NT cuts, when no cut there is the same and there is space -> the cuts in TMP"
  (declare (type u32 r nt))
  (let ((u 0))
    (declare (type u32 u))
    (loop while (and (< u nt) (not (fusk-cut-same (+ +fusk-cut-tmp+ u) r))) do (setq u (1+ u)))
    (if (and (= u nt) (< nt +fusk-maxcut+))
        (progn (fusk-cut-copy r (+ +fusk-cut-tmp+ nt)) (1+ nt))
        nt)))

(defun fusk-cuts (i)
  "the cuts of logic node I, from its operands' (in ACC and at I's place), and the best LUT of them"
  (declare (type s32 i))
  (let ((na 1) (ar (fusk-arity (fuskg op i))) (lutk (fuskg lutk)))
    (declare (type u32 na ar lutk))
    (setf (fuskg cut-n +fusk-cut-acc+) 0)
    (dotimes (k (min ar 3))
      (let ((a (fusk-arg i k)) (nt 0))
        (declare (type s32 a) (type u32 nt))
        (when (>= a 0)
          (setf (fuskg cut-n +fusk-cut-leaf+) 1 (fuskg cut-l (* 6 +fusk-cut-leaf+)) a)
          (if (and (fusk-inner-ok a) (fusk-logic-p a) (> (fuskg ncut a) 0))
              ;; the operand's cuts, and the operand itself as a leaf
              (let ((nb (+ (fuskg ncut a) 1)))
                (declare (type u32 nb))
                (fusk-cut-copy +fusk-cut-leaf+ +fusk-cut-sub+)
                (dotimes (y (fuskg ncut a)) (fusk-cut-copy (+ (* +fusk-maxcut+ a) y) (+ +fusk-cut-sub+ y 1)))
                (dotimes (x na)
                  (dotimes (y nb)
                    (when (= (fusk-cut-merge (+ +fusk-cut-acc+ x) (+ +fusk-cut-sub+ y) lutk +fusk-cut-r+) 1)
                      (setq nt (fusk-cut-add +fusk-cut-r+ nt))))))
              (dotimes (x na)
                (when (= (fusk-cut-merge (+ +fusk-cut-acc+ x) +fusk-cut-leaf+ lutk +fusk-cut-r+) 1)
                  (setq nt (fusk-cut-add +fusk-cut-r+ nt)))))
          (dotimes (u nt) (fusk-cut-copy (+ +fusk-cut-tmp+ u) (+ +fusk-cut-acc+ u)))
          (setq na nt))))
    (setf (fuskg ncut i) na)
    (dotimes (u na) (fusk-cut-copy (+ +fusk-cut-acc+ u) (+ (* +fusk-maxcut+ i) u)))
    (dotimes (j na) (fusk-cut-item j))
    (dotimes (j na)
      (when (= (fuskg cut-ok j) 1)
        (let ((c (fusk-cost (fuskg lutf) 0)) (cut (+ +fusk-cut-acc+ j)))
          (declare (type single-float c) (type u32 cut))
          (dotimes (l (fuskg cut-n cut))
            (let ((x (fuskg cut-l (+ (* 6 cut) l))))
              (declare (type s32 x))
              (when (fusk-inner-ok x) (setq c (+ c (fuskg best x))))))
          (when (< c (- (fuskg best i) 1.0e-6))
            (setf (fuskg best i) c (fuskg choice i) +fusk-lut+ (fuskg which i) (fuskg lutf))
            (fusk-cut-copy cut (+ +fusk-cut-best+ i))))))
    0))

;;; ---- the cover ----------------------------------------------------------------------------

(defun fusk-modifiers ()
  "source modifiers: each is free in its users when every user of the node is of its classes"
  (dotimes (q (fuskg nfl))
    (when (and (/= (fuskg users q) 0) (= (fuskg lut q) 0))
      (dotimes (i (fuskg n)) (setf (fuskg bad i) 0))
      (dotimes (j (fuskg n))
        (dotimes (k 3)
          (let ((a (fusk-arg j k)) (c (fuskg cls j)))
            (declare (type s32 a c))
            (when (and (>= a 0) (or (< c 0) (>= c 64) (= (logand (ash (fuskg users q) (- c)) 1) 0)))
              (setf (fuskg bad a) 1)))))
      (dotimes (i (fuskg n))
        (unless (or (/= (fuskg bad i) 0) (/= (fuskg pinned i) 0) (< (fuskg uses i) 1) (/= (fuskg isk i) 0))
          (fusk-match-start q)
          (when (fusk-match q (fuskg pat-root q) i i)
            (let ((c (fusk-cost q (fuskg f64 i))))
              (declare (type single-float c))
              (when (< c (fuskg own i))
                (setf (fuskg own i) c (fuskg fz i) q)
                (dotimes (l (fuskg ninter q))
                  (let ((x (fuskg inter (+ (* +fusk-inter+ q) l))))
                    (declare (type s32 x))
                    (setf (fuskg own x) 0.0 (fuskg fz x) q (fuskg by x) i))))))))))
  0)

(defun fusk-best (i)
  "the best cost of node I as a tree root: itself, a pattern fusion or a LUT"
  (declare (type s32 i))
  (let ((plain (fuskg own i)))
    (declare (type single-float plain))
    (dotimes (k 3)
      (let ((a (fusk-arg i k)))
        (declare (type s32 a))
        (when (and (>= a 0) (fusk-inner-ok a)) (setq plain (+ plain (fuskg best a))))))
    (setf (fuskg best i) plain (fuskg choice i) +fusk-plain+)
    (unless (or (/= (fuskg isk i) 0) (= (fuskg op i) +fusk-none+))
      (setf (fuskg cur) i)
      ;; pattern fusions rooted at I: each fusion's match, then the best in their order
      (dotimes (q (fuskg nfl)) (fusk-pat-item q))
      (dotimes (q (fuskg nfl))
        (when (= (fuskg pat-ok q) 1)
          (let ((c (fusk-cost q (fuskg f64 i))))
            (declare (type single-float c))
            (dotimes (l (fuskg pat-nb q)) (setq c (+ c (fuskg best (fuskg pat-b (+ (* +fusk-maxp+ q) l))))))
            (when (< c (- (fuskg best i) 1.0e-6))
              (setf (fuskg best i) c (fuskg choice i) +fusk-pat+ (fuskg which i) q)))))
      ;; k-feasible LUT cuts over bitwise logic
      (when (and (/= (fuskg lutk) 0) (fusk-logic-p i)) (fusk-cuts i))))
  0)

(defun fusk-push (x sp)
  (declare (type s32 x) (type u32 sp))
  (setf (fuskg stack sp) x)
  (1+ sp))

(defun fusk-take (i)
  "the cover of the tree at root I, from the choices: each node's cost, fusion and root -> 0"
  (declare (type s32 i))
  (let ((sp (fusk-push i 0)))
    (declare (type u32 sp))
    (loop while (> sp 0)
          do (setq sp (1- sp))
             (let ((x (fuskg stack sp)) (ch (fuskg choice (fuskg stack sp))))
               (declare (type s32 x) (type u32 ch))
               (cond ((= ch +fusk-plain+)
                      (setf (fuskg eff x) (fuskg own x))
                      (dotimes (k 3)
                        (let ((a (fusk-arg x k)))
                          (declare (type s32 a))
                          (when (and (>= a 0) (fusk-inner-ok a)) (setq sp (fusk-push a sp))))))
                     ((= ch +fusk-pat+)
                      (let ((q (fuskg which x)))
                        (declare (type s32 q))
                        (fusk-match-start q)
                        (fusk-match q (fuskg pat-root q) x x)
                        (setf (fuskg eff x) (fusk-cost q (fuskg f64 x)) (fuskg fz x) q)
                        (dotimes (l (fuskg ninter q))
                          (let ((y (fuskg inter (+ (* +fusk-inter+ q) l))))
                            (declare (type s32 y))
                            (setf (fuskg eff y) 0.0 (fuskg by y) x (fuskg fz y) q)))
                        (dotimes (l (max 0 (fuskg np q)))
                          (let ((b (fuskg bind (+ (* +fusk-maxp+ q) l))))
                            (declare (type s32 b))
                            (when (and (>= b 0) (fusk-bind-first q l) (fusk-inner-ok b))
                              (setq sp (fusk-push b sp)))))))
                     (t
                      (let* ((q (fuskg which x)) (cut (+ +fusk-cut-best+ x)) (nc (fusk-cut-cone x cut 0)))
                        (declare (type s32 q nc) (type u32 cut))
                        (setf (fuskg eff x) (fusk-cost q 0) (fuskg fz x) q)
                        (loop for l from 1 below nc
                              do (let ((y (fuskg cone l)))
                                   (declare (type s32 y))
                                   (setf (fuskg eff y) 0.0 (fuskg by y) x (fuskg fz y) q)))
                        (dotimes (l (fuskg cut-n cut))
                          (let ((y (fuskg cut-l (+ (* 6 cut) l))))
                            (declare (type s32 y))
                            (when (fusk-inner-ok y) (setq sp (fusk-push y sp)))))))))))
  0)

(defun fusk-cover ()
  "the cover of the graph by the fusions -> its total cost (tools/ctil/src/fuse.c's ctil_fg_cover)"
  (let ((total 0.0))
    (declare (type single-float total))
    (dotimes (i (fuskg n))
      (setf (fuskg own0 i) (fuskg own i) (fuskg fz i) -1 (fuskg by i) -1 (fuskg eff i) 0.0
            (fuskg ncut i) 0 (fuskg which i) 0 (fuskg cut-n (+ +fusk-cut-best+ i)) 0))
    ;; the LUT of the most inputs, the first of them
    (setf (fuskg lutk) 0 (fuskg lutf) -1)
    (dotimes (q (fuskg nfl))
      (when (and (/= (fuskg lut q) 0) (> (fuskg lut q) (fuskg lutk)) (<= (fuskg lut q) 6))
        (setf (fuskg lutk) (fuskg lut q) (fuskg lutf) q)))
    (fusk-modifiers)
    (dotimes (i (fuskg n)) (fusk-best i))
    ;; the cover from the tree roots: the shared and the pinned nodes
    (dotimes (i (fuskg n))
      (unless (fusk-inner-ok i)
        (setq total (+ total (fuskg best i)))
        (fusk-take i)))
    total))

;;; ---- registers and the critical path ------------------------------------------------------

(defun fusk-owner (i)
  (declare (type s32 i))
  (if (>= (fuskg by i) 0) (fuskg by i) i))

(defun fusk-class (i)
  "1 for a general register, 2 for a float register"
  (declare (type s32 i))
  (if (/= (fuskg fp i) 0) 2 1))

(defun fusk-kids (i)
  "the values root I reads: the owners of the operands of the nodes it covers, in KIDS -> their number"
  (declare (type s32 i))
  (let ((nk 0))
    (declare (type u32 nk))
    (loop for j from 0 to i
          do (unless (or (/= (fusk-owner j) i) (/= (fuskg isk j) 0) (= (fuskg op j) +fusk-var+))
               (dotimes (k 3)
                 (let ((a (fusk-arg j k)))
                   (declare (type s32 a))
                   (when (and (>= a 0) (< a j))
                     (let ((oa (fusk-owner a)))
                       (declare (type s32 oa))
                       (when (and (< oa i) (= (fuskg isk oa) 0))
                         (let ((m 0))
                           (declare (type u32 m))
                           (loop while (and (< m nk) (/= (fuskg kids m) oa)) do (setq m (1+ m)))
                           (when (= m nk) (setf (fuskg kids nk) oa nk (1+ nk)))))))))))
    nk))

(defun fusk-need (i nk c)
  "the registers of class C that root I needs, its NK operands in the best order (Sethi-Ullman)"
  (declare (type s32 i) (type u32 nk c))
  (let ((need 0) (held 0))
    (declare (type s32 need held))
    (dotimes (j nk)
      (let ((kid (fuskg kids j)))
        (declare (type s32 kid))
        (setf (fuskg hold j) (if (= (fusk-class kid) c) 1 0)
              (fuskg cn j) (if (/= (fuskg seen kid) 0) (fuskg hold j) (fuskg need (+ (* 3 kid) c))))))
    ;; the operand that needs more past what it holds first: an insertion sort, which keeps the order
    ;; of equals
    (loop for a from 1 below nk
          do (let ((b a))
               (declare (type s32 b))
               (loop while (and (> b 0) (> (- (fuskg cn b) (fuskg hold b)) (- (fuskg cn (1- b)) (fuskg hold (1- b)))))
                     do (let ((tc (fuskg cn b)) (th (fuskg hold b)))
                          (declare (type s32 tc th))
                          (setf (fuskg cn b) (fuskg cn (1- b)) (fuskg cn (1- b)) tc
                                (fuskg hold b) (fuskg hold (1- b)) (fuskg hold (1- b)) th)
                          (setq b (1- b))))))
    (dotimes (j nk)
      (when (> (+ held (fuskg cn j)) need) (setq need (+ held (fuskg cn j))))
      (setq held (+ held (fuskg hold j))))
    (when (and (= (fusk-class i) c) (< need 1)) (setq need 1))
    (setf (fuskg need (+ (* 3 i) c)) need)
    need))

(defun fusk-live ()
  "the registers of each class that the covered graph needs at once, in LIVE1 and LIVE2
   (tools/ctil/src/fuse.c's ctil_fg_cover_live)"
  (setf (fuskg live1) 0 (fuskg live2) 0)
  (dotimes (i (fuskg n))
    (setf (fuskg seen i) 0 (fuskg need (* 3 i)) 0 (fuskg need (+ (* 3 i) 1)) 0 (fuskg need (+ (* 3 i) 2)) 0))
  (dotimes (i (fuskg n))
    (unless (or (>= (fuskg by i) 0) (/= (fuskg isk i) 0))
      (let ((nk (fusk-kids i)))
        (declare (type u32 nk))
        (let ((n1 (fusk-need i nk 1)) (n2 (fusk-need i nk 2)))
          (declare (type u32 n1 n2))
          (when (> n1 (fuskg live1)) (setf (fuskg live1) n1))
          (when (> n2 (fuskg live2)) (setf (fuskg live2) n2)))
        (dotimes (j nk) (setf (fuskg seen (fuskg kids j)) 1)))))
  0)

(defun fusk-path (with-fusions)
  "the latency of the critical path of the covered graph: a fusion's (WITH-FUSIONS 1), else the
   node's NLAT (HAS-NLAT 1) or its own cost (tools/ctil/src/fuse.c's ctil_fg_cover_path)"
  (declare (type u32 with-fusions))
  (let ((path 0.0))
    (declare (type single-float path))
    (dotimes (i (fuskg n))
      (let ((in 0.0) (lat 0.0) (node (and (= (fuskg isk i) 0) (/= (fuskg op i) +fusk-var+))))
        (declare (type single-float in lat))
        (when node
          (dotimes (k 3)
            (let ((a (fusk-arg i k)))
              (declare (type s32 a))
              (when (and (>= a 0) (< a i) (> (fuskg at a) in)) (setq in (fuskg at a))))))
        (when (and node (< (fuskg by i) 0))
          (setq lat (cond ((and (>= (fuskg fz i) 0) (= with-fusions 1))
                           (let ((q (fuskg fz i)))
                             (declare (type s32 q))
                             (cond ((/= (fuskg users q) 0) 0.0)
                                   ((>= (fuskg latency q) 0.0) (fuskg latency q))
                                   (t (fusk-cost q (fuskg f64 i))))))
                          ((and (= (fuskg has-nlat) 1) (>= (fuskg nlat i) 0.0)) (fuskg nlat i))
                          (t (fuskg own0 i)))))
        (setf (fuskg at i) (+ in lat))
        (when (> (fuskg at i) path) (setq path (fuskg at i)))))
    path))

;;; ---- the entries: what fuse.lisp calls ----------------------------------------------------

(defmacro fuse-entry (name c-name lambda-list &body body)
  "an entry of the cover, for fuse.lisp: ctil lowers it into itself, as fusc_C-NAME (core's
   DEFINE-ENGINE-ENTRY), and runs that C in its place"
  `(define-engine-entry fusecore ,name ,c-name ,lambda-list ,@body))

(fuse-entry fusg-start "start" (n)
  "an empty graph of N nodes and no fusions -> 1, or 0 when N is past +FUSK-NODES+"
  (declare (type u32 n))
  (setf (fuskg failed) 0 (fuskg n) 0 (fuskg nfl) 0 (fuskg npat) 0 (fuskg has-ranged) 0 (fuskg has-dem) 0
        (fuskg has-nlat) 0 (fuskg total) 0.0 (fuskg live1) 0 (fuskg live2) 0 (fuskg spills) 0)
  (if (> n +fusk-nodes+)
      (fusk-fail +fusk-full-nodes+)
      (progn
        (setf (fuskg n) n)
        (dotimes (i n)
          (setf (fuskg op i) 0 (fuskg isk i) 0 (fuskg fp i) 0 (fuskg f64 i) 0 (fuskg uns i) 0
                (fuskg isbool i) 0 (fuskg nocontract i) 0 (fuskg pinned i) 0 (fuskg islane i) 0
                (fuskg ranged i) 0 (fuskg kv i) 0 (fuskg kr i) 0d0
                (fuskg arg (* 3 i)) -1 (fuskg arg (+ (* 3 i) 1)) -1 (fuskg arg (+ (* 3 i) 2)) -1
                (fuskg uses i) 0 (fuskg cls i) -1 (fuskg lo i) 0 (fuskg hi i) 0 (fuskg dem i) 0
                (fuskg own i) 0.0 (fuskg own0 i) 0.0 (fuskg eff i) 0.0 (fuskg fz i) -1 (fuskg by i) -1
                (fuskg nlat i) 0.0))
        1)))

(fuse-entry fusg-node "node" (i op a0 a1 a2 kv cls pinned)
  "node I: operation OP of operands A0 A1 A2 (-1: none), constant KV, class CLS, PINNED 1 when its
   value must stay; each operand before I gets a use"
  (declare (type u32 i op pinned) (type s32 a0 a1 a2 cls) (type s64 kv))
  (setf (fuskg op i) op (fuskg isk i) (if (= op +fusk-const+) 1 0)
        (fuskg arg (* 3 i)) a0 (fuskg arg (+ (* 3 i) 1)) a1 (fuskg arg (+ (* 3 i) 2)) a2
        (fuskg kv i) kv (fuskg cls i) cls (fuskg pinned i) pinned)
  (when (and (>= a0 0) (< a0 i)) (setf (fuskg uses a0) (+ (fuskg uses a0) 1)))
  (when (and (>= a1 0) (< a1 i)) (setf (fuskg uses a1) (+ (fuskg uses a1) 1)))
  (when (and (>= a2 0) (< a2 i)) (setf (fuskg uses a2) (+ (fuskg uses a2) 1)))
  1)

(fuse-entry fusg-own "own" (i bits)
  "node I's own cost: the single float of BITS"
  (declare (type u32 i bits))
  (setf (fuskg own i) (fusk-float bits))
  1)

(fuse-entry fusg-flags "flags" (i fp dbl uns isbool nocontract islane)
  "node I is a float (FP), a double (DBL), unsigned (UNS), a truth value (ISBOOL), not to contract
   (NOCONTRACT), a lane (ISLANE): each 0 or 1"
  (declare (type u32 i fp dbl uns isbool nocontract islane))
  (setf (fuskg fp i) fp (fuskg f64 i) dbl (fuskg uns i) uns (fuskg isbool i) isbool
        (fuskg nocontract i) nocontract (fuskg islane i) islane)
  1)

(fuse-entry fusg-real "real" (i bits)
  "node I, a float constant: the double of BITS"
  (declare (type u32 i) (type u64 bits))
  (setf (fuskg kr i) (fusk-double bits))
  1)

(fuse-entry fusg-range "range" (i lo hi)
  "node I's value is in LO .. HI (the graph then has ranges: a node without one has none)"
  (declare (type u32 i) (type s64 lo hi))
  (setf (fuskg has-ranged) 1 (fuskg ranged i) 1 (fuskg lo i) lo (fuskg hi i) hi)
  1)

(fuse-entry fusg-demand "demand" (i dem)
  "the bits DEM of node I's value are demanded (the graph then has demanded bits)"
  (declare (type u32 i) (type u64 dem))
  (setf (fuskg has-dem) 1 (fuskg dem i) dem)
  1)

(fuse-entry fusg-latency "latency" (i bits)
  "node I's latency on the critical path when it is not fused, the single float of BITS (below 0:
   its own cost)"
  (declare (type u32 i bits))
  (setf (fuskg has-nlat) 1 (fuskg nlat i) (fusk-float bits))
  1)

(fuse-entry fusg-pattern "pattern" (op a0 a1 a2 ki)
  "the next pattern node: operation OP of pattern nodes A0 A1 A2 (a VAR: A0 is the operand slot),
   constant KI -> its number, or 0 when +FUSK-PATS+ is full"
  (declare (type u32 op) (type s32 a0 a1 a2) (type s64 ki))
  (let ((p (fuskg npat)))
    (declare (type u32 p))
    (if (>= p +fusk-pats+)
        (fusk-fail +fusk-full-pats+)
        (progn
          (setf (fuskg pop p) op (fuskg pfp p) 0 (fuskg pisbool p) 0 (fuskg pa (* 3 p)) a0
                (fuskg pa (+ (* 3 p) 1)) a1 (fuskg pa (+ (* 3 p) 2)) a2 (fuskg pki p) ki (fuskg pkr p) 0d0
                (fuskg npat) (1+ p))
          p))))

(fuse-entry fusg-pattern-float "pattern_float" (p fp isbool bits)
  "pattern node P is of floats (FP 1) or truth values (ISBOOL 1); a float constant's double is BITS"
  (declare (type u32 p fp isbool) (type u64 bits))
  (setf (fuskg pfp p) fp (fuskg pisbool p) isbool (fuskg pkr p) (fusk-double bits))
  1)

(fuse-entry fusg-fusion "fusion" (lut price np pat-root users makers)
  "the next fusion: a LUT of LUT inputs (0: a pattern fusion, its root PAT-ROOT), of price PRICE (single
   float bits), of NP operands, a source modifier of the classes USERS, a result modifier of the
   classes MAKERS -> its number, or 0 when +FUSK-FUSIONS+ is full"
  (declare (type s32 lut np) (type u32 price pat-root) (type u64 users makers))
  (let ((q (fuskg nfl)))
    (declare (type u32 q))
    (if (>= q +fusk-fusions+)
        (fusk-fail +fusk-full-fusions+)
        (progn
          (setf (fuskg lut q) lut (fuskg price q) (fusk-float price) (fuskg np q) np (fuskg pat-root q) pat-root
                (fuskg users q) users (fuskg makers q) makers (fuskg price64 q) 0.0 (fuskg latency q) -1.0
                (fuskg contract q) 0 (fuskg nfl) (1+ q))
          (dotimes (k +fusk-maxp+)
            (setf (fuskg pkind (+ (* +fusk-maxp+ q) k)) 0 (fuskg pbits (+ (* +fusk-maxp+ q) k)) 0
                  (fuskg psgn (+ (* +fusk-maxp+ q) k)) 0))
          q))))

(fuse-entry fusg-operand "operand" (q k kind bits sgn)
  "operand K of fusion Q: of kind KIND (+FUSK-P-...+), of BITS bits (0: any), signed when SGN is 1"
  (declare (type u32 q k kind bits sgn))
  (setf (fuskg pkind (+ (* +fusk-maxp+ q) k)) kind (fuskg pbits (+ (* +fusk-maxp+ q) k)) bits
        (fuskg psgn (+ (* +fusk-maxp+ q) k)) sgn)
  1)

(fuse-entry fusg-fusion-more "fusion_more" (q price64 latency contract)
  "fusion Q's price for doubles (PRICE64, single float bits; 0 or less: its price), its latency
   (LATENCY, below 0: its price), and CONTRACT 1 when it contracts operations that can be told not to"
  (declare (type u32 q price64 latency contract))
  (setf (fuskg price64 q) (fusk-float price64) (fuskg latency q) (fusk-float latency) (fuskg contract q) contract)
  1)

(fuse-entry fusg-cover "cover" (spill nreg1 nreg2)
  "the cover, then the registers live at once and the price of register pressure: SPILL (single
   float bits) for each value past NREG1 general or NREG2 float registers (0: no limit) -> the total
   cost's bits (tools/ctil/src/fuse.c's ctil_fg_cover_regs); 0 when it failed (FUSG-FAILED)"
  (declare (type u32 spill nreg1 nreg2))
  (if (/= (fuskg failed) 0)
      0
      (let ((total (fusk-cover)) (s 0) (sp (fusk-float spill)))
        (declare (type single-float total sp) (type u32 s))
        (fusk-live)
        (when (and (> nreg1 0) (> (fuskg live1) nreg1)) (setq s (+ s (- (fuskg live1) nreg1))))
        (when (and (> nreg2 0) (> (fuskg live2) nreg2)) (setq s (+ s (- (fuskg live2) nreg2))))
        (setf (fuskg spills) s
              (fuskg total) (+ total (* (if (> sp 0.0) sp 0.0) (float s 1.0))))
        (fusk-bits (fuskg total)))))

(fuse-entry fusg-eff "eff" (i) "node I's cost in the cover, as single float bits"
  (declare (type u32 i)) (fusk-bits (fuskg eff i)))
(fuse-entry fusg-fz "fz" (i) "the fusion that covers node I, or -1" (declare (type u32 i)) (fuskg fz i))
(fuse-entry fusg-by "by" (i) "the root that absorbed node I, or -1" (declare (type u32 i)) (fuskg by i))
(fuse-entry fusg-live "live" (c) "the registers of class C (1 general, 2 float) live at once"
  (declare (type u32 c)) (if (= c 1) (fuskg live1) (if (= c 2) (fuskg live2) 0)))
(fuse-entry fusg-spills "spills" () "the values past the registers" (fuskg spills))

(fuse-entry fusg-path "path" (with-fusions)
  "the critical path of the covered graph, as single float bits: the latency of a fusion (WITH-FUSIONS
   1), else of the node (FUSG-LATENCY) or its own cost"
  (declare (type u32 with-fusions))
  (fusk-bits (fusk-path with-fusions)))

(fuse-entry fusg-failed "failed" ()
  "0, or why there is no cover (+FUSK-FULL-...+) until the next FUSG-START"
  (fuskg failed))

;; the evaluator runs ctil's C of the entries above from here on, when ctil was built from this file
#+ctil (%engine 'fusecore)
