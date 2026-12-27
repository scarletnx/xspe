;;;; dag.lisp - an expression's shared forms as temporaries, so that a cover plans each one once.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A guest's expression is a DAG: a value read twice is one form (symexec, LET-INLINE, HASH-CONS). A
;;;; series of operations (the VU's EFU, src/isa/vu/micro.lisp) reads each step's value many times, so the
;;;; expression read as a tree is exponential in the number of steps. A cover that reads it as a tree (each
;;;; choice's branch under its own facts and memo) then covers each shared form once per path to it.
;;;;
;;;; DAG-COVER covers such an expression by its shared forms instead [CSE as in RVSDG20, hash-consed as in
;;;; EGG21]: each form read two or more times that the caller takes as a temporary (KEEP-P) is written as a
;;;; leaf, its NAME (a register value: the host reads it as it reads any other), the expression is covered
;;;; with those leaves, and each leaf of the plan is then the temporary's own plan at the kind the plan
;;;; reads it at, covered once for each kind. The plan is the whole instruction again: a later pass
;;;; (isel's WRITES-SSA) computes a subplan read twice once, and the prover and the samples check the
;;;; whole plan against the guest's semantics, as they check any other.
;;;;
;;;; A plan here is isel's (src/isel/tile.lisp): (:leaf x), (:call f), (:static test a b), or
;;;; (:op form kind (operand-kind ...) operand ...).

(in-package :core)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun dag-tree-size (x &optional (limit most-positive-fixnum))
    "the number of forms of X read as a tree (a form read twice counted twice), at most LIMIT"
    (let ((memo (make-hash-table :test 'eq)))
      (labels ((size (y)
                 (cond ((atom y) 0)
                       ((eq (car y) 'quote) 1)
                       ((gethash y memo))
                       (t (setf (gethash y memo)
                                (min limit (1+ (loop for z in (cdr y) sum (size z)))))))))
        (size x))))

  (defun dag-larger-p (x limit)
    "has X, read as a tree, more than LIMIT forms?"
    (> (dag-tree-size x (1+ limit)) limit))

  (defun same-dag-p (a b)
    "are A and B equal? EQUAL, each list of them looked at once however often it is read"
    (let ((walk (equal-lists-walk)))
      (= (car (funcall walk a)) (car (funcall walk b)))))

  (defun dag-hoist (x keep-p name)
    "-> X with each form read two or more times in it that KEEP-P takes written as (NAME form k), k its
     number, and the bindings ((leaf . form) ...) of those forms, each written so too, an inner form
     before the forms that read it"
    (let ((refs (make-hash-table :test 'eq)) (order nil) (k 0))
      (labels ((count-refs (y)
                 (unless (or (atom y) (eq (car y) 'quote))
                   (when (= (incf (gethash y refs 0)) 1)
                     (mapc #'count-refs (cdr y))
                     (push y order)))))
        (count-refs x))
      (let ((leaves (make-hash-table :test 'eq)) (memo (make-hash-table :test 'eq)) (bindings nil))
        (dolist (y (reverse order))
          (when (and (not (eq y x)) (>= (gethash y refs) 2) (funcall keep-p y))
            (setf (gethash y leaves) (funcall name y (incf k)))))
        (labels ((rep (y top)
                   (cond ((or (atom y) (eq (car y) 'quote)) y)
                         ((and (not top) (gethash y leaves)))
                         ((gethash y memo))
                         (t (setf (gethash y memo)
                                  (let ((ops (mapcar (lambda (z) (rep z nil)) (cdr y))))
                                    (if (every #'eq ops (cdr y)) y (cons (car y) ops))))))))
          (dolist (y (reverse order))
            (let ((leaf (gethash y leaves)))
              (when leaf (push (cons leaf (rep y t)) bindings))))
          (values (rep x t) (nreverse bindings))))))

  (defun dag-plan-fill (plan kind fill)
    "PLAN, read at KIND, with each (:leaf x) whose plan at the kind it is read at FILL gives that plan; nil
     when FILL gives :fail for one. A part of PLAN met again at the same kind is filled once, so that a
     plan the cover gave as a DAG stays one"
    (let ((memo (make-hash-table :test 'eq)))
      (catch 'dag-fail
        (labels ((walk (p k)
                   (if (or (null p) (eq (car p) :call))
                       p
                       (let ((hit (assoc k (gethash p memo))))
                         (if hit
                             (cdr hit)
                             (let ((r (walk-1 p k)))
                               (push (cons k r) (gethash p memo))
                               r)))))
                 (walk-1 (p k)
                   (cond ((eq (car p) :leaf)
                          (let ((q (funcall fill (second p) k)))
                            (cond ((eq q :fail) (throw 'dag-fail nil)) (q q) (t p))))
                         ((eq (car p) :static) (list :static (second p) (walk (third p) k) (walk (fourth p) k)))
                         (t (list* (first p) (second p) (third p) (fourth p)
                                   (loop for c in (cddddr p) for i from 0
                                         collect (walk c (or (and (listp (fourth p)) (nth i (fourth p))) k))))))))
          (walk plan kind)))))

  (defun plan-tile-ops (plan)
    "the :op of each host tile in PLAN, a cover's plan or the (:writes (target . plan) ...) of several results"
    (let ((ops nil))
      (labels ((walk (p)
                 ;; a write (target . plan) is a list whose tail is the plan: each tail is read
                 (loop for x on p while (consp x)
                       do (when (and (eq (car x) :op) (consp (cdr x))) (pushnew (second x) ops :test #'equal))
                          (when (consp (car x)) (walk (car x))))))
        (walk plan)
        (nreverse ops))))

  (defun plans-ops-once (plans operands)
    "the operation of each step of PLANS, once, where it comes last in their post order (both branches of a static choice);
     OPERANDS: a step's plans, in order. Walked from the end, each shared piece once: only its last place counts, and a plan
     is a graph that as a tree may be a million times its size"
    (let ((seen (make-hash-table :test 'eq)) (known (make-hash-table :test 'equal)) (out nil))
      (labels ((walk (p)
                 (unless (or (null p) (member (car p) '(:leaf :call)) (gethash p seen))
                   (setf (gethash p seen) t)
                   (cond ((eq (car p) :static) (walk (fourth p)) (walk (third p)))
                         (t (unless (gethash (second p) known) (setf (gethash (second p) known) t) (push (second p) out))
                            (mapc #'walk (reverse (funcall operands p))))))))
        (mapc #'walk (reverse plans))
        out)))

  (defun dag-mentions-p (x forms)
    "does X hold a form that FORMS (an EQUAL hash table) holds?"
    (let ((seen (make-hash-table :test 'eq)))
      (labels ((walk (y)
                 (cond ((nth-value 1 (gethash y forms)) t)
                       ((or (atom y) (gethash y seen)) nil)
                       (t (setf (gethash y seen) t) (some #'walk y)))))
        (walk x))))

  (defun dag-cover (x kind cover keep-p name &optional (limit 50000))
    "-> X's plan at KIND as COVER (x kind -> cost, plan) gives it, with each shared form KEEP-P takes a
     temporary (DAG-HOIST, DAG-PLAN-FILL) when X read as a tree has more than LIMIT forms; nil, nil when a
     temporary has no plan at a kind it is read at, or a leaf of a plan holds one. The cost is the parts'
     sum. A third value :tree when X is smaller, or has no such form: the caller covers it as it is"
    (if (not (dag-larger-p x limit))
        (values nil nil :tree)
      (multiple-value-bind (top bindings) (dag-hoist x keep-p name)
        (if (null bindings)
            (values nil nil :tree)
            (dag-cover-steps top bindings kind cover)))))

  (defun dag-replace (fn x)
    "X with the first form that FN takes, (FN form) -> (NEW . MORE), written NEW wherever X holds it, and MORE;
     nil when FN takes none. FN is asked once for each shared form, and a form met again is written once: X's
     sharing stays (SUBST would write it as a tree)"
    (let ((seen (make-hash-table :test 'eq)) (taken nil) (written (make-hash-table :test 'eq)))
      (labels ((walk (y)
                 (cond ((or (atom y) (eq (car y) 'quote) (gethash y seen)) nil)
                       ((setq taken (funcall fn y)) y)
                       (t (setf (gethash y seen) t) (some #'walk (cdr y)))))
               (put (z old)
                 (cond ((atom z) z)
                       ((gethash z written))
                       (t (setf (gethash z written)
                                (if (equal z old)
                                    (car taken)
                                    (let ((a (put (car z) old)) (d (put (cdr z) old)))
                                      (if (and (eq a (car z)) (eq d (cdr z))) z (cons a d)))))))))
        (let ((y (walk x)))
          (and y (values (put x y) (cdr taken)))))))

  (defun dag-cover-steps (top bindings kind cover)
    "-> cost and plan at KIND of TOP, a form over the temporaries of BINDINGS ((leaf . form) ...), each covered
     once for each kind it is read at (DAG-COVER); nil, nil when one has no plan there"
    (let ((plans (make-hash-table :test 'equal)) (total 0) (names (make-hash-table :test 'equal)))
      (dolist (b bindings) (setf (gethash (car b) names) b))
      (labels ((fill (leaf k)
                 (let ((b (gethash leaf names)))
                   (cond ((null b) (if (dag-mentions-p leaf names) :fail nil))
                         (t (let ((key (cons leaf k)))
                              (multiple-value-bind (hit found) (gethash key plans)
                                (if found hit
                                    (setf (gethash key plans)
                                          (multiple-value-bind (c p) (funcall cover (cdr b) k)
                                            (if (null c) :fail
                                                (progn (incf total c)
                                                       (or (dag-plan-fill p k #'fill) :fail)))))))))))))
        (multiple-value-bind (c p) (funcall cover top kind)
          (let ((whole (and c (dag-plan-fill p kind #'fill))))
            (if whole (values (+ c total) whole) (values nil nil))))))))

;;; ---- a form rewritten as the DAG it is ------------------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun dag-walk (fn tree)
    "TREE with each part FN gives a value for (a second value true) as that value, the rest kept:
     each cons whose parts change nothing is TREE's own, and a cons met again is not walked again"
    (let ((memo nil) (n 0))
      (labels ((walk (x)
                 (multiple-value-bind (v hit) (funcall fn x)
                   (cond (hit v)
                         ((atom x) x)
                         ((and memo (nth-value 1 (gethash x memo))) (gethash x memo))
                         (t (let* ((a (walk (car x))) (d (walk (cdr x)))
                                   (r (if (and (eq a (car x)) (eq d (cdr x))) x (cons a d))))
                              ;; the table for a form past a few dozen conses: a small one is walked alone
                              (when (and (null memo) (> (setq n (1+ n)) 64))
                                (setq memo (make-hash-table :test 'eq)))
                              (when memo (setf (gethash x memo) r))
                              r))))))
        (walk tree))))

  (defun dag-rewrite (fn form &optional (memo (make-hash-table :test 'eq)))
    "FORM with each subform (head . operands) rewritten: (FN x walk) gives its value and true, or nil and
     nil for x with its operands walked (WALK, the walk itself, for FN's own operands); atoms and quoted
     forms are kept. A form whose operands change nothing is FORM's own, and a form met again is not
     walked again: a DAG stays one"
    (labels ((walk (x)
               (if (or (atom x) (eq (car x) 'quote))
                   x
                   (multiple-value-bind (hit found) (gethash x memo)
                     (if found
                         hit
                         (setf (gethash x memo)
                               (multiple-value-bind (v done) (funcall fn x #'walk)
                                 (if done
                                     v
                                     (let ((ops (mapcar #'walk (cdr x))))
                                       (if (every #'eq ops (cdr x)) x (cons (car x) ops)))))))))))
      (walk form)))

  (defun dag-subst (new old tree &key (test #'eql))
    "SUBST's answer, sharing (DAG-WALK)"
    (dag-walk (lambda (x) (if (funcall test old x) (values new t) (values nil nil))) tree))

  (defun dag-sublis (alist tree &key (test #'eql))
    "SUBLIS's answer, sharing (DAG-WALK)"
    (dag-walk (lambda (x) (let ((p (assoc x alist :test test))) (if p (values (cdr p) t) (values nil nil)))) tree))

  (defun make-vec (n &optional (init 0))
    "fresh general vector of length N filled with INIT"
    #+ctil (%make-vector n init)
    #-ctil (make-array n :initial-element init))

  (defmacro vec-build ((i n) &body body)
    "fresh vector of (max N 1) elements, element I set to BODY for I in 0..N-1"
    (let ((nv (gensym "N")) (vv (gensym "V")))
      `(let* ((,nv ,n) (,vv (make-vec (if (> ,nv 1) ,nv 1) 0)))
         (dotimes (,i ,nv ,vv) (setf (svref ,vv ,i) (progn ,@body))))))

  (defun dag-some (fn tree)
    "true when FN holds for some non-quoted cons in DAG TREE, visiting each shared cons once"
    (let ((seen nil) (n 0))
      (labels ((walk (y)
                 (cond ((or (atom y) (eq (car y) 'quote)) nil)
                       ((and seen (gethash y seen)) nil)
                       ((funcall fn y) t)
                       (t (when (and (null seen) (> (setq n (1+ n)) 64))
                            (setq seen (make-hash-table :test 'eq)))
                          (when seen (setf (gethash y seen) t))
                          (or (walk (car y)) (walk (cdr y)))))))
        (walk tree))))

  (defun dag-field-value-in (x f k simp-fn)
    "X with symbol F replaced by K, simplifying modified (:rf file idx ...) indices with SIMP-FN,
     preserving DAG sharing"
    (let ((memo nil) (n 0))
      (labels ((walk (y)
                 (cond ((eq y f) k)
                       ((atom y) y)
                       ((eq (car y) 'quote) y)
                       ((and memo (nth-value 1 (gethash y memo))) (gethash y memo))
                       (t (let ((r (if (and (eq (car y) :rf) (consp (cdr y)) (consp (cddr y)))
                                       (let ((i (walk (third y))))
                                         (if (eq i (third y))
                                             y
                                             (list* :rf (second y) (if (consp i) (funcall simp-fn i) i) (cdddr y))))
                                       (let ((a (walk (car y))) (d (walk (cdr y))))
                                         (if (and (eq a (car y)) (eq d (cdr y))) y (cons a d))))))
                            (when (and (null memo) (> (setq n (1+ n)) 64))
                              (setq memo (make-hash-table :test 'eq)))
                            (when memo (setf (gethash y memo) r))
                            r)))))
        (walk x))))

  (defun memo-blast-get (table obj env fex host path need)
    "Look up (ENV FEX HOST PATH-or-:any NEED) under EQ key OBJ in TABLE -> (values val found path-dep)."
    (dolist (e (gethash obj table) (values nil nil nil))
      (when (and (eq (first e) env) (eq (second e) fex) (eq (third e) host)
                 (eql (fifth e) need)
                 (let ((p (fourth e))) (or (eq p :any) (eql p path))))
        (return (values (nthcdr 5 e) t (not (eq (fourth e) :any)))))))

  (defconstant +memo-blast-entries+ 8 "the most entries that one key object keeps in a WITH-MEMO-BLAST table: the last ones")
  (defconstant +memo-blast-objects+ 32768 "the most key objects of a WITH-MEMO-BLAST table: one more empties it")

  (defun memo-blast-put (table obj env fex host path need val)
    "Store VAL under EQ key OBJ and (ENV FEX HOST PATH NEED) in TABLE -> VAL. A proof that splits into many paths blasts
     its forms once for each: only the last +MEMO-BLAST-ENTRIES+ of a form are kept, so that neither the vectors held nor
     the entries that a look-up reads grow with the paths."
    (let ((old (gethash obj table)))
      (when (and (null old) (>= (hash-table-count table) +memo-blast-objects+)) (clrhash table))
      (setf (gethash obj table)
            (cons (list* env fex host path need val)
                  (if (nthcdr (- +memo-blast-entries+ 1) old) (subseq old 0 (- +memo-blast-entries+ 1)) old))))
    val)

  (defmacro with-memo-blast ((cond-form table obj env fex host path need undef-var path-reads-var) &body body)
    "Memoise BODY by EQ key OBJ and (ENV FEX HOST PATH-or-:any NEED) when COND-FORM holds and UNDEF-VAR is unchanged.
     Stores PATH as :any when PATH-READS-VAR did not change during BODY (path-independent).
     A hit on a path-dependent entry raises PATH-READS-VAR so enclosing forms stay path-dependent too."
    (let ((c (gensym "C")) (h (gensym "H")) (f (gensym "F")) (pd (gensym "PD"))
          (u0 (gensym "U")) (p0 (gensym "P")) (r (gensym "R")))
      `(let ((,c ,cond-form))
         (multiple-value-bind (,h ,f ,pd) (and ,c (memo-blast-get ,table ,obj ,env ,fex ,host ,path ,need))
           (if ,f
               (progn (when ,pd (incf ,path-reads-var)) ,h)
               (let ((,u0 ,undef-var) (,p0 ,path-reads-var) (,r (progn ,@body)))
                 (if (and ,c (= ,u0 ,undef-var))
                     (memo-blast-put ,table ,obj ,env ,fex ,host (if (= ,p0 ,path-reads-var) :any ,path) ,need ,r)
                     ,r)))))))

  (defun dag-subst-raw (x raw-env &optional (limit 4096))
    "Substitute LET/LET*-bound symbols in DAG X using RAW-ENV, aborting via (throw 'dag-subst-abort :abort) past LIMIT
     steps, and at a LAMBDA one of whose parameters ENV binds or a value of ENV holds: there the text would change its meaning."
    (let ((steps 0))
      (labels ((clash-p (params env)
                 (some (lambda (v) (or (assoc v env) (some (lambda (b) (mentions-form-p (cdr b) v)) env))) params))
               (walk (y env memo)
                 (when (> (incf steps) limit) (throw 'dag-subst-abort :abort))
                 (cond
                   ((symbolp y) (let ((hit (assoc y env))) (if hit (cdr hit) y)))
                   ((atom y) y)
                   ((member (car y) '(quote byte)) y)
                   ((and memo (nth-value 1 (gethash y memo))) (gethash y memo))
                   ((and env (eq (car y) 'lambda) (consp (cdr y)) (listp (second y)) (clash-p (second y) env))
                    (throw 'dag-subst-abort :abort))
                   ((member (car y) '(let let*))
                    (let ((cur env))
                      (dolist (b (second y))
                        (let* ((var (if (consp b) (car b) b))
                               (init (if (consp b) (second b) nil))
                               (use (if (eq (car y) 'let*) cur env)))
                          (push (cons var (walk init use (make-hash-table :test 'eq))) cur)))
                      (walk (car (last (cddr y))) cur (make-hash-table :test 'eq))))
                   (t (let* ((subs (mapcar (lambda (z) (walk z env memo)) (cdr y)))
                             (r (if (every #'eq subs (cdr y)) y (cons (car y) subs))))
                        (when memo (setf (gethash y memo) r))
                        r)))))
        (walk x raw-env (make-hash-table :test 'eq)))))

  (defun make-bitvec-const-table (&optional (lo -1) (hi 255))
    "Precomputed 0/1 literal bit-vectors for integers from LO through HI."
    (let* ((len (1+ (- hi lo))) (tbl (make-vec len nil)))
      (dotimes (j len tbl)
        (let* ((k (+ lo j)) (n (1+ (integer-length k))))
          (setf (svref tbl j) (vec-build (i n) (if (logbitp i k) 1 0)))))))

  (defun list-index-map (xs &key (test 'equal) key)
    "Hash table mapping each element of XS (or (KEY elem)) to its 0-based index."
    (let ((h (make-hash-table :test test)) (i 0))
      (dolist (x xs h)
        (setf (gethash (if key (funcall key x) x) h) i)
        (incf i))))

  (defun dag-reuse-merge (base sub)
    "Merge subset alist SUB into BASE, keeping BASE's order."
    (if (null sub) base
        (let ((h (make-hash-table :test 'eq)))
          (dolist (e sub) (setf (gethash (car e) h) e))
          (mapcar (lambda (x) (or (gethash (car x) h) x)) base))))

  (defun host-tile-diff-syms (tiles-a tiles-b base-syms)
    "-> (values syms ops): what a plan found for a host of TILES-A must not touch to hold for one of TILES-B as well.
     SYMS, BASE-SYMS and the operators that are not generic in the tiles that differ: a form with one is searched again;
     :ALL when a tile that only B has holds generic ones alone, which every form may meet. OPS (an EQUAL table), the ops
     of the tiles that only A has: a plan with one is searched again, whatever the form says"
    (let ((sa (make-hash-table :test 'equal)) (sb (make-hash-table :test 'equal)) (ops (make-hash-table :test 'equal))
          (skip '(quote let let* progn if and or not = /= < <= > >= + - * wrap ldb dpb ash
                  logand logior logxor lognot sext zext :reg :rf :slot))
          (out base-syms))
      (dolist (tl tiles-a) (setf (gethash tl sa) t))
      (dolist (tl tiles-b) (setf (gethash tl sb) t))
      (labels ((collect (x)
                 (let ((own nil))
                   (when (consp x)
                     (let ((hd (car x)))
                       (when (and (symbolp hd) (not (member hd skip))) (setq own t) (pushnew hd out))
                       (unless (eq hd 'quote) (dolist (c (cdr x)) (when (collect c) (setq own t))))))
                   own)))
        (dolist (tl tiles-a)
          (unless (gethash tl sb) (setf (gethash (getf tl :op) ops) t) (collect (getf tl :body))))
        (dolist (tl tiles-b)
          (unless (or (gethash tl sa) (collect (getf tl :body)))
            (return-from host-tile-diff-syms (values :all ops)))))
      (values out ops)))

  (defun vec-fill-indexed (cnt zero draw-fn map-fn)
    "Fresh vector of CNT elements: 0 at ZERO else (DRAW-FN), optionally transformed by (MAP-FN r val)."
    (let ((vec (make-vec cnt 0)))
      (dotimes (r cnt vec)
        (let ((rv (if (eql r zero) 0 (funcall draw-fn))))
          (setf (svref vec r) (if map-fn (funcall map-fn r rv) rv))))))

  (defun vec-compare-state (cnt vec rd cpu fexp mask clob)
    "True when every index 0..CNT-1 of CPU read via (RD cpu r) matches FEXP (alist r -> val) or VEC,
     masked by MASK when non-nil; when CLOB is true, check only indices in FEXP."
    (cond ((and clob (null fexp)) t)
          ((and (null fexp) (null mask))
           (dotimes (r cnt t) (unless (= (funcall rd cpu r) (svref vec r)) (return nil))))
          (clob
           (dolist (fe fexp t)
             (let ((got (funcall rd cpu (car fe))) (ev (cdr fe)))
               (when mask (setq got (logand got mask) ev (logand ev mask)))
               (unless (= got ev) (return nil)))))
          (t (dotimes (r cnt t)
               (let* ((fe (and fexp (assoc r fexp)))
                      (got (funcall rd cpu r)) (want (if fe (cdr fe) (svref vec r))))
                 (when mask (setq got (logand got mask) want (logand want mask)))
                 (unless (= got want) (return nil)))))))

  (defun cached-batch-threshold (cache-box cpu costs)
    "Return minimum batch size where batch matching beats Lisp for CPU in COSTS, caching in CACHE-BOX."
    (let ((c (car cache-box)))
      (if (and c (eq (first c) cpu) (eq (second c) costs))
          (cddr c)
          (let* ((e (and cpu (cdr (assoc (string-upcase (string cpu)) costs :test #'string=))))
                 (diff (and e (- (getf e :lisp-item) (getf e :batch-item))))
                 (mn (and diff (> diff 0) (1+ (floor (getf e :batch-start) diff)))))
            (setf (car cache-box) (list* cpu costs mn))
            mn))))

  (defun build-head-len-index (items make-entry)
    "Index ITEMS into (values head-to-len-alist-table any-list) using MAKE-ENTRY -> (entry shape).
     Each (head, len) bucket has ANY pre-merged in ascending index order."
    (let ((table (make-hash-table :test 'eq)) (any nil) (i 0))
      (dolist (r items)
        (multiple-value-bind (e shape) (funcall make-entry i r)
          (if (and (eq (car shape) :form) (eq (car (third shape)) :eq) (symbolp (second (third shape))))
              (let* ((hd (second (third shape))) (len (second shape)) (al (gethash hd table)) (cell (assoc len al)))
                (if cell (push e (cdr cell)) (setf (gethash hd table) (acons len (list e) al))))
              (push e any)))
        (incf i))
      (setq any (nreverse any))
      (maphash (lambda (k al)
                 (declare (ignore k))
                 (dolist (cell al)
                   (let ((a (nreverse (cdr cell))) (b any) (out nil))
                     (loop while (and a b)
                           do (if (< (car (first (car a))) (car (first (car b))))
                                  (progn (push (car a) out) (setq a (cdr a)))
                                  (progn (push (car b) out) (setq b (cdr b)))))
                     (let ((tail (or a b)))
                       (dolist (x out) (push x tail))
                       (setf (cdr cell) tail)))))
               table)
      (values table any))))
