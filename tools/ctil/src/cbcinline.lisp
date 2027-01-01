;;;; cbcinline.lisp - a small function's tree, kept and put where the function is called
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A call is dear here: no register lives across it. So the tree of a small function is kept when the function is
;;;; made, and a call of it is that tree again, its parameters the arguments (N-INVOKE). A constant argument goes where
;;;; the parameter stood, and what then is constant is folded. The program comes with the called functions before those
;;;; that call them (tools/ctil/c/cbchost.c), so one pass is enough, and a kept tree has its own calls in it already.

(in-package :ctil)

(defconstant +ck-nodes+ 4194304)
(defconstant +ck-vars+ 1048576)
(defconstant +ck-params+ 16 "a function of more of them is called")
(defconstant +ck-most+ 96 "nodes of a function that is put in place of its calls")

(defstore cks *ck*
  (nfn) (nnode) (nvar)
  ;; the kept functions: the place before their first node and variable, how many variables and labels, the body
  (from +cb-fns+) (vars +cb-fns+) (nvars +cb-fns+) (nlabels +cb-fns+) (body +cb-fns+)
  (op +ck-nodes+ (unsigned-byte 8)) (fl +ck-nodes+ (unsigned-byte 8)) (ty +ck-nodes+ (unsigned-byte 16))
  (na +ck-nodes+) (nb +ck-nodes+) (nx +ck-nodes+) (nv +ck-nodes+ (unsigned-byte 64))
  (vty +ck-vars+) (vflag +ck-vars+)
  ;; the one that is put in: the place before its nodes, what its variables' and labels' numbers grow by, its constant
  ;; parameters, the variable of its result, the label of its end and the last statement, which needs no branch there
  (at) (vmore) (lmore) (sub +ck-params+) (rv) (end) (last) (jumps))

(defmacro ck (slot &optional (index nil index-p))
  (let ((reader (intern (format nil "CKS-~A" slot) :ctil)))
    (if index-p `(aref (,reader *ck*) ,index) `(,reader *ck*))))

(defun inline-reset () (setf (ck nfn) 1 (ck nnode) 0 (ck nvar) 0) 0)

(defun keep-function (body)
  "keep the function that CB-CUR is, its statements the block BODY, when it is small"
  (declare (type u32 body))
  (let* ((f (cb cur)) (n (cb nnode)) (nv (cb nvar)) (at (ck nnode)) (vars (ck nvar)) (plain 1))
    (declare (type u32 f n nv at vars plain))
    (loop for v of-type u32 from 1 below nv do (when (/= (cb vlen v) 0) (setq plain 0) (return)))
    (when (and (<= n +ck-most+) (= plain 1) (<= (cb fnpar f) +ck-params+)
               (= (logand (cb fflag f) (logior +ff-noreturn+ +ff-variadic+)) 0))
      (let ((k (ck nfn)))
        (declare (type u32 k))
        (cond ((or (>= k +cb-fns+) (> (+ at n) +ck-nodes+) (> (+ vars nv) +ck-vars+)) (cb-fail +cbf-full+ 50))
              (t (dotimes (i n)
                   (let ((j (+ at i)))
                     (declare (type u32 j))
                     (setf (ck op j) (cb op i) (ck fl j) (cb fl i) (ck ty j) (cb ty i) (ck na j) (cb na i) (ck nb j) (cb nb i)
                           (ck nx j) (cb nx i) (ck nv j) (cb nv i))))
                 (dotimes (i nv)
                   (let ((j (+ vars i))) (declare (type u32 j)) (setf (ck vty j) (cb vty i) (ck vflag j) (cb vflag i))))
                 (setf (ck from k) at (ck vars k) vars (ck nvars k) nv (ck nlabels k) (cb nlabel) (ck body k) body
                       (ck nnode) (+ at n) (ck nvar) (+ vars nv) (ck nfn) (+ k 1) (cb fkeep f) k)))))
    0))

;;; ---- a kept node again --------------------------------------------------------------------------

(defun graft-list (k args)
  "the kept statements (ARGS 0) or arguments from K on"
  (declare (type u32 k args))
  (let ((first 0) (last 0))
    (declare (type u32 first last))
    (loop while (/= k 0)
          do (let* ((i (+ (ck at) k)) (n (if (= args 0) (graft k) (n-arg (graft (ck na i)) 0))))
               (declare (type u32 i n))
               (if (= first 0) (setq first n) (setf (cb nx last) n))
               (setq last n k (ck nx i))))
    first))

(defun graft-return (k e)
  "the result is the kept E, and the end is next"
  (declare (type u32 k e))
  (let* ((value (graft e))
         (s (node1 +n-do+ +ty-void+ (if (= (ck rv) 0) value (n-set (n-local (ck rv)) value)) 0)))
    (declare (type u32 value s))
    (when (/= k (ck last))
      (setf (ck jumps) 1 (cb nx s) (node-flag (node +n-goto+ +ty-void+ (ck end) 0 0) +nf-effect+)))
    (n-block s)))

(defun graft (k)
  "the kept node K of the function that is put in, as a node of this one"
  (declare (type u32 k))
  (let* ((i (+ (ck at) k)) (op (ck op i)) (ty (ck ty i)) (a (ck na i)) (b (ck nb i)) (v (ck nv i)) (c (wrap 32 v)))
    (declare (type u32 i op ty a b c) (type u64 v))
    (cond
      ((= k 0) 0)
      ((= op +n-local+)
       (let ((s (if (<= a +ck-params+) (ck sub (- a 1)) 0))) (declare (type u32 s)) (if (/= s 0) s (n-local (+ a (ck vmore))))))
      ((= op +n-laddr+) (node op ty (+ a (ck vmore)) 0 v))
      ((= op +n-load+) (n-at (graft a) v ty))
      ((= op +n-conv+) (n-conv (graft a) ty))
      ((= op +n-bits+) (n-bits (graft a) ty))
      ((= op +n-lnot+) (n-lnot (graft a)))
      ((and (>= op +n-add+) (<= op +n-ge+)) (let ((x (graft a))) (declare (type u32 x)) (n-bin op ty x (graft b))))
      ((= op +n-land+) (let ((x (graft a))) (declare (type u32 x)) (n-land x (graft b))))
      ((= op +n-lor+) (let ((x (graft a))) (declare (type u32 x)) (n-lor x (graft b))))
      ((= op +n-cond+)
       (let* ((x (graft a)) (y (graft b))) (declare (type u32 x y)) (n-cond x y (graft c) ty)))
      ((= op +n-comma+) (let ((x (graft a))) (declare (type u32 x)) (n-comma x (graft b))))
      ((= op +n-set+) (let ((x (graft a))) (declare (type u32 x)) (n-set x (graft b))))
      ((= op +n-check+) (let ((x (graft a))) (declare (type u32 x)) (n-check x b (graft c))))
      ((= op +n-let+) (let ((x (graft b))) (declare (type u32 x)) (n-let (+ a (ck vmore)) x (graft c))))
      ((= op +n-call+) (n-call a (graft-list b 1)))
      ((= op +n-calli+)
       (let ((x (graft a))) (declare (type u32 x)) (node-flag (node op ty x (graft-list b 1) 0) (ck fl i))))
      ((= op +n-block+) (n-block (graft-list a 0)))
      ((= op +n-if+)
       (let ((x (graft a)))
         (declare (type u32 x))
         ;; a side that is never taken goes, unless a label in it is for somebody else
         (if (and (const-p x) (= (ck lmore) 0))
             (graft (if (/= (cb nv x) 0) b c))
             (let* ((y (graft b)) (z (graft c))) (declare (type u32 y z)) (node3 op ty x y z)))))
      ((= op +n-for+)
       (let* ((x (graft a)) (y (graft b)) (z (graft c))) (declare (type u32 x y z)) (node3 op ty x y z)))
      ((= op +n-ret+) (graft-return k a))
      ((= op +n-decl+) (node op ty (+ a (ck vmore)) 0 0))
      ((or (= op +n-goto+) (= op +n-label+)) (node-flag (node op ty (+ a (ck lmore)) 0 0) (ck fl i)))
      ((or (= op +n-case+) (= op +n-default+)) (node-flag (node op ty 0 0 v) (ck fl i)))
      ((or (= op +n-pair+) (= op +n-stl+) (= op +n-dowhile+) (= op +n-switch+))
       (let* ((x (graft a)) (y (graft b))) (declare (type u32 x y)) (node-flag (node op ty x y v) (ck fl i))))
      ((or (= op +n-neg+) (= op +n-not+) (= op +n-fsqrt+) (= op +n-lda+) (= op +n-do+)
           (= op +n-stmts+))
       (node-flag (node1 op ty (graft a) v) (if (= op +n-do+) 0 (ck fl i))))
      ((or (= op +n-const+) (= op +n-flit+) (= op +n-gaddr+) (= op +n-none+) (= op +n-break+) (= op +n-continue+))
       (node-flag (node op ty a b v) (ck fl i)))
      (t (cb-fail +cbf-form+ op)))))

;;; ---- a call -------------------------------------------------------------------------------------

(defun constant-of (a)
  "the constant or the place in the program that the argument A is, 0 when it is none"
  (declare (type u32 a))
  (let ((n a))
    (declare (type u32 n))
    (loop while (and (= (cb op n) +n-conv+) (type-ptr-p (cb ty n)) (type-ptr-p (cb ty (cb na n)))) do (setq n (cb na n)))
    (let ((op (cb op n))) (declare (type u32 op)) (if (or (= op +n-const+) (= op +n-flit+) (= op +n-gaddr+)) a 0))))

(defun n-invoke (f args)
  "a call of the function F with the arguments ARGS: its tree when that is kept"
  (declare (type u32 f args))
  (let ((k (cb fkeep f)))
    (declare (type u32 k))
    (if (= k 0) (n-call f args) (put-in f k args))))

(defun put-in (f k args)
  (declare (type u32 f k args))
  (let* ((at (ck from k)) (vars (ck vars k)) (nv (ck nvars k)) (vmore (- (cb nvar) 1)) (lmore (- (cb nlabel) 1))
         (ret (cb fret f)) (body (+ at (ck body k))) (s (ck na body)) (one 0) (p args) (first 0) (last 0))
    (declare (type u32 at vars nv vmore lmore ret body s one p first last))
    (loop for v of-type u32 from 1 below nv
          do (let ((n (var-new (ck vty (+ vars v)) 0))) (declare (type u32 n)) (setf (cb vflag n) (ck vflag (+ vars v)))))
    (loop for l of-type u32 from 1 below (ck nlabels k) do (label-new))
    (setf (ck at) at (ck vmore) vmore (ck lmore) (if (= (ck nlabels k) 1) 0 lmore) (ck rv) 0 (ck jumps) 0 (ck last) 0)
    (dotimes (i +ck-params+) (setf (ck sub i) 0))
    ;; its one statement says its value, and each argument is a register
    (when (and (/= s 0) (= (ck op (+ at s)) +n-ret+) (/= ret +ty-void+)) (setq one 1))
    (dotimes (i (cb fnpar f))
      (let* ((a (cb na p)) (v (+ vmore i 1)) (fixed (= (logand (cb vflag v) (logior +vf-mem+ +vf-set+)) 0)))
        (declare (type u32 a v))
        (when fixed (setf (cb vflag v) (logior (cb vflag v) +vf-arg+) (ck sub i) (constant-of a)))
        (when (and (= (ck sub i) 0) (not (type-reg-p (cb ty a)))) (setq one 0))
        (setq p (cb nx p))))
    (if (= one 1)
        (put-in-value f args (graft (ck na (+ at s))))
        (let ((rv 0) (stmts 0))
          (declare (type u32 rv stmts))
          (setq p args)
          (dotimes (i (cb fnpar f))
            (when (= (ck sub i) 0)
              (let* ((v (+ vmore i 1)) (d (node +n-decl+ +ty-void+ v 0 0)) (flags (cb vflag v))
                     (b (node1 +n-do+ +ty-void+ (n-set (n-local v) (cb na p)) 0)))
                (declare (type u32 v d flags b))
                (setf (cb vflag v) flags (cb nx d) b)
                (if (= first 0) (setq first d) (setf (cb nx last) d))
                (setq last b)))
            (setq p (cb nx p)))
          (when (/= ret +ty-void+) (setq rv (var-new ret +vf-temp+)))
          (setf (ck rv) rv (ck end) (label-new))
          ;; the last statement of all
          (let ((n s)) (declare (type u32 n)) (loop while (/= n 0) do (setf (ck last) n) (setq n (ck nx (+ at n)))))
          (let ((n (graft-list s 0)) (l 0))
            (declare (type u32 n l))
            (if (= first 0) (setq first n) (setf (cb nx last) n))
            (when (= (ck jumps) 1)
              (setq l (node +n-label+ +ty-void+ (ck end) 0 0))
              (if (= first 0) (setq first l)
                  (let ((e first)) (declare (type u32 e)) (loop while (/= (cb nx e) 0) do (setq e (cb nx e))) (setf (cb nx e) l)))))
          (setq stmts (node-flag (node1 +n-stmts+ +ty-void+ (n-block first) 0) +nf-effect+))
          (if (= rv 0) stmts (n-let rv (n-none) (n-comma stmts (n-local rv))))))))

(defun put-in-value (f args value)
  "VALUE with the parameters that are no constants in it, the first one outermost"
  (declare (type u32 f args value))
  (let ((vmore (ck vmore)))
    (declare (type u32 vmore))
    (loop for i of-type u32 from (cb fnpar f) above 0
          do (when (= (ck sub (- i 1)) 0)
               (let ((p args))
                 (declare (type u32 p))
                 (dotimes (j (- i 1)) (setq p (cb nx p)))
                 (setq value (n-let (+ vmore i) (cb na p) value)))))
    value))
