;;;; flagcc.lisp - declarative SAT-proved mapping between guest flag conditions and host condition jumps.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Architecture-neutral derivation helpers shared by the recompiler's flag-producer + conditional-branch
;;;; fusion pass (src/rec/flagbranch.lisp). Given symbolic flag expressions extracted from guest and host
;;;; ISA descriptions (DEFREGS / DEFINSN), prefilters on deterministic edge + LCG samples and SAT-proves
;;;; every emitted (guest-cond -> host-cc) and (host-cc -> inverted host-cc) entry via a caller-supplied
;;;; prover callback.
;;;;
;;;; This file is no plan search's: src/rec loads XSPE_CORE_FLAGCC (src/files.cmake).

(in-package :core)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(flagcc-int-samples flagcc-free-atoms flagcc-eval-pred
            flagcc-derive-cc-map flagcc-derive-invert-map)))

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defun flagcc-int-samples (width &key (nrand 40) (seed 1))
    "Deterministic edge + LCG random (a b) sample pairs masked to WIDTH bits."
    (let* ((mask (1- (ash 1 width)))
           (half (ash 1 (1- width)))
           (edge (list 0 1 2 3 7 15 #xFF #xFFFF (1- half) half (1+ half) (logand (- 2) mask) mask))
           (xs (remove-duplicates (mapcar (lambda (v) (logand v mask)) edge)))
           (pairs nil)
           (s seed))
      (dolist (a xs)
        (dolist (b xs)
          (push (list a b) pairs)))
      (dotimes (k nrand (nreverse pairs))
        (setq s (logand (+ (* s 6364136223846793005) 1442695040888963407) #xFFFFFFFFFFFFFFFF))
        (let ((a (logand s mask)))
          (setq s (logand (+ (* s 6364136223846793005) 1442695040888963407) #xFFFFFFFFFFFFFFFF))
          (push (list a (logand s mask)) pairs)))))

  (defun flagcc-free-atoms (expr allowed)
    "Return list of unresolved symbolic atoms in EXPR not in ALLOWED (e.g. :unknown, (:flag ...),
     (:slot ...), (:reg ...), (:rf ...), or unbound non-constant symbols). Nil iff EXPR is closed."
    (let ((bad nil))
      (labels ((walk (e)
                 (cond
                   ((eq e :unknown) (pushnew :unknown bad :test #'equal))
                   ((or (null e) (eq e t) (integerp e) (keywordp e)) nil)
                   ((symbolp e)
                    (unless (or (member e allowed :test #'eq) (constantp e))
                      (pushnew e bad :test #'eq)))
                   ((consp e)
                    (case (car e)
                      (quote nil)
                      ((:flag :slot :reg :rf :mem :place)
                       (unless (member e allowed :test #'equal)
                         (pushnew e bad :test #'equal)))
                      (let
                       (let ((bound allowed))
                         (dolist (b (second e))
                           (when (consp b)
                             (walk (second b))
                             (push (first b) bound)))
                         (let ((saved allowed))
                           (setq allowed bound)
                           (dolist (f (cddr e)) (walk f))
                           (setq allowed saved))))
                      (let*
                       (let ((saved allowed))
                         (dolist (b (second e))
                           (when (consp b)
                             (walk (second b))
                             (push (first b) allowed)))
                         (dolist (f (cddr e)) (walk f))
                         (setq allowed saved)))
                      (t (dolist (a (cdr e)) (walk a))))))))
        (walk expr)
        (nreverse bad))))

  (defun flagcc-eval-pred (expr params samples)
    "Evaluate boolean expression EXPR over PARAMS on SAMPLES -> list of 0/1 (nil on evaluation error)."
    (let* ((*undefined* *undefined*)
           (fn (ignore-errors (eval `(function (lambda ,params (declare (ignorable ,@params)) (if ,expr 1 0)))))))
      (when fn
        (ignore-errors (mapcar (lambda (ab) (apply fn ab)) samples)))))

  (defun flagcc-derive-cc-map (guest-flag-alist guest-conds host-flag-alist host-jccs
                               params width prove-fn &key simp-fn)
    "Derive and SAT-prove ((cond-id . host-jcc-id) ...) mapping each guest condition in GUEST-CONDS
     (composed with GUEST-FLAG-ALIST) to :ALWAYS, :NEVER, or the first matching host condition in
     HOST-JCCS (composed with HOST-FLAG-ALIST) at operand width WIDTH.
     Returns (values mapping proved-count)."
    (let* ((simp (or simp-fn #'identity))
           (base-samples (flagcc-int-samples width))
           (extra (max 0 (- (length params) 2)))
           (samples (if (= extra 0)
                        base-samples
                        (loop for ab in base-samples
                              for idx from 0
                              nconc (list (append ab (make-list extra :initial-element 0))
                                          (append ab (make-list extra :initial-element 1))
                                          (append ab (loop for j below extra
                                                           collect (if (logbitp (mod j 8) (+ idx 1)) 1 0)))))))
           (hcache nil)
           (out nil)
           (proved 0))
      (dolist (hj host-jccs)
        (let* ((hpred (funcall simp (sublis host-flag-alist (cdr hj) :test #'equal)))
               (hbits (and (null (flagcc-free-atoms hpred params))
                           (flagcc-eval-pred hpred params samples))))
          (when hbits
            (push (list (car hj) hpred hbits) hcache))))
      (setq hcache (nreverse hcache))
      (dolist (gc guest-conds (values (nreverse out) proved))
        (let* ((cid (car gc))
               (gpred (funcall simp (sublis guest-flag-alist (cdr gc) :test #'equal))))
          (when (null (flagcc-free-atoms gpred params))
            (let ((gbits (flagcc-eval-pred gpred params samples)))
              (when gbits
                (cond
                  ((and (every (lambda (b) (= b 1)) gbits)
                        (funcall prove-fn `(b2i ,gpred) 1))
                   (push (cons cid :always) out)
                   (incf proved))
                  ((and (every (lambda (b) (= b 0)) gbits)
                        (funcall prove-fn `(b2i ,gpred) 0))
                   (push (cons cid :never) out)
                   (incf proved))
                  (t
                   (dolist (hc hcache)
                     (when (and (every #'= gbits (third hc))
                                (funcall prove-fn `(b2i ,gpred) `(b2i ,(second hc))))
                       (push (cons cid (first hc)) out)
                       (incf proved)
                       (return))))))))))))

  (defun flagcc-derive-invert-map (host-jccs flag-syms prove-fn)
    "Derive and SAT-prove ((jcc-id . inv-jcc-id) ...) for HOST-JCCS over boolean FLAG-SYMS."
    (let* ((n (length flag-syms))
           (samples (loop for k below (ash 1 n)
                          collect (loop for i below n collect (ldb (byte 1 i) k))))
           (bits (loop for hj in host-jccs
                       for b = (flagcc-eval-pred (cdr hj) flag-syms samples)
                       when b collect (list (car hj) (cdr hj) b)))
           (out nil))
      (dolist (a bits (nreverse out))
        (let ((want (mapcar (lambda (x) (- 1 x)) (third a))))
          (dolist (b bits)
            (when (and (every #'= want (third b))
                       (funcall prove-fn `(b2i (not ,(second a))) `(b2i ,(second b))))
              (push (cons (first a) (first b)) out)
              (return))))))))
