;;;; formval.lisp - what a form of x86's computes, as one value: its semantics read on symbols, under a value of MXCSR.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A form's body (defx86.lisp) is statements, and its float forms (fp.lisp) read MXCSR. A selector, a cover or a
;;;; prover wants the value: X86-DAG-RUN gives each place's after the statements, and X86-RESET-MXCSR-FORM each float
;;;; form as the vocabulary's operation where the register holds its reset value (:rne, no DAZ or FTZ, exceptions
;;;; masked) or selects another mode (*X86-FLOAT-MODE*); X86-EXACT-LANE-BODY has x86's own NaN rule in it.

(in-package :isa.x86)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(x86-dag-expr x86-dag-set x86-dag-run *x86-float-mode* x86-mode-form-p x86-mode-op-p x86-reset-mxcsr-form
            x86-exact-lane-body x86-round-match))

  ;; ---- the statements ----------------------------------------------------------------

  ;; A form's body is run on symbols by X86-DAG-RUN rather than the selector's SYMEXEC: a
  ;; form the SDM writes byte by byte (PCMPEQB, PBLENDVB) tests each byte of
  ;; the result so far, and a value that holds the previous one three times
  ;; over is a tree of 3^16 nodes for SYMEXEC's walks. Here each statement
  ;; only builds the value from the shared values before it (a DAG), and
  ;; X86-LANE-FIELD reads it once per node and bit range.

  (defun x86-dag-expr (e env)
    "expression E with each variable bound in ENV as its value (shared, not copied)"
    (cond ((symbolp e) (let ((b (assoc e env))) (if b (cdr b) e)))
          ((atom e) e)
          ((eq (car e) 'quote) e)
          ;; a map of both halves of a ymm (flags.lisp's macro), as the two maps it is
          ((eq (car e) 'x86-vmap256)
           (destructuring-bind (w fn &rest vs) (cdr e)
             (x86-dag-expr `(dpb (vmap ,w ,fn ,@(mapcar (lambda (v) `(bit-field ,v 128 128)) vs)) (byte 128 128)
                                 (vmap ,w ,fn ,@(mapcar (lambda (v) `(wrap 128 ,v)) vs)))
                           env)))
          ((eq (car e) 'lambda)
           (list* 'lambda (second e)
                  (mapcar (lambda (y) (x86-dag-expr y (remove-if (lambda (b) (member (car b) (second e))) env)))
                          (cddr e))))
          (t (cons (car e) (mapcar (lambda (y) (x86-dag-expr y env)) (cdr e))))))

  (defun x86-dag-set (env v value)
    "ENV with the innermost binding of V now VALUE"
    (let ((done nil))
      (unless (assoc v env) (throw 'not-lanes nil))
      (mapcar (lambda (b) (if (and (not done) (eq (car b) v)) (progn (setq done t) (cons v value)) b)) env)))

  (defun x86-dag-run (forms env)
    "ENV after the statements FORMS of a form's body (setq, let, if, when,
     unless, cond, progn); throws NOT-LANES on any other. A LET's
     declarations are none: sdmgen declares a temporary wider than 64 bits at
     its width for ctil's lowering, which SYMEXEC skips too"
    (dolist (f forms env)
      (unless (consp f) (throw 'not-lanes nil))
      (case (car f)
        (setq (loop for (v e) on (cdr f) by #'cddr
                    do (setq env (x86-dag-set env v (x86-dag-expr e env)))))
        (progn (setq env (x86-dag-run (cdr f) env)))
        ((let let*)
         (let ((inner env))
           (dolist (b (second f))
             (let ((v (if (consp b) (first b) b)) (e (if (consp b) (second b) nil)))
               (setq inner (acons v (x86-dag-expr e (if (eq (car f) 'let*) inner env)) inner))))
           (setq inner (x86-dag-run (remove-if (lambda (x) (and (consp x) (eq (car x) 'declare))) (cddr f)) inner))
           ;; the let's own bindings go; what it set outside stays
           (dolist (b (second f))
             (let ((v (if (consp b) (first b) b)))
               (setq inner (remove (assoc v inner) inner :count 1))))
           (setq env inner)))
        ((if when unless)
         (let* ((c (x86-dag-expr (second f) env))
                (a (x86-dag-run (if (eq (car f) 'if) (list (third f)) (if (eq (car f) 'when) (cddr f) nil)) env))
                (b (x86-dag-run (if (eq (car f) 'if) (cdddr f) (if (eq (car f) 'unless) (cddr f) nil)) env)))
           (setq env (mapcar (lambda (x y) (if (eq (cdr x) (cdr y)) x (cons (car x) (list 'if c (cdr x) (cdr y)))))
                             a b))))
        (cond
          (setq env (x86-dag-run (list (reduce (lambda (clause rest) `(if ,(car clause) (progn ,@(cdr clause)) ,rest))
                                               (cdr f) :from-end t :initial-value nil))
                                 env)))
        (t (throw 'not-lanes nil)))))

  ;; ---- the float forms under MXCSR ---------------------------------------------------

  (defvar *x86-float-mode* nil
    "the mode MXCSR selects where X86-RESET-MXCSR-FORM reads a form, (:rounding M [:flush t]) (core's
     fpsingle.lisp); nil: its reset value's")

  (defun x86-mode-fp-form (op fmt er args)
    "OP of FMT on ARGS as MXCSR's mode has it (fp.lisp's X86-FP and X86-FP-FMA): rounded in ER where the form names
     one, DAZ on each operand under its sign's turn (OP takes the negated operands of a fused form), FTZ on the result"
    (let* ((flush (getf *x86-float-mode* :flush))
           (r `(,op ,fmt ,(or er (getf *x86-float-mode* :rounding :rne))
                    ,@(mapcar (lambda (a)
                                (cond ((not flush) a)
                                      ((and (consp a) (eq (car a) 'fneg)) `(fneg ,fmt (fdaz ,fmt ,(third a))))
                                      (t `(fdaz ,fmt ,a))))
                              args))))
      (if flush `(fftz ,fmt ,r) r)))

  (defun x86-mode-form-p (x)
    "can X86-RESET-MXCSR-FORM read X, a float form's semantics, in *X86-FLOAT-MODE*? In a mode other than the reset
     value's the arithmetic alone (X86-FP, X86-FP-FMA)"
    (or (null *x86-float-mode*) (atom x) (eq (car x) 'quote)
        (and (or (consp (car x)) (null (car x))
                 (let ((n (symbol-name (car x))))
                   (or (< (length n) 6) (string/= (subseq n 0 6) "X86-FP")
                       (member n '("X86-FP" "X86-FP-FMA" "X86-FP-END") :test #'string=))))
             (every #'x86-mode-form-p x))))

  (defun x86-mode-op-p (op)
    "does the form of tile operation OP (its name, or one with it: a memory operand's, MXCSR's flags after it) read
     MXCSR: a float form, or one whose own semantics name it?"
    (some (lambda (n) (let ((f (and n (symbolp n) (not (keywordp n)) (x86-form-named n))))
                        (and f (or (x86f-float f) (mentions-name-p (x86f-body f) "MXCSR")) t)))
          (if (consp op) (cdr op) (list op))))

  (defun x86-reset-mxcsr-form (x)
    "X, a float form's semantics, with each x86-fp* form as its IEEE primitive under MXCSR's reset value, or in
     *X86-FLOAT-MODE*"
    (cond ((or (atom x) (eq (car x) 'quote)) x)
          ((and (symbolp (car x)) (string= (symbol-name (car x)) "X86-FP"))
           (destructuring-bind (op fmt args &key er) (cdr x)
             (x86-mode-fp-form op fmt er (mapcar #'x86-reset-mxcsr-form args))))
          ((and (symbolp (car x)) (string= (symbol-name (car x)) "X86-FP-FMA"))
           (destructuring-bind (fmt (a b c) &rest opts) (cdr x)
             (let ((a (x86-reset-mxcsr-form a)) (b (x86-reset-mxcsr-form b)) (c (x86-reset-mxcsr-form c)))
               (x86-mode-fp-form 'ffma fmt (second (member :er opts))
                                 (list (if (member :negate-product opts) `(fneg ,fmt ,a) a) b
                                       (if (member :negate-addend opts) `(fneg ,fmt ,c) c))))))
          ((and (symbolp (car x)) (string= (symbol-name (car x)) "X86-FP-CVT"))
           (destructuring-bind (to from (a) &key (er :rne)) (cdr x)
             `(fcvt ,to ,from ,er ,(x86-reset-mxcsr-form a))))
          ((and (symbolp (car x)) (string= (symbol-name (car x)) "X86-FP-FROM-INT"))
           (destructuring-bind (to (i) &key (er :rne)) (cdr x)
             `(int-to-f ,to ,er ,(x86-reset-mxcsr-form i))))
          ((and (symbolp (car x)) (string= (symbol-name (car x)) "X86-FP-TO-INT"))
           (destructuring-bind (from w signedness &rest options-and-args) (cdr x)
             (let ((a (x86-reset-mxcsr-form (first (car (last options-and-args)))))
                   (mode (cond ((member :truncate options-and-args) :rtz)
                               ((member :er options-and-args) (second (member :er options-and-args)))
                               (t :rne))))
               (x86-fp-to-int-reset-form from w signedness mode a))))
          ((and (symbolp (car x)) (string= (symbol-name (car x)) "X86-FP-CMP"))
           (destructuring-bind (fmt pred (a b)) (cdr x)
             (x86-fp-cmp-reset-form fmt (x86-reset-mxcsr-form pred)
                                            (x86-reset-mxcsr-form a) (x86-reset-mxcsr-form b))))
          ((and (symbolp (car x)) (string= (symbol-name (car x)) "X86-FP-ROUND"))
           (destructuring-bind (fmt control (a)) (cdr x)
             (x86-fp-round-reset-form fmt (x86-reset-mxcsr-form control) (x86-reset-mxcsr-form a))))
          ;; a float min/max under reset MXCSR (no DAZ): ordered selection returning B on unordered or two zeros
          ((and (symbolp (car x)) (member (symbol-name (car x)) '("X86-FP-MIN" "X86-FP-MAX") :test #'string=))
           (destructuring-bind (fmt (a b)) (cdr x)
             (let ((a (x86-reset-mxcsr-form a)) (b (x86-reset-mxcsr-form b)))
               `(if (= (flt ,fmt ,@(if (string= (symbol-name (car x)) "X86-FP-MAX") (list b a) (list a b))) 1) ,a ,b))))
          ;; SDM comparison bodies test (if (eq cmpK t) ...): simplify boolean comparison against T
          ((and (eq (car x) 'eq) (= (length x) 3) (eq (third x) t))
           (x86-reset-mxcsr-form (second x)))
          ((symbolp (car x)) (cons (car x) (mapcar #'x86-reset-mxcsr-form (cdr x))))
          (t (mapcar #'x86-reset-mxcsr-form x))))

  (defun x86-exact-lane-body (body params simp-fn)
    "BODY, a lane's (OP FMT MODE p1 p2) of PARAMS (fadd fsub fmul fdiv), (fsqrt FMT MODE p) or (ffma FMT MODE
     p q r), as x86's exact value of that lane (X86-FP-EXACT-FORM, X86-FP-SQRT-EXACT-FORM,
     X86-FP-FMA-EXACT-FORM); nil for another body, at the reset value also for a fused one with a minus (its tiles
     hold for finite operands). In *X86-FLOAT-MODE* with its flush: that value of the
     operands flushed, flushed. SIMP-FN simplifies a value"
    (cond ((and (consp body) (eq (car body) 'fftz) (consp (third body)))
           (destructuring-bind (fmt (op f mode &rest args)) (cdr body)
             (let* ((flushed nil)
                    (ps (mapcar (lambda (a)
                                  (let* ((neg (and (consp a) (eq (car a) 'fneg))) (z (if neg (third a) a)))
                                    (when (and (consp z) (eq (car z) 'fdaz))
                                      (push (cons (third z) z) flushed)
                                      (if neg `(fneg ,fmt ,(third z)) (third z)))))
                                args))
                    (e (and (eq f fmt) (notany #'null ps) (x86-exact-lane-body `(,op ,f ,mode ,@ps) params simp-fn))))
               (and e (funcall simp-fn `(fftz ,fmt ,(sublis flushed e)))))))
          ((and (consp body) (member (car body) '(fadd fsub fmul fdiv)) (= (length body) 5)
                (member (second body) '(:f32 :f64)) (keywordp (third body)) (equal (cdddr body) params))
           (funcall simp-fn (x86-fp-exact-form (first body) (third body) (fourth body) (fifth body) (second body))))
          ((and (consp body) (eq (car body) 'fsqrt) (= (length body) 4)
                (member (second body) '(:f32 :f64)) (keywordp (third body)) (equal (cdddr body) params))
           (funcall simp-fn (x86-fp-sqrt-exact-form (third body) (fourth body) (second body))))
          ((and (consp body) (eq (car body) 'ffma) (= (length body) 6)
                (member (second body) '(:f32 :f64)) (keywordp (third body)))
           (destructuring-bind (fmt mode a b c) (cdr body)
             (flet ((bare (x) (if (and (consp x) (eq (car x) 'fneg)) (third x) x)))
               (let ((ps (mapcar #'bare (list a b c))))
                 (when (and (every (lambda (x) (member x params)) ps) (= (length (remove-duplicates ps)) 3) (eq b (bare b))
                            (or *x86-float-mode* (equal ps (list a b c))))
                   (funcall simp-fn (x86-fp-fma-exact-form mode (first ps) b (third ps) fmt (consp a) (consp c))))))))))

  (defun x86-round-match (expr fmt)
    "if EXPR is (fround-int FMT RM A) or its NaN-quieted form in a ROUND*/VROUND* mode, -> (values A imm8)"
    (let ((r (cond ((and (consp expr) (eq (car expr) 'fround-int) (= (length expr) 4) (eq (second expr) fmt)) expr)
                   ((and (consp expr) (eq (car expr) 'if) (= (length expr) 4)
                         (consp (second expr)) (eq (car (second expr)) 'fnan-p) (eq (second (second expr)) fmt)
                         (consp (third expr)) (eq (car (third expr)) 'fquiet) (eq (second (third expr)) fmt)
                         (equal (third (second expr)) (third (third expr)))
                         (consp (fourth expr)) (eq (car (fourth expr)) 'fround-int) (= (length (fourth expr)) 4)
                         (eq (second (fourth expr)) fmt) (equal (fourth (fourth expr)) (third (second expr))))
                    (fourth expr)))))
      (when r
        (let ((ctrl (x86-fp-round-imm (third r))))
          (when ctrl (values (fourth r) ctrl)))))))
