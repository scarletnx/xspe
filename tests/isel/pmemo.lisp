;;;; pmemo.lisp - prover bit-blast memoisation soundness tests
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :isel)

;; 1. Path-dependent inner hit must propagate to enclosing BLAST form (not cached as :any)
(let* ((y '(if (= f 0) (:reg ra) (:reg rb)))
       (x (list '+ y 1))
       (*field-widths* '((f . 1))))
  (flet ((try-blast (first-y)
           (with-prover ('((f . 1)) 32 nil nil)
             (let* ((c (blast-bool '(= f 0) nil))
                    (nc (logxor 1 c)))
               (let ((*blast-path* c))
                 (when first-y (blast y nil 32))
                 (blast x nil 32))
               (let* ((v (let ((*blast-path* nc)) (blast x nil 32)))
                      (want (let ((*blast-path* nc)) (blast (copy-tree '(+ (:reg rb) 1)) nil 32))))
                 (aig-sat (aig-and nc (logxor 1 (bv-eq v want))) 100000))))))
    (format t "blast path x alone: ~S~%" (try-blast nil))
    (format t "blast path y then x: ~S~%" (try-blast t))))

;; 2. Same path-dependent propagation in BLAST-BOOL
(let* ((yb '(= (if (= f 0) (:reg ra) (:reg rb)) 5))
       (xb (list 'and yb '(= (:reg rc) 7)))
       (*field-widths* '((f . 1))))
  (flet ((try-bool (first-y)
           (with-prover ('((f . 1)) 32 nil nil)
             (let* ((c (blast-bool '(= f 0) nil))
                    (nc (logxor 1 c)))
               (let ((*blast-path* c))
                 (when first-y (blast-bool yb nil))
                 (blast-bool xb nil))
               (let* ((v (let ((*blast-path* nc)) (blast-bool xb nil)))
                      (want (let ((*blast-path* nc))
                              (blast-bool (copy-tree '(and (= (:reg rb) 5) (= (:reg rc) 7))) nil))))
                 (aig-sat (aig-and nc (aig-xor v want)) 100000))))))
    (format t "blast-bool path x alone: ~S~%" (try-bool nil))
    (format t "blast-bool path y then x: ~S~%" (try-bool t))))

;; 3. UNDEFINED inside a shared form must never be memoised into one shared fresh input
(let* ((u '(undefined 32))
       (x (list '+ u 1)))
  (with-prover (nil 32 nil nil)
    (let* ((v1 (blast x nil 32))
           (v2 (blast x nil 32)))
      (format t "undef not memoised: ~S~%" (aig-sat (logxor 1 (bv-eq v1 v2)) 100000)))))

;; 4. %PLAN-NODE memo must not alias across *PROVE-PRE*
(let* ((node '(%plan-node 1 (if (= f 0) (:reg ra) (:reg rb))))
       (*field-widths* '((f . 1))))
  (with-prover ('((f . 1)) 32 nil nil)
    (let* ((c (blast-bool '(= f 0) nil))
           (nc (logxor 1 c))
           (v1 (let ((*prove-pre* c) (*blast-path* c)) (blast node nil 32)))
           (v2 (let ((*prove-pre* nc) (*blast-path* nc)) (blast node nil 32)))
           (want (let ((*prove-pre* nc) (*blast-path* nc)) (blast (copy-tree '(:reg rb)) nil 32))))
      (declare (ignore v1))
      (format t "plan-node pre isolated: ~S~%"
              (aig-sat (aig-and nc (logxor 1 (bv-eq v2 want))) 100000)))))

;; 5. The names of a LAMBDA in a sum's opaque part: a value bound outside never becomes its parameter
(let ((*prove-poly-enabled* t))
  (flet ((same (a b) (car (prove-same a b :reg-width 32))))
    (format t "a name taken by a parameter: ~S~%"
            (same '(wrap 32 (let ((x (:reg ra))) (+ x (ldb (byte 32 0) (vmap 32 (lambda (y) (+ x y)) (:reg rb))))))
                  '(wrap 32 (+ (:reg ra) (ldb (byte 32 0) (vmap 32 (lambda (y) (+ (:reg ra) y)) (:reg rb)))))))
    (format t "a parameter's own name: ~S~%"
            (same '(wrap 32 (let ((y (:reg ra))) (+ y (ldb (byte 32 0) (vmap 32 (lambda (y) (+ y y)) (:reg rb))))))
                  '(wrap 32 (+ (:reg ra) (ldb (byte 32 0) (vmap 32 (lambda (y) (+ (:reg ra) (:reg ra))) (:reg rb)))))))))
(flet ((subst-of (x env) (catch 'core::dag-subst-abort (core::dag-subst-raw x env))))
  (format t "subst: ~S ~S ~S~%" (subst-of '(vmap 32 (lambda (y) (+ x y)) z) '((x . (:reg ra)) (z . 7)))
          (subst-of '(vmap 32 (lambda (y) (+ x y)) z) '((x . (+ y 1)))) (subst-of '(vmap 32 (lambda (y) (+ y y)) z) '((y . (:reg ra))))))

;; 6. The tiles that part two hosts: a plan with a tile that only the first has is searched again, and any plan when
;; the second has one of generic operators alone
(let ((a '((:op p :body (wrap 32 (+ a b))) (:op q :body (fadd :f32 :rne a b)))))
  (flet ((show (x y syms)
           (multiple-value-bind (s ops) (core::host-tile-diff-syms x y syms)
             (format t "tiles: ~S, ops ~S~%" s (sort (loop for k being the hash-keys of ops collect (symbol-name k)) #'string<)))))
    (show a a '(fma))
    (show a (list (first a)) nil)
    (show a (list (second a)) nil)
    (show (list (second a)) a nil)))
