;;;; sleg.lisp - unit tests for src/core/sleg.lisp (build-time slotted e-graph core, #6028).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

(let ((failures 0))
  (labels
    ((check (label ok &optional detail)
       (unless ok
         (incf failures)
         (format t "FAIL ~A~@[ (~S)~]~%" label detail))))

    ;; ========================================================================
    ;; 1. Alpha-equivalence and cross-scope sharing
    ;; ========================================================================
    (let* ((eg (make-sleg))
           (l1 (sleg-add-expr eg '(lam x (add x 1))))
           (l2 (sleg-add-expr eg '(lam y (add y 1))))
           (c1 (sleg-class-of eg l1)))
      (check "alpha-same-id" (= (sleg-app-id l1) (sleg-app-id l2)) (list l1 l2))
      (check "alpha-empty-slots" (null (sleg-class-slots c1)) (sleg-class-slots c1))
      (check "alpha-single-node" (= (hash-table-count (sleg-class-nodes c1)) 1)
             (hash-table-count (sleg-class-nodes c1)))
      (check "alpha-equiv" (sleg-equiv-p eg l1 l2)))

    (let* ((eg (make-sleg))
           (n1 (sleg-add-expr eg '(lam x (lam y (add x y)))))
           (n2 (sleg-add-expr eg '(lam u (lam v (add u v)))))
           (n3 (sleg-add-expr eg '(lam x (lam y (add y x))))))
      (check "nested-alpha-same" (= (sleg-app-id n1) (sleg-app-id n2)))
      (check "nested-swapped-distinct" (/= (sleg-app-id n1) (sleg-app-id n3))))

    ;; Cross-scope sharing (de Bruijn fails to share 0+1 and 0+2; slotted shares them in 1 class)
    (let* ((eg (make-sleg))
           (inner (sleg-add-expr eg '(lam x (add x w))))
           (stats-before (sleg-stats eg))
           (outer (sleg-add-expr eg '(lam w (pair (lam x (add x w)) (lam y (lam x (add x w)))))))
           (stats-after (sleg-stats eg)))
      (declare (ignore inner))
      ;; Only pair, inner-lam-y, outer-lam-w should be added (3 new classes, not duplicating (lam x (add x w)))
      (check "cross-scope-shared-classes"
             (= (- (getf stats-after :leaders) (getf stats-before :leaders)) 3)
             (list stats-before stats-after))
      (check "cross-scope-closed" (null (sleg-app-slots eg outer))))
    (format t "alpha: ok~%")

    ;; ========================================================================
    ;; 2. Capture-avoiding beta-reduction, explicit let-subst, and eta-guard
    ;; ========================================================================
    (let* ((eg (make-sleg))
           (term (sleg-add-expr eg '((lam x (lam y (add x y))) y)))
           (beta (make-sleg-rule 'beta '(app (lam $x ?body) ?e) '(:subst ?body $x ?e))))
      (sleg-saturate eg (list beta) :max-iters 5)
      (let ((expected (sleg-add-expr eg '(lam z (add y z))))
            (captured (sleg-add-expr eg '(lam y (add y y)))))
        (check "beta-no-capture-equiv" (sleg-equiv-p eg term expected))
        (check "beta-not-captured" (not (sleg-equiv-p eg term captured))))
      (multiple-value-bind (ext cost) (sleg-extract eg term)
        (check "beta-extract-shape"
               (and (consp ext) (eq (car ext) 'lam)
                    (symbolp (second ext))
                    (not (eq (second ext) 'y))
                    (equal (third ext) (list 'add 'y (second ext))))
               (list ext cost))
        (check "beta-extract-roundtrip"
               (sleg-equiv-p eg term (sleg-add-expr eg ext)) ext)))

    ;; Explicit let-based capture-avoiding substitution rules (Schneider et al. Listing 1)
    (let* ((eg (make-sleg))
           (term (sleg-add-expr eg '((lam x (lam y (add x y))) y)))
           (rules
            (list
             (make-sleg-rule 'let-intro '(app (lam $x ?body) ?e) '(let ($x ?e) ?body))
             (make-sleg-rule 'let-unused '(let ($x ?e) ?b) '?b
                             :when (lambda (g m) (not (sleg-slot-free-in-p g m '$x '?b))))
             (make-sleg-rule 'let-var-same '(let ($x ?e) (var $x)) '?e)
             (make-sleg-rule 'let-add '(let ($x ?e) (add ?a ?b))
                             '(add (let ($x ?e) ?a) (let ($x ?e) ?b))
                             :when (lambda (g m)
                                     (or (sleg-slot-free-in-p g m '$x '?a)
                                         (sleg-slot-free-in-p g m '$x '?b))))
             (make-sleg-rule 'let-lam-diff '(let ($x ?e) (lam $y ?body))
                             '(lam $y (let ($x ?e) ?body))
                             :when (lambda (g m) (sleg-slot-free-in-p g m '$x '?body))))))
      (multiple-value-bind (sat iters stats) (sleg-saturate eg rules :max-iters 10)
        (declare (ignore iters stats))
        (check "let-subst-saturated" sat)
        (check "let-subst-equiv" (sleg-equiv-p eg term (sleg-add-expr eg '(lam z (add y z)))))
        (check "let-subst-no-capture" (not (sleg-equiv-p eg term (sleg-add-expr eg '(lam y (add y y))))))))

    ;; Eta-reduction side condition and automatic bound-slot escape rejection
    (let* ((eg (make-sleg))
           (good (sleg-add-expr eg '(lam x (app f x))))
           (f-var (sleg-add-expr eg 'f))
           (self-app (sleg-add-expr eg '(lam x (app x x))))
           (id-lam (sleg-add-expr eg '(lam x x)))
           (eta (make-sleg-rule 'eta '(lam $x (app ?f $x)) '?f
                                :when (lambda (g m) (not (sleg-slot-free-in-p g m '$x '?f)))))
           (bogus (make-sleg-rule 'bogus-drop-lam '(lam $x ?body) '?body)))
      (sleg-saturate eg (list eta) :max-iters 5)
      (check "eta-valid" (sleg-equiv-p eg good f-var))
      (check "eta-blocked-free" (not (sleg-equiv-p eg self-app f-var)))
      ;; Bogus rule attempting to drop binder $x when $x is free in ?body must be rejected
      (let ((changed (sleg-apply-rule eg bogus)))
        (check "escape-guard-rejected" (= changed 0) changed)
        (check "escape-guard-closed" (null (sleg-app-slots eg id-lam)))))
    (format t "beta-capture: ok~%")

    ;; ========================================================================
    ;; 3. Commutativity via symmetry groups (G) and parent symmetry propagation
    ;; ========================================================================
    (let* ((eg (make-sleg))
           (ab (sleg-add-expr eg '(add a b)))
           (ba (sleg-add-expr eg '(add b a)))
           (neg-ab (sleg-add-expr eg '(neg (add a b))))
           (add-cls (sleg-class-of eg ab)))
      (check "comm-same-class-before" (= (sleg-app-id ab) (sleg-app-id ba)))
      (check "comm-distinct-before" (not (sleg-equiv-p eg ab ba)))
      (check "comm-order-1-before" (= (sleg-group-order (sleg-class-group add-cls)) 1))
      ;; Union (add a b) == (add b a): grows G without duplicating e-nodes!
      (sleg-union eg ab ba)
      (sleg-rebuild eg)
      (let ((cls-after (sleg-class-of eg ab)))
        (check "comm-order-2-after" (= (sleg-group-order (sleg-class-group cls-after)) 2))
        (check "comm-still-1-node" (= (hash-table-count (sleg-class-nodes cls-after)) 1)))
      ;; Fresh variables (add c d) and (add d c) are IMMEDIATELY equivalent in O(1)!
      (let* ((cd (sleg-add-expr eg '(add c d)))
             (dc (sleg-add-expr eg '(add d c)))
             (neg-cd (sleg-add-expr eg '(neg (add c d))))
             (neg-dc (sleg-add-expr eg '(neg (add d c))))
             (neg-cls (sleg-class-of eg neg-ab)))
        (check "comm-cd-immediate" (sleg-equiv-p eg cd dc))
        ;; Parent (neg (add ...)) automatically inherited the transposition symmetry on rebuild!
        (check "comm-parent-order-2" (= (sleg-group-order (sleg-class-group neg-cls)) 2))
        (check "comm-parent-immediate" (sleg-equiv-p eg neg-cd neg-dc))))

    ;; Schreier-Sims S_3 generation: transposition + 3-cycle => order 6, all 6 perms equiv
    (let* ((eg (make-sleg))
           (abc (sleg-add-expr eg '(sum3 a b c)))
           (bac (sleg-add-expr eg '(sum3 b a c)))
           (bca (sleg-add-expr eg '(sum3 b c a))))
      (sleg-union eg abc bac)
      (sleg-union eg abc bca)
      (sleg-rebuild eg)
      (let ((cls (sleg-class-of eg abc)))
        (check "s3-group-order-6" (= (sleg-group-order (sleg-class-group cls)) 6)
               (sleg-group-order (sleg-class-group cls)))
        (check "s3-single-node" (= (hash-table-count (sleg-class-nodes cls)) 1))
        (let ((pqr (sleg-add-expr eg '(sum3 p q r)))
              (perms (list '(sum3 p q r) '(sum3 p r q) '(sum3 q p r)
                           '(sum3 q r p) '(sum3 r p q) '(sum3 r q p))))
          (check "s3-all-6-perms-equiv"
                 (every (lambda (e) (sleg-equiv-p eg pqr (sleg-add-expr eg e))) perms)))))
    (format t "symmetry: ok~%")

    ;; ========================================================================
    ;; 4. Redundant slot dropping and orbit-closed propagation
    ;; ========================================================================
    (let* ((eg (make-sleg))
           (mx0 (sleg-add-expr eg '(mul x 0)))
           (zero (sleg-add-expr eg 0))
           (parent-x (sleg-add-expr eg '(f (mul x 0)))))
      (check "drop-slot-before" (= (length (sleg-app-slots eg mx0)) 1))
      (check "drop-parent-before" (= (length (sleg-app-slots eg parent-x)) 1))
      (sleg-union eg mx0 zero)
      (sleg-rebuild eg)
      (check "drop-slot-nil" (null (sleg-class-slots (sleg-class-of eg mx0))))
      (check "drop-equiv-other-var" (sleg-equiv-p eg (sleg-add-expr eg '(mul y 0)) zero))
      (check "drop-parent-propagated" (null (sleg-class-slots (sleg-class-of eg parent-x))))
      (check "drop-parent-equiv"
             (sleg-equiv-p eg (sleg-add-expr eg '(f (mul a 0)))
                              (sleg-add-expr eg '(f (mul b 0))))))

    ;; Orbit closure on redundant slot drop: symmetric add(a, b) == id(a) must drop BOTH a and b
    (let* ((eg (make-sleg))
           (ab (sleg-add-expr eg '(symop a b)))
           (ba (sleg-add-expr eg '(symop b a)))
           (just-a (sleg-add-expr eg '(unary a))))
      (sleg-union eg ab ba)
      (sleg-rebuild eg)
      (check "orbit-drop-sym-2" (= (sleg-group-order (sleg-class-group (sleg-class-of eg ab))) 2))
      (sleg-union eg ab just-a)
      (sleg-rebuild eg)
      (check "orbit-drop-both-slots" (null (sleg-class-slots (sleg-class-of eg ab)))))
    (format t "slot-drop: ok~%")

    ;; ========================================================================
    ;; 5. Array map fusion and RVSDG-style theta / let loop rules
    ;; ========================================================================
    ;; 5a. Map fusion via higher-order map-fusion + beta-reduction (zero shifting rules!)
    (let* ((eg (make-sleg))
           (prog (sleg-add-expr eg '(map (lam x (f x)) (map (lam y (g y)) xs))))
           (rules
            (list
             (make-sleg-rule 'map-fusion
                             '(map ?fn1 (map ?fn2 ?arr))
                             '(map (lam $z (app ?fn1 (app ?fn2 $z))) ?arr))
             (make-sleg-rule 'beta
                             '(app (lam $x ?body) ?e)
                             '(:subst ?body $x ?e)))))
      (multiple-value-bind (sat iters stats) (sleg-saturate eg rules :max-iters 10)
        (check "map-fusion-saturated" sat (list iters stats))
        (check "map-fusion-tiny-graph"
               (and (<= (getf stats :leaders) 25)
                    (<= (getf stats :nodes) 35))
               stats)
        (let ((fused (sleg-add-expr eg '(map (lam z (f (g z))) xs))))
          (check "map-fusion-equiv" (sleg-equiv-p eg prog fused))
          (multiple-value-bind (ext cost) (sleg-extract eg prog)
            (declare (ignore cost))
            (check "map-fusion-extracted-fused"
                   (and (consp ext) (eq (car ext) 'map)
                        (consp (second ext)) (eq (caadr ext) 'lam)
                        (eq (third ext) 'xs)
                        (sleg-equiv-p eg (sleg-add-expr eg ext) fused))
                   ext)))))

    ;; 5b. Multi-stage map fusion chain (f4 o f3) o (f2 o f1)
    (let* ((eg (make-sleg))
           (prog (sleg-add-expr eg '(map (lam x (f4 (f3 x))) (map (lam y (f2 (f1 y))) xs))))
           (rules
            (list
             (make-sleg-rule 'map-fusion-direct
                             '(map (lam $x ?b1) (map (lam $y ?b2) ?arr))
                             '(map (lam $z (:subst ?b1 $x (:subst ?b2 $y $z))) ?arr)))))
      (multiple-value-bind (sat iters stats) (sleg-saturate eg rules :max-iters 5)
        (declare (ignore iters))
        (check "map-chain-saturated" sat)
        (check "map-chain-tiny" (<= (getf stats :nodes) 25) stats)
        (check "map-chain-equiv"
               (sleg-equiv-p eg prog (sleg-add-expr eg '(map (lam z (f4 (f3 (f2 (f1 z))))) xs))))))

    ;; 5c. RVSDG-style let-inlining into theta with colliding binder name (no capture!)
    (let* ((eg (make-sleg))
           (prog (sleg-add-expr eg '(let (a (add k 1)) (theta (k 0) (add k a)))))
           (rules
            (list
             (make-sleg-rule 'let-inline '(let ($x ?rhs) ?body) '(:subst ?body $x ?rhs)))))
      (sleg-saturate eg rules :max-iters 5)
      (let ((expected (sleg-add-expr eg '(theta (w 0) (add w (add k 1)))))
            (captured (sleg-add-expr eg '(theta (k 0) (add k (add k 1))))))
        (check "theta-let-equiv" (sleg-equiv-p eg prog expected))
        (check "theta-let-no-capture" (not (sleg-equiv-p eg prog captured)))
        (multiple-value-bind (ext cost) (sleg-extract eg prog)
          (declare (ignore cost))
          (check "theta-let-extract-no-capture"
                 (and (consp ext) (eq (car ext) 'theta)
                      (not (eq (first (second ext)) 'k))
                      (sleg-equiv-p eg (sleg-add-expr eg ext) expected))
                 ext))))

    ;; 5d. RVSDG theta simplification + algebraic identities -> collapses to init
    (let* ((eg (make-sleg))
           (prog (sleg-add-expr eg '(theta (x init) (add x (mul y 0)))))
           (init-app (sleg-add-expr eg 'init))
           (rules
            (list
             (make-sleg-rule 'mul-zero '(mul ?a 0) '0)
             (make-sleg-rule 'add-zero '(add ?a 0) '?a)
             (make-sleg-rule 'theta-id '(theta ($x ?init) $x) '?init))))
      (multiple-value-bind (sat iters stats) (sleg-saturate eg rules :max-iters 10)
        (declare (ignore iters stats))
        (check "theta-collapse-saturated" sat)
        (check "theta-collapse-equiv" (sleg-equiv-p eg prog init-app))
        (check "theta-collapse-dropped-y"
               (equal (sleg-app-slots eg prog) (sleg-app-slots eg init-app)))
        (multiple-value-bind (ext cost) (sleg-extract eg prog)
          (check "theta-collapse-extract" (and (eq ext 'init) (= cost 1)) (list ext cost)))))
    (format t "fusion-theta: ok~%")

    ;; ========================================================================
    ;; 6. Cost-based extraction with custom cost models
    ;; ========================================================================
    (let* ((eg (make-sleg))
           (expr (sleg-add-expr eg '(mul x 2)))
           (rules (list (make-sleg-rule 'mul2-to-add '(mul ?a 2) '(add ?a ?a)))))
      (sleg-saturate eg rules :max-iters 5)
      ;; Cost model A: mul costs 10, add costs 1 -> prefers (add x x)
      (multiple-value-bind (e-add c-add)
          (sleg-extract eg expr
                        :cost-fn (lambda (op args ccs)
                                   (declare (ignore args))
                                   (+ (cond ((eq op 'mul) 10) ((eq op 'add) 1) (t 1))
                                      (reduce #'+ ccs :initial-value 0))))
        (check "cost-prefers-add" (and (equal e-add '(add x x)) (= c-add 3)) (list e-add c-add)))
      ;; Cost model B: add costs 10, mul costs 1 -> prefers (mul x 2)
      (multiple-value-bind (e-mul c-mul)
          (sleg-extract eg expr
                        :cost-fn (lambda (op args ccs)
                                   (declare (ignore args))
                                   (+ (cond ((eq op 'add) 10) ((eq op 'mul) 1) (t 1))
                                      (reduce #'+ ccs :initial-value 0))))
        (check "cost-prefers-mul" (and (equal e-mul '(mul x 2)) (= c-mul 3)) (list e-mul c-mul))))
    (format t "extract-cost: ok~%")

    (format t "core_sleg failures: ~D~%" failures)
    (when (> failures 0)
      (error "core_sleg failed with ~D failures" failures))))
