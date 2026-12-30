;;;; laneplan.lisp - a plan of one lane written on whole registers, and on registers twice as wide.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A search covers a lane map's body once, as a plan of lanes (kinds :lane8 to :lane64), whatever the registers' width.
;;;; What stands here writes such a plan on registers, for any host: a plan is (:leaf x), (:static test a b) or (:op form
;;;; kind operand-kinds operand...), a tile a plist with its form (:op), :rkind, :okinds, :params, :body and, for a form
;;;; of a vector, :lanes, ((width params body operand-kinds) ...). The search's own part comes in as functions: the price
;;;; of a form, and *LANE-CONSTANT*.
(in-package :core)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun lane-kind (w)
    "the kind of a W-bit lane"
    (ecase w (8 :lane8) (16 :lane16) (32 :lane32) (64 :lane64)))

  (defun lane-kind-width (kind)
    "the width of lane KIND, or nil when KIND is no lane's"
    (case kind (:lane8 8) (:lane16 16) (:lane32 32) (:lane64 64) (t nil)))

  (defvar *lane-constant* (lambda (x w) (declare (ignore x w)) nil)
    "(expr w) -> the 128-bit vector whose W-bit lanes EXPR, a value of the map's constant lanes, is, or nil")

  (defvar *v128-plan-memo* nil
    "an EQ table: a lane plan node -> its :v128 plan, so shared subplans stay shared")

  (defvar *lane-plan-wide* nil
    "nil while LANE-PLAN-V128 writes on 128-bit registers; else (kind . twin), wider ones: the kind of a value in
     one, and a function of a tile's operation -> that of the form doing it on every lane of one (VEC-WIDE-PLAN)")

  (defun lane-plan-v128 (plan kind w args)
    "a lane PLAN of width W as the :v128 plan doing it on whole registers: each form the same,
     a lane variable the plan of its operand (ARGS, alist), a lane known at translation its value
     splatted (or constant vector via LANE-CONSTANT), an immediate itself"
    (if (and *v128-plan-memo* (consp plan) (eq (car plan) :op))
        (or (gethash plan *v128-plan-memo*)
            (setf (gethash plan *v128-plan-memo*) (lane-plan-v128-1 plan kind w args)))
        (lane-plan-v128-1 plan kind w args)))

  (defun lane-plan-v128-1 (plan kind w args)
    (cond ((null plan) nil)
          ((eq (car plan) :leaf)
           (let ((x (second plan)))
             (cond ((and (eq kind :v128) (assoc x args)) (cdr (assoc x args)))
                   ((not (lane-kind-width kind)) plan)
                   ((assoc x args) (cdr (assoc x args)))
                   (*lane-plan-wide* (list :leaf `(dpb (vsplat ,w ,x) (byte 128 128) (vsplat ,w ,x))))
                   (t (list :leaf (or (funcall *lane-constant* x w) `(vsplat ,w ,x)))))))
          ((eq (car plan) :static)
           (list :static (second plan) (lane-plan-v128 (third plan) kind w args)
                 (lane-plan-v128 (fourth plan) kind w args)))
          (t (let ((v (or (car *lane-plan-wide*) :v128)))
               (list* :op (if *lane-plan-wide* (funcall (cdr *lane-plan-wide*) (second plan)) (second plan)) v
                      (mapcar (lambda (k) (if (lane-kind-width k) v k)) (fourth plan))
                      (loop for c in (cddddr plan) for k in (fourth plan)
                            collect (lane-plan-v128 c k w args)))))))

  (defun cheapest-tile (test tiles cost)
    "the cheapest by COST (an operation and its kind -> its price, or nil) of TILES' vector forms that pass TEST, the
     first of equals"
    (let ((best nil) (bc nil))
      (dolist (tl tiles best)
        (let ((c (and (funcall test tl) (funcall cost (getf tl :op) :v128))))
          (when (and c (or (null bc) (< c bc))) (setq best tl bc c))))))

  (defun vec-wide-plan (w lane arg-plans lane-tiles wide-tiles cost)
    "Plan of LANE, a plan of 2*W-bit lanes (LANE-TILES' forms), on registers twice as wide, which hold the lanes of
     both halves: each operand widened once (a WIDE-TILES' form that :widens W-bit lanes), LANE written once, each
     form the cheapest one there with its lane body and kinds of operands, and the result's lanes narrowed once
     (:narrows W); nil where one is missing. LANE has no constant lanes (*LANE-CONSTANT*). COST as CHEAPEST-TILE's"
    (let* ((w2 (* 2 w)) (twins (make-hash-table :test 'equal)) (*v128-plan-memo* (make-hash-table :test 'eq))
           (widen (cheapest-tile (lambda (tl) (eql (getf tl :widens) w)) wide-tiles cost))
           (narrow (cheapest-tile (lambda (tl) (eql (getf tl :narrows) w)) wide-tiles cost)))
      (labels ((in-order (params body okinds)
                 (cons okinds (sublis (loop for p in params for k from 0 collect (cons p k)) body)))
               (twin (op)
                 (let* ((bodies (loop for tl in lane-tiles when (equal (getf tl :op) op)
                                      collect (in-order (getf tl :params) (getf tl :body) (getf tl :okinds))))
                        (tl (cheapest-tile (lambda (tl) (let ((l (assoc w2 (getf tl :lanes))))
                                                          (and l (member (apply #'in-order (cdr l)) bodies :test #'equal))))
                                           wide-tiles cost)))
                   (if tl (getf tl :op) (return-from vec-wide-plan nil))))
               (one (tl plan) (list :op (getf tl :op) (getf tl :rkind) (getf tl :okinds) plan)))
        (when (and widen narrow)
          (let ((*lane-plan-wide* (cons (getf widen :rkind)
                                        (lambda (op) (or (gethash op twins) (setf (gethash op twins) (twin op)))))))
            (one narrow (lane-plan-v128 lane (lane-kind w2) w2
                                        (mapcar (lambda (ap) (cons (car ap) (one widen (cdr ap)))) arg-plans)))))))))

;; a lane the host has no form for at its own width, on the pieces of wider lanes
(eval-when (:compile-toplevel :load-toplevel :execute)
  (export 'vec-split-plan)

  (defun vec-split-plan (w params body lane arg-plans &key (parts 2) require-written whole-plan-fn width-fn)
    "Plan of BODY, a W-bit lane of at most W bits over PARAMS, as LANE (its plan at PARTS*W bits) on each of the
     PARTS W-bit pieces of the wider lanes: an operand's piece i is its wide lanes' bits from i*W (the rest
     cleared), and each result is shifted back up and or'ed with the others. WHOLE-PLAN-FN covers a whole-register
     expression over holes ((leaf . plan) ...); WIDTH-FN gives BODY's width with PARAMS as W-bit leaves.
     When REQUIRE-WRITTEN is true, require that width <= W to be written out in BODY's form."
    (let ((w2 (* parts w))
          (mask (1- (ash 1 w)))
          (u (funcall width-fn body w params)))
      (when (and u (<= u w)
                 (or (not require-written)
                     (labels ((written (e)
                                (cond ((integerp e) (and (<= 0 e) (integer-length e)))
                                      ((atom e) (and (member e params) w))
                                      ((eq (car e) 'wrap) (and (integerp (second e)) (second e)))
                                      ((eq (car e) 'bit-field) (and (integerp (fourth e)) (fourth e)))
                                      ((eq (car e) 'bit-at) 1)
                                      ((eq (car e) 'logand)
                                       (let ((ws (remove nil (mapcar #'written (cdr e))))) (and ws (reduce #'min ws))))
                                      ((member (car e) '(logior logxor))
                                       (let ((ws (mapcar #'written (cdr e)))) (and (every #'identity ws) (reduce #'max ws))))
                                      ((and (eq (car e) 'ash) (integerp (third e)))
                                       (let ((ww (written (second e)))) (and ww (max 0 (+ ww (third e))))))
                                      ((and (eq (car e) 'ash) (consp (third e)) (eq (car (third e)) '-) (null (cddr (third e))))
                                       (written (second e)))
                                      ((eq (car e) 'rotl) (and (integerp (second e)) (second e)))
                                      ((eq (car e) 'if)
                                       (let ((a (written (third e))) (b (written (fourth e)))) (and a b (max a b))))
                                      (t nil))))
                       (let ((wb (written body))) (and wb (<= wb w))))))
        (let* ((x '(:reg %wide-x)) (y '(:reg %wide-y))
               (pieces
                 (loop for at from 0 below w2 by w
                       for spell = (cond ((zerop at) `(vmap ,w2 (lambda (q) (logand q ,mask)) ,x))
                                         ((= (+ at w) w2) `(vmap ,w2 (lambda (q) (ash q ,(- at))) ,x))
                                         (t `(vmap ,w2 (lambda (q) (logand (ash q ,(- at)) ,mask)) ,x)))
                       collect (let ((args (mapcar (lambda (ap) (cons (car ap) (funcall whole-plan-fn spell (list (cons x (cdr ap))))))
                                                   arg-plans))
                                     (*v128-plan-memo* (make-hash-table :test 'eq)))
                                 (and (every #'cdr args) (lane-plan-v128 lane (lane-kind w2) w2 args))))))
          (when (every #'identity pieces)
            ;; a lane plan may leave its piece's bits past W set (a signed saturation's sign): cleared below the top
            ;; one, whose own are shifted out. The bytes' two halves, and 32-bit lanes that saturate nowhere (the
            ;; float patterns), stand as they were proved: a plan there pays for no mask that it never needed
            (unless (or (and (= w 8) (= parts 2))
                        (and (= w 32) (not (labels ((saturates (e) (and (consp e) (or (eq (car e) 'sats) (some #'saturates e)))))
                                             (saturates body)))))
              (setq pieces (loop for (p . more) on pieces
                                 collect (if more (funcall whole-plan-fn `(logand ,x (vsplat ,w2 ,mask)) (list (cons x p))) p))))
            (let ((acc (first pieces)))
              (loop for p in (rest pieces) for at from w by w while acc
                    do (setq acc (funcall whole-plan-fn `(logior ,x (vmap ,w2 (lambda (q) (wrap ,w2 (ash q ,at))) ,y))
                                          (list (cons x acc) (cons y p)))))
              acc)))))))
