;;;; truthtable.lisp - a bitwise function of three lanes as its truth table, for any host that has a form of one.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A form with an 8-bit immediate that is the truth table of its three operands' bits computes every bitwise
;;;; function of them. As a pattern its own body, the OR of eight minterms, matches no guest expression; so beside
;;;; that body it has a lane tile whose body is (TERN-LANE w table a b c), and a guest's tree of bitwise operations
;;;; and choices over at most three values is spelled so, the table worked out from the tree (TERN-ALTERNATIVES).
;;;; That a form is one is read off its lane body (TERN-PARAMS), no form is named; a host that has none has no such
;;;; tile. A plan is proved by the form's own body, as any. Tiles are laneplan.lisp's plists; what the search knows
;;;; of a value (is it known at translation, how wide is it) comes in as functions.

(in-package :core)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defmacro kept-for (place keys &body body)
    "BODY's value with the variables of KEYS ((name form) ...) bound in turn, kept in the special PLACE while each
     key's value is EQ to the one it was made for"
    (let ((names (mapcar #'first keys)))
      `(let* ,keys
         (unless (and (consp ,place) ,@(loop for n in names for k from 0 collect `(eq (nth ,k (car ,place)) ,n)))
           (setq ,place (cons (list ,@names) (progn ,@body))))
         (cdr ,place))))

  (defun tern-lane (w table a b c)
    "the W-bit lane whose bit h is bit (a_h << 2) + (b_h << 1) + c_h of TABLE"
    (loop for k below 8
          sum (if (logbitp k table)
                  (ldb (byte w 0) (logand (if (logbitp 2 k) a (lognot a)) (if (logbitp 1 k) b (lognot b)) (if (logbitp 0 k) c (lognot c))))
                  0)))

  (defun tern-params (lanes)
    "the parameters (three operands, then the immediate) of a form of the lane bodies LANES ((width params body operand-kinds) ...) that
     is TERN-LANE of them, or nil: a body of bitwise operations and choices by the immediate alone is one function
     at each bit, so its value for each immediate on operands that hold the eight cases is the whole function"
    (loop for (w params body okinds) in lanes
          for vecs = (butlast params)
          for k = (lane-kind w)
          when (and (equal okinds (list k k k '(:imm 8 :zext)))
                    (labels ((bitwise-p (x)
                               (cond ((integerp x) (member x (list 0 -1 (1- (ash 1 w)))))
                                     ((atom x) (member x vecs))
                                     ((member (car x) '(logand logior logxor lognot)) (every #'bitwise-p (cdr x)))
                                     ((eq (car x) 'wrap) (and (eql (second x) w) (bitwise-p (third x))))
                                     ((eq (car x) 'if)
                                      (and (= (length x) 4) (not (free-mention-p (second x) vecs)) (every #'bitwise-p (cddr x)))))))
                      (bitwise-p body))
                    (let ((fn (eval `(function (lambda ,params ,body)))))
                      (dotimes (table 256 t)
                        (unless (= (ldb (byte 8 0) (funcall fn #xF0 #xCC #xAA table)) table) (return nil)))))
            return params))

  (defun tern-lanes (params)
    "the lane bodies ((width params body operand-kinds) ...) of a truth table form over PARAMS (TERN-PARAMS), at every lane width"
    (loop for w in '(8 16 32 64) for k = (lane-kind w)
          collect (list w params `(tern-lane ,w ,(fourth params) ,@(butlast params)) (list k k k '(:imm 8 :zext)))))

  (defun tern-tiles (tiles)
    "the lane tiles, of every width, of the truth table forms among TILES (each with its :lanes)"
    (loop for tl in tiles
          for params = (tern-params (getf tl :lanes))
          when params
            append (loop for (w ps body okinds) in (tern-lanes params)
                         collect (list :op (getf tl :op) :rkind (lane-kind w) :params ps :okinds okinds :body body))))

  (defun tern-wide-tiles (tiles)
    "TILES, a truth table form's with its table's lane bodies first, so that VEC-WIDE-PLAN finds it"
    (loop for tl in tiles
          for params = (tern-params (getf tl :lanes))
          collect (if params (list* :lanes (append (tern-lanes params) (getf tl :lanes)) tl) tl)))

  (defun tiles-held (lane-tiles tiles)
    "those of LANE-TILES whose form is one of TILES'"
    (let ((ops (remove-if-not (lambda (op) (find op tiles :key (lambda (x) (getf x :op)) :test #'eq))
                              (remove-duplicates (mapcar (lambda (tl) (getf tl :op)) lane-tiles)))))
      (remove-if-not (lambda (tl) (member (getf tl :op) ops)) lane-tiles)))

  ;; ---- a tree of bitwise operations as such a lane ------------------------------------------------------

  (defun tern-node (x w)
    "X, a W-bit lane's value, as (op operand...) with op one of logand, logior, logxor (two operands), lognot and
     if (its test as the mask of all ones or 0), or nil when it is none of them. A cut to the lane is left out:
     TERN-IMM makes it"
    (let ((ones (1- (ash 1 w))))
      (labels ((pair (op args)
                 (and (cdr args) (list op (if (cddr args) (cons op (butlast args)) (first args)) (car (last args)))))
               (mask (p) (list 'if p ones 0)))
        (case (and (consp x) (car x))
          ((logand logior logxor) (pair (car x) (cdr x)))
          (lognot x)
          (wrap (let ((y (third x)))
                  (and (eql (second x) w) (consp y)
                       (if (eq (car y) 'lognot) (list 'logxor (second y) ones) (tern-node y w)))))
          (if (when (= (length x) 4)
                (destructuring-bind (p a b) (cdr x)
                  (cond ((and (eql a ones) (eql b 0))
                         (case (and (consp p) (cdr p) (car p))
                           (not (list 'logxor (mask (second p)) ones))
                           ((and or) (let ((n (pair (car p) (cdr p))))
                                       (and n (list (if (eq (car p) 'and) 'logand 'logior) (mask (second n)) (mask (third n))))))))
                        ((and (eql a 0) (eql b ones)) (list 'logxor (mask p) ones))
                        (t (list 'if (mask p) a b))))))))))

  (defun tern-cuts (x w depth static-p fits-p)
    "the sets (lists) of at most three W-bit values that X, a W-bit lane's value, is a bitwise function of, itself
     the first, at most DEPTH operations below X and twelve of them; STATIC-P and FITS-P as TERN-ALTERNATIVES'"
    (if (member x (list 0 -1 (1- (ash 1 w))))
        (list nil)
        (let ((node (and (> depth 0) (not (funcall static-p x)) (tern-node x w)))
              (self (and (funcall fits-p x w) (list (list x))))
              (sets (list nil)))
          (dolist (y (cdr node))
            (let ((below (tern-cuts y w (1- depth) static-p fits-p)) (next nil))
              (dolist (a sets)
                (dolist (b below)
                  (let ((u (append a (remove-if (lambda (v) (member v a :test #'equal)) b))))
                    (when (<= (length u) 3) (pushnew u next :test #'equal)))))
              (setq sets (nreverse next))))
          (append self (and node (subseq sets 0 (min (length sets) 12)))))))

  (defun tern-gates (x inputs w)
    "how many two-operand operations X is above INPUTS, an and-not one of them"
    (if (or (integerp x) (member x inputs :test #'equal))
        0
        (let* ((node (tern-node x w)) (args (cdr node)) (ones (1- (ash 1 w))))
          (flet ((not-p (y) (and (consp y) (not (member y inputs :test #'equal))
                                 (let ((n (tern-node y w)))
                                   (or (eq (car n) 'lognot) (and (eq (car n) 'logxor) (member ones (cdr n))))))))
            (+ (loop for y in args sum (tern-gates y inputs w))
               (case (car node)
                 (logand (if (some #'not-p args) 0 1))
                 (if (cond ((or (member 0 (cdr args)) (eql (second args) ones)) 1) ((eql (third args) ones) 2) (t 3)))
                 (t 1)))))))

  (defun tern-imm (x slots w)
    "the truth table of X over SLOTS, the three operands (one may stand in two), 0 in the cases where one operand
     would be two different bits; nil when X has bits above its W in one of the eight cases. A value is worked out
     as those cases' bits in the lane, and above them (from bit 8) their bits above it"
    (labels ((value (y)
               (let ((k (position y slots :test #'equal)))
                 (cond (k (nth k '(#xF0 #xCC #xAA)))
                       ((eql y (1- (ash 1 w))) #xFF)
                       ((integerp y) (logand y #xFFFF))
                       ((and (eq (car y) 'wrap) (eql (second y) w)) (logand (value (third y)) #xFF))
                       (t (destructuring-bind (op . args) (tern-node y w)
                            (let ((vs (mapcar #'value args)))
                              (case op
                                (lognot (logxor (first vs) #xFFFF))
                                (if (let ((m (* #x101 (logand (first vs) #xFF))))
                                      (logior (logand m (second vs)) (logand (logxor m #xFFFF) (third vs)))))
                                (t (apply op vs))))))))))
      (let ((v (value x)))
        (and (<= 0 v #xFF)
             (loop for k below 8
                   when (and (logbitp k v)
                             (loop for a in slots for i in '(2 1 0)
                                   always (loop for b in slots for j in '(2 1 0)
                                                always (or (not (equal a b)) (eq (logbitp i k) (logbitp j k))))))
                     sum (ash 1 k))))))

  (defun tern-alternatives (x w static-p fits-p)
    "X, a W-bit lane's value, as TERN-LANE of three values, where that saves an operation: at most four, those that take in most operations first. The operand the form overwrites is a
     value computed for it where there is one, no mask (others may read that too) before a mask; one known at
     translation (STATIC-P) comes last, where the form reads memory. FITS-P: (value w) -> has it no bits above W?"
    (when (and (consp x) (member (car x) '(logand logior logxor wrap if)))
      (flet ((rank (y) (cond ((funcall static-p y) 3) ((atom y) 2) ((and (eq (car y) 'if) (eql (fourth y) 0)) 1) (t 0))))
        (let ((cuts (loop for s in (tern-cuts x w 4 static-p fits-p)
                          for gates = (if s (tern-gates x s w) 0)
                          when (and (> gates 1) (notevery static-p s))
                            collect (cons gates (stable-sort (copy-list s) #'< :key #'rank)))))
          (setq cuts (stable-sort cuts #'> :key #'car))
          (loop for s in (mapcar #'cdr (subseq cuts 0 (min (length cuts) 4)))
                for slots = (list (first s) (if (third s) (second s) (first s)) (car (last s)))
                for imm = (tern-imm x slots w)
                when imm collect `(tern-lane ,w ,imm ,@slots))))))

  ;; ---- the wraps of a lane's value -----------------------------------------------------------------------

  (defun lane-canonicalize (e w &optional (memo (make-hash-table :test 'eq)))
    "E with full-lane bit-fields above bit 0 written as wrapped right shifts,
     matching VMAP-spelled lane bodies"
    (dag-rewrite (lambda (x walk)
                   (cond ((and (eq (car x) 'bit-field) (integerp (third x))
                               (eql (fourth x) w) (> (third x) 0))
                          (values `(wrap ,w (ash ,(funcall walk (second x)) ,(- (third x)))) t))
                         (t (values nil nil))))
                 e memo))

  (defun strip-lane-wrap (e w fits-p &optional (memo (make-hash-table :test 'eq)))
    "E with redundant (wrap W y) wrappers removed where Y fits in W bits (FITS-P, as
     TERN-ALTERNATIVES') without stripping (wrap W (ash ...)), preserving (sext W (wrap W ...))"
    (dag-rewrite (lambda (x walk)
                   (cond ((and (eq (car x) 'sext) (eql (second x) w) (= (length x) 3))
                          (values x t))
                         ((and (eq (car x) 'wrap) (eql (second x) w) (= (length x) 3))
                          (let ((y (funcall walk (third x))))
                            (values (if (funcall fits-p y w) y `(wrap ,w ,y)) t)))
                         (t (values nil nil))))
                 e memo)))
