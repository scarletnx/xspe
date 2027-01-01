;;;; idiom.lisp - SUBLEQ's idioms: whole sequences of instructions done in one go, exactly.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; SUBLEQ programs build each operation from a few instructions ([MK2011]
;;;; section 3 and 4: "Z Z" a jump, "a Z; Z b; Z Z" an add, a counted loop
;;;; for a product). *SUBLEQ-IDIOMS* lists those sequences, and for each one
;;;; what it does to its cells as a whole. (M-idiom cpu room) for model M
;;;; tries them at the pc: when the cells there are one of them and its
;;;; conditions hold, it writes the result, moves the pc to the sequence's
;;;; end and gives the count of instructions the plain run would have taken
;;;; (0: none applies, or more than ROOM instructions). (M-run-idioms cpu
;;;; max) is M-run with them: the same results, the same counts. It tries
;;;; them where the run starts, where a jump lands and after an idiom: a
;;;; try at every pc costs more than the instructions it saves.
;;;;
;;;; An entry: (name :code INSNS [:pre ((var value) ...)] [:post ((var expr) ...)]
;;;;            [:pc var] [:loop (counter :body BODY-POST)] [:branch kinds] :insns N)
;;;;  - INSNS: (a b [c]) each, operand names; c omitted is the next
;;;;    instruction; :start is the sequence's first instruction, :end the one
;;;;    after its last.
;;;;  - Matching: each name is one address, every address in the memory
;;;;    (so none is the I/O address -1), all addresses different, none in
;;;;    the sequence's own cells (the code does not change itself). :pre's
;;;;    cells hold their values. A C that names an operand is not matched (a
;;;;    jump's target, which the idiom reads).
;;;;  - :post: the cells' new values (expressions over the old values: + -
;;;;    names, integers, wrapped to the word); cells not named keep theirs.
;;;;    The pc moves to :end, or to the value of :pc's operand.
;;;;  - :branch: the branch rules (:leq :lt) under which the entry holds.
;;;;
;;;; Proofs (tests/isa/subleq/idiom.lisp): the step rule is symexec'd from
;;;; the definsn (sem.lisp) and proved by SAT equal, for every model, to
;;;; "Mem[B] := Mem[B] - Mem[A] mod 2^W; pc := C if the result's branch
;;;; rule holds, else pc + 3". Each entry is then derived from that rule by
;;;; symbolic execution over linear forms mod 2^W (the cells' old values as
;;;; unknowns): every intermediate value is an exact polynomial identity,
;;;; and every branch either goes to the next instruction whichever way it
;;;; goes, or depends on a constant. No value is sampled.
;;;;
;;;; The loops. A loop entry's :code is one pass, its last instruction a
;;;; jump back to :start, one instruction before it the exit test
;;;; "one n :end" with Mem[one] = 1 ([MK2011] 4.5's "dec"). The proof
;;;; derives one pass: the body's :post on every cell, n := n - 1, and the
;;;; exit to :end exactly when s(n - 1) <= 0 (s: the word read as signed),
;;;; else the jump back with every :pre cell at its :pre value again. So by
;;;; induction on t, after t passes, b = b0 + t a and n = n0 - t (mod 2^W,
;;;; the body's other cells at their post values), and the loop exits after
;;;; the least t >= 1 with s(n0 - t) <= 0. That t, with s0 = s(n0) and
;;;; M = 2^(W-1) - 1:
;;;;   s0 >= 1:            t = s0, since n0 - t' for 1 <= t' < s0 is in [1, M]
;;;;                       and n0 - s0 = 0;
;;;;   -M <= s0 <= 0:      t = 1, since s0 - 1 is in [-M-1, -1], no wrap;
;;;;   s0 = -M - 1:        n0 - 1 wraps to M > 0, then the first case from M:
;;;;                       t = 1 + M = 2^(W-1).
;;;; The plain run takes INSNS t - 1 instructions (the last pass does not
;;;; jump back). LOOP-PASSES computes t; the entry applies only when the
;;;; count fits ROOM, else as many whole passes as fit (5 instructions each
;;;; for the product: no exit in them, the induction's t' < t), back at
;;;; :start. Loops hold under :leq alone (under :lt "Z Z" does not
;;;; jump), which the proof shows by refuting them on sn32.

(in-package :isa.subleq)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *subleq-idioms*
    '((mul :code ((a z) (z b) (z z) (one n :end) (z z :start))
       :pre ((z 0) (one 1)) :loop (n :post ((b (+ b a)) (z 0))) :branch (:leq) :insns 5)
      (count :code ((one n :end) (z z :start))
       :pre ((z 0) (one 1)) :loop (n :post ()) :branch (:leq) :insns 2)
      (move :code ((b b) (a z) (z b) (z z))
       :pre ((z 0)) :post ((b a) (z 0)) :branch (:leq :lt) :insns 4)
      (add :code ((a z) (z b) (z z))
       :pre ((z 0)) :post ((b (+ b a)) (z 0)) :branch (:leq :lt) :insns 3)
      (jump :code ((z z c))
       :pre ((z 0)) :post ((z 0)) :pc c :branch (:leq) :insns 1)
      (clear :code ((x x))
       :post ((x 0)) :branch (:leq :lt) :insns 1))
    "SUBLEQ's idioms, the longest first (the file's header)")

  (defun idiom-prop (e key) (getf (rest e) key))

  (defun idiom-operands (e)
    "the operand names of entry E, in first-use order, jump targets (a C that is a name) apart"
    (let ((names nil))
      (dolist (i (idiom-prop e :code))
        (dolist (x (list (first i) (second i)))
          (pushnew x names)))
      (nreverse names)))

  (defun idiom-targets (e)
    "the names E's code uses as a C only"
    (let ((ops (idiom-operands e)))
      (remove-duplicates
       (loop for i in (idiom-prop e :code)
             for c = (third i)
             when (and c (symbolp c) (not (keywordp c)) (not (member c ops))) collect c))))

  (defun idiom-for-branch-p (e kind) (member kind (idiom-prop e :branch)))

  (defun idiom-expr (x w)
    "an entry's value expression X as Lisp over the old values (variables of the names' own names)"
    (cond ((integerp x) `(wrap ,w ,x))
          ((symbolp x) x)
          (t `(wrap ,w (,(first x) ,@(mapcar (lambda (y) (idiom-expr y w)) (rest x))))))))

;; t, the passes of a loop from the counter's value N (the file's header)
(defmacro loop-passes (w n)
  (let ((m (1- (ash 1 (1- w)))))
    `(let ((s (sext ,w ,n)))
       (cond ((>= s 1) (wrap 64 s))
             ((>= s ,(- m)) 1)
             (t ,(1+ m))))))

;; the matcher of entry E for the model in scope, at PC with ROOM instructions left:
;; -> the instructions done, 0 when it does not apply
(defmacro idiom-try (e pc room &environment env)
  (let* ((w (static-value '(model-value :word) env))
         (code (idiom-prop e :code)) (n (length code))
         (ops (idiom-operands e)) (targets (idiom-targets e))
         (pre (idiom-prop e :pre)) (loop-spec (idiom-prop e :loop))
         (insns (idiom-prop e :insns))
         (checks nil) (binds nil))
    ;; the operands' addresses, then the cells' values
    (loop for i in code for k from 0
          do (loop for x in (list (first i) (second i) (third i)) for j from 0
                   for at = `(+ ,pc ,(+ (* 3 k) j))
                   do (cond ((and (= j 2) (null x)) (push `(= (cell ,at) (+ ,pc ,(* 3 (1+ k)))) checks))
                            ((eq x :start) (push `(= (cell ,at) ,pc) checks))
                            ((eq x :end) (push `(= (cell ,at) (+ ,pc ,(* 3 n))) checks))
                            ((assoc x binds) (push `(= (cell ,at) ,(cdr (assoc x binds))) checks))
                            (t (let ((v (gensym (symbol-name x))))
                                 (push (cons x v) binds)
                                 (push `(,v (cell ,at)) checks))))))
    (setq binds (nreverse binds) checks (nreverse checks))
    (let* ((addr (lambda (x) (cdr (assoc x binds))))
           (place-checks
             (append
              (mapcar (lambda (x) `(and (cell-ok-p ,(funcall addr x))
                                        (or (< ,(funcall addr x) ,pc) (>= ,(funcall addr x) (+ ,pc ,(* 3 n))))))
                      ops)
              (loop for (x . rest) on ops
                    append (mapcar (lambda (y) `(/= ,(funcall addr x) ,(funcall addr y))) rest))
              (mapcar (lambda (p) `(= (cell ,(funcall addr (first p))) (wrap ,w ,(second p)))) pre)))
           (olds (mapcar (lambda (x) `(,x (cell ,(funcall addr x)))) ops))
           (post (if loop-spec (getf (rest loop-spec) :post) (idiom-prop e :post)))
           (body
             (if loop-spec
                 (let ((cnt (first loop-spec)))
                   `(let* ((passes (loop-passes ,w ,cnt)) (whole (<= passes (floor (+ ,room 1) ,insns))))
                      ;; not all of them fit ROOM: as many whole passes as fit, back at :start
                      (unless whole (setq passes (floor ,room ,insns)))
                      (if (= passes 0)
                          0
                          (progn
                            ,@(mapcar (lambda (p)
                                        (destructuring-bind (var expr) p
                                          ;; a body's post b := b + a, so many passes: b + t a
                                          (if (and (consp expr) (eq (first expr) '+) (eq (second expr) var))
                                              `(set-cell ,(funcall addr var)
                                                         (wrap ,w (+ ,var (* passes ,(idiom-expr (third expr) w)))))
                                              `(set-cell ,(funcall addr var) ,(idiom-expr expr w)))))
                                      post)
                            (set-cell ,(funcall addr cnt) (wrap ,w (- ,cnt passes)))
                            (if whole
                                (progn (setf (subleq-pc cpu) (+ ,pc ,(* 3 n))) (- (* ,insns passes) 1))
                                (progn (setf (subleq-pc cpu) ,pc) (* ,insns passes)))))))
                 `(if (> ,insns ,room)
                    0
                   (progn
                    ,@(mapcar (lambda (p) `(set-cell ,(funcall addr (first p)) ,(idiom-expr (second p) w))) post)
                    (setf (subleq-pc cpu) ,(if (idiom-prop e :pc) (cell-of-target (idiom-prop e :pc) code pc) `(+ ,pc ,(* 3 n))))
                    ,insns)))))
      (declare (ignorable targets))
      ;; the checks in order: a LET* that falls to 0 at the first that fails
      (labels ((chain (cs)
                 (cond ((null cs)
                        `(if (and ,@place-checks)
                             (let ,olds
                               (declare (ignorable ,@ops))
                               ,body)
                             0))
                       ((and (consp (first cs)) (symbolp (first (first cs))) (not (member (first (first cs)) '(= /=))))
                        `(let (,(first cs)) ,(chain (rest cs))))
                       (t `(if ,(first cs) ,(chain (rest cs)) 0)))))
        `(the (unsigned-byte 64) ,(chain checks))))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun cell-of-target (name code pc)
    "the cell read for jump target NAME: its place in CODE"
    (loop for i in code for k from 0
          when (eq (third i) name) do (return `(cell (+ ,pc ,(+ (* 3 k) 2))))
          finally (error "idiom: no C names ~S" name))))

(defmacro define-subleq-idioms (m)
  (let* ((isa (subleq-model-isa m)) (kind (subleq-model-value m :branch))
         (idiom (subleq-sym m 'idiom)) (step (subleq-sym m 'step))
         (run (subleq-sym m 'run-idioms))
         (entries (remove-if-not (lambda (e) (idiom-for-branch-p e kind)) *subleq-idioms*)))
    `(progn
       (defun ,idiom (cpu room)
         ,(format nil "the first idiom of ~(~A~) at the pc that fits ROOM instructions -> the count done, 0: none" m)
         (declare (type subleq cpu) (type (unsigned-byte 64) room))
         (with-isa (,isa)
           (let ((pc (subleq-pc cpu)))
             (declare (type (unsigned-byte 64) pc))
             (if (or (negative-p pc) (not (cell-ok-p (+ pc 2))))
                 0
                 (let ((k 0))
                   (declare (type (unsigned-byte 64) k))
                   ,@(mapcar (lambda (e) `(when (= k 0) (setq k (idiom-try ,e pc room)))) entries)
                   k)))))
       (defun ,run (cpu max)
         ,(format nil "~(~A~)-run with the idioms: the same state, the same count" m)
         (declare (type subleq cpu) (type (unsigned-byte 64) max))
         (let ((n 0))
           (declare (type (unsigned-byte 64) n))
           (let ((fresh 1))
             (declare (type (unsigned-byte 8) fresh))
             (loop
               (when (or (/= (subleq-exc cpu) +exc-none+) (>= n max)) (return n))
               (let ((k (if (= fresh 1) (,idiom cpu (- max n)) 0)))
                 (declare (type (unsigned-byte 64) k))
                 (if (> k 0)
                     (setq n (+ n k))
                     (let ((pc (subleq-pc cpu)))
                       (declare (type (unsigned-byte 64) pc))
                       (,step cpu)
                       (when (= (subleq-exc cpu) +exc-none+) (setq n (1+ n)))
                       ;; where a jump went (or the run starts) an idiom may begin
                       (setq fresh (if (= (subleq-pc cpu) (+ pc 3)) 0 1)))))))))
       ',idiom)))

(defmacro define-subleq-idioms-all ()
  `(progn ,@(mapcar (lambda (m) `(define-subleq-idioms ,m)) (subleq-models))))
(define-subleq-idioms-all)
