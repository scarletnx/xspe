;;;; dagchain.lisp - a chain of bindings read as a DAG: canon, symexec and the static fold share it.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; CHN (added to tests/core/nisa.lisp's test ISA at opcode 1111, which it leaves free) binds 24 values,
;;;; each the sum of the one before with itself, and tests the last: a series as the VU's EFU describes
;;;; its functions (src/isa/vu/micro.lisp). As a tree its value has about 2^24 nodes; each step below
;;;; keeps it a DAG of about 24:
;;;;  - core LET-INLINE shares each bound value where it is read;
;;;;  - SYMEXEC takes the test on it to a guard (FOLD-TEST substitutes the assumptions with
;;;;    core SUBLIS-SHARED);
;;;;  - STATIC-FOLD walks each form once.
;;;; Before, each of these copied the tree and filled the cons container.
;;;;
;;;; What reads a whole expression, in core, in the search and in the prover, asks each shared form once: a chain of
;;;; 60 values, each read twice (2^60 nodes as a tree), is read here by each of them, and what it asks is counted. The
;;;; R5900's MADD.S has 39 and 468 million nodes as trees and some hundred shared forms.

(in-package :core)

(defmacro def-chn ()
  (let ((names (loop for i from 1 to 24 collect (intern (format nil "A~D" i)))))
    `(definsn nrm chn "1111 rd:3 ra:3 ..0110"
       (let* ((,(first names) (wrap 32 (+ (reg gpr ra) (reg gpr ra))))
              ,@(loop for (p n) on names while n collect `(,n (wrap 32 (+ ,p ,p)))))
         (if (= ,(car (last names)) 0) (set-reg gpr rd 1) (set-reg gpr rd ,(car (last names))))))))

(def-chn)

;; CHS: each value read twice, each read written apart, a sum with its constant first (+ 1 a): SIMP writes each
;; anew, constant last, and its shallow hash-consing (core's MAKE-HCONS, #2959) gives the two reads one form
(defmacro def-chs ()
  (let ((names (loop for i from 1 to 24 collect (intern (format nil "B~D" i)))))
    `(definsn nrm chs "1111 rd:3 ra:3 ..0111"
       (let* ((,(first names) (wrap 32 (+ 1 (reg gpr ra))))
              ,@(loop for (p n) on names while n collect `(,n (wrap 32 (logand (+ 1 ,p) (logior 3 (+ 1 ,p)))))))
         (if (= ,(car (last names)) 0) (set-reg gpr rd 1) (set-reg gpr rd ,(car (last names))))))))

(def-chs)

(in-package :isel)

(defun chn-dag-size (x)
  (let ((h (make-hash-table :test 'eq)))
    (labels ((w (y) (when (and (consp y) (not (gethash y h))) (setf (gethash y h) t) (w (car y)) (w (cdr y)))))
      (w x))
    (hash-table-count h)))

;; with what a search keeps of its readers' answers (SEARCH-VARIANTS)
(dolist (name '(core::chn core::chs))
(with-search-memos
(let* ((insn (find-insn 'core::nrm name))
       (*field-widths* (guest-field-widths 'core::nrm insn))
       (*pure-fns* (guest-readers 'core::nrm))
       (*static-test-p* #'static-p)
       (canon (insn-canon insn)))
  (format t "~(~A~): let-inline ~:[over~;at most~] 400 conses~%" name (<= (chn-dag-size (let-inline canon)) 400))
  (let* ((*assume* (guest-assumptions insn))
         (*static-guards* nil)
         (writes (symexec canon)))
    (format t "  symexec: writes ~S, ~:[over~;at most~] 400 conses~%" (mapcar #'car writes) (<= (chn-dag-size writes) 400))
    (format t "  static-fold: ~:[over~;at most~] 400 conses~%"
            (<= (chn-dag-size (static-fold (cdr (first writes)))) 400))))))

;; DAG-COVER (core's dag.lisp, #2949): the chain of CHS's values, each read twice, covered by a cover that
;; reads its expression as a tree (TOY-COVER: a leaf, or a host op of the operator over its operands' plans).
;; Its shared forms are temporaries: the cover is called once for each, and the plan as SSA (WRITES-SSA) has
;; one host op for each form of the DAG, none twice.
(let* ((calls 0)
       (x (let ((v '(:reg ra))) (dotimes (i 24 v) (setq v (list 'logand v (list 'logior 3 v))))))
       (toy-cover (lambda (e k)
                    (incf calls)
                    (labels ((cv (y) (if (or (atom y) (keywordp (car y)))
                                         (list :leaf y)
                                         (list* :op (car y) k (mapcar (lambda (z) (declare (ignore z)) k) (cdr y))
                                                (mapcar #'cv (cdr y))))))
                      (values 1 (cv e))))))
  (multiple-value-bind (c plan how)
      (dag-cover x :i64 toy-cover (lambda (y) (not (keywordp (car y))))
                 (lambda (y k) (declare (ignore y)) (list :call-result (list '%dag k) 64)))
    (let ((ssa (plan-ssa plan)))
      (format t "dag-cover: tree ~:[at most~;over~] 50000 forms, ~:[no plan~;a plan~] (~S), ~D covers, ~D host ops~%"
              (> (dag-tree-size x 50001) 50000) c how calls (count-if (lambda (i) (member (second i) '(logand logior))) ssa)))))

;; does a plan hold an operation that reads the host's float mode? A chain of 60 host ops, each reading the one before
;; twice (2^60 as a tree), is asked once for each op (but the first few dozen: DAG-SOME), with an op that reads it at its
;; end and with none
(dolist (last '(add mode-add))
  (let ((asked 0) (p (list :op last :i64 '(:i64) '(:leaf (:reg ra)))))
    (dotimes (i 60) (setq p (list :op 'logand :i64 '(:i64 :i64) p p)))
    (let ((r (writes-read-host-mode-p (list (cons '(:reg rd) p) (cons '(:reg rb) p))
                                      (list :mode-op-p (lambda (op) (incf asked) (eq op 'mode-add))))))
      (format t "writes-read-host-mode-p, ~(~A~) at the end: ~S, ~D asked~%" last r asked))))

;; DAG-PLAN-FILL keeps a plan the cover gave as a DAG one: a chain of 24 host ops, each reading the one
;; before twice (2^24 nodes as a tree), filled at its leaves, stays some 100 conses.
(let ((p '(:leaf (:reg ra))))
  (dotimes (i 24) (setq p (list :op 'logand :i64 '(:i64 :i64) p p)))
  (format t "dag-plan-fill: a shared plan ~:[unfolds~;stays shared~]~%"
          (<= (chn-dag-size (dag-plan-fill p :i64 (lambda (x k) (declare (ignore x k)) nil))) 400)))

;; DAG-REPLACE writes a form anew wherever a chain of 24 values holds it, each read twice, and leaves the chain a DAG;
;; FN is asked once for each form up to the one it takes.
(let ((x '(mark (:reg ra))) (asked 0))
  (dotimes (i 24) (setq x (list 'logand (list 'logior 3 x) x)))
  (multiple-value-bind (new more) (dag-replace (lambda (y) (incf asked) (and (eq (car y) 'mark) (list '(taken) 'more))) x)
    (format t "dag-replace: ~:[over~;at most~] 400 conses, ~:[the form is left~;the form is gone~], more ~S, ~D forms asked~%"
            (<= (chn-dag-size new) 400) (not (dag-mentions-p new (let ((h (make-hash-table :test 'equal))) (setf (gethash '(mark (:reg ra)) h) t) h)))
            more asked)
    (format t "  a form not there: ~S~%" (dag-replace (lambda (y) (and (eq (car y) 'none) (list '(taken)))) new))))

;; COND-AS-IF: a clause that is its test alone gives what the test gives, as COND does.
(format t "cond-as-if: ~S, a clause of its test alone ~S~%" (cond-as-if '(cond ((= a 1) 2) (t 3)))
        (cond-as-if '(cond ((= a 1)) (t (= b 2)))))

;; SEED-FOLD and COND-AS-IF on a chain of 24 values, each read twice, leave it a DAG, and one with nothing to fold as it is.
(let ((x '(logior (bit-field (:slot fpscr) 0 2) (cond ((= a 1) 2) (t 3)))) (seeds '((fpscr 0 2 1))))
  (dotimes (i 24) (setq x (list 'logand (list 'logior 3 x) x)))
  (let* ((folded (seed-fold x seeds)) (ifs (cond-as-if folded)))
    (format t "seed-fold: ~:[over~;at most~] 400 conses, ~:[the field is left~;the field is gone~], ~:[another~;the same~] form again~%"
            (<= (chn-dag-size folded) 400) (not (mentions-p folded '(fpscr))) (eq folded (seed-fold folded seeds)))
    (format t "cond-as-if: ~:[over~;at most~] 400 conses, ~:[a COND is left~;no COND is left~], ~:[another~;the same~] form again~%"
            (<= (chn-dag-size ifs) 400) (not (mentions-p ifs '(cond))) (eq ifs (cond-as-if ifs)))))

;; Each reader of a whole form on a chain of 60 values, 2^60 nodes as a tree and 241 forms: what it gives, and how often it
;; asked what it asks of a form, where that can be counted.
(defun chain-60 (leaf &optional (one 1))
  (let ((v leaf)) (dotimes (i 60 v) (setq v `(wrap 32 (logxor ,v (+ (ash ,v 1) ,one)))))))

(let* ((asked 0) (x (chain-60 '(:reg ra))) (undefined (chain-60 '(core::undefined 32))) (divided (chain-60 '(floor (:reg ra) (:reg rb))))
       (count (lambda (v) (lambda (y) (declare (ignore y)) (incf asked) v))))
  (flet ((show (what value) (format t "~A: ~S, ~D asked~%" what value asked) (setq asked 0)))
    (show "dag-some" (dag-some (funcall count nil) x))
    (let ((seen (make-hash-table :test 'eq)))
      (dag-some (funcall count nil) x seen)
      (setq asked 0)
      (show "dag-some, again with its table" (dag-some (funcall count nil) x seen)))
    (show "dag-some, nothing below the first" (dag-some (lambda (y) (declare (ignore y)) (incf asked) (values nil t)) x))
    (let ((*uwidth-leaf* (funcall count 64))) (show "engine-leaves-p" (engine-leaves-p x)))
    (let ((*uwidth-leaf* (funcall count 128))) (show "engine-leaves-p of a wide register" (engine-leaves-p x)))
    (show "image-leaves" (chn-dag-size (image-leaves x (funcall count '(:reg rb)))))
    (show "abstract-pure-calls" (length (third (multiple-value-list (core::abstract-pure-calls x x (funcall count nil))))))
    (show "port-unstatic" (chn-dag-size (port-unstatic (chain-60 '(:static (= ra 0) 1 (:reg ra))))))
    (show "expr-undefined-p" (list (and (core::expr-undefined-p x) t) (and (core::expr-undefined-p undefined) t)))
    (show "division-form-p" (list (and (core::division-form-p x) t) (and (core::division-form-p divided) t)))
    (show "expr-undef-to-zero" (let ((v '(core::undefined 32)))
                                 (dotimes (i 60) (setq v `(logior (ash ,v 1) (if (= ra 0) ,v 1))))
                                 (let ((z (core::expr-undef-to-zero v))) (list (chn-dag-size z) (and (core::expr-undefined-p z) t)))))
    (show "mentions-form-p" (list (and (core::mentions-form-p x '(:reg rb)) t) (and (core::mentions-form-p x '(:reg ra)) t)))
    (show "poly-subst-raw" (let ((y (poly-subst-raw `(let ((q ,x)) (+ q q)) nil))) (list (eq (second y) (third y)) (eq (second y) x))))))

;; PROVE-SAME blasts a closed form once (KEPT-ON-PATH), and its own steps before it are readers as those above
(flet ((shown (what a b) (format t "~A: ~(~A~)~%" what (car (prove-same a b :fields '((ra . 5)))))))
  (shown "the chain and itself written apart" (chain-60 '(:reg ra)) (chain-60 '(:reg ra)))
  (shown "the chain and one of other spellings" (chain-60 '(:reg ra))
         (let ((v '(:reg ra))) (dotimes (i 60 v) (setq v `(wrap 32 (logxor (- (+ ,v ,v) -1) ,v))))))
  (shown "the chain and one of another start" (chain-60 '(wrap 32 (:reg ra))) (chain-60 '(wrap 16 (:reg ra)))))

;; PROVE-SAME looks for a call of a function it does not know in each side as a form: a plan's whole value may be one, and
;; the guest's an atom beside it
(defpackage :dagchain-guest (:use))
(defun dagchain-guest::odd-of (x) (logior (* 2 x) 1))
(flet ((shown (what a b) (format t "~A: ~(~S~)~%" what (car (prove-same a b :fields '((ra . 5)))))))
  (shown "a constant and a call" 7 '(dagchain-guest::odd-of (:reg ra)))
  (shown "a call and a constant" '(dagchain-guest::odd-of (:reg ra)) 7)
  (shown "a call and itself" '(dagchain-guest::odd-of (:reg ra)) (list 'dagchain-guest::odd-of (list :reg 'ra))))

(let ((table (make-hash-table :test 'eq)) (made 0) (x '(f)) (y '(g)))
  (labels ((kept (form key path asks &optional inner)
             (let ((core::*path-asked* nil))
               (let ((v (core::kept-on-path table form key path
                                            (lambda ()
                                              (when inner (funcall inner))
                                              (when asks (setq core::*path-asked* asks))
                                              (incf made)))))
                 (list v core::*path-asked*)))))
    (format t "kept-on-path: ~S ~S, another key ~S~%" (kept x '(8) 1 nil) (kept x '(8) 2 nil) (kept x '(16) 1 nil))
    (format t "  one that asked its path: ~S ~S, on another ~S~%" (kept x '(24) 1 :path) (kept x '(24) 1 :path) (kept x '(24) 2 :path))
    (format t "  one that is new each time: ~S ~S~%" (kept x '(32) 1 :new) (kept x '(32) 1 :new))
    ;; what a form asks, the form that reads it asks too, also where its answer was kept
    (format t "  a form over one that asked: ~S~%"
            (second (kept y '(8) 1 nil (lambda () (core::kept-on-path table x '(24) 1 (lambda () (error "it was kept")))))))))

;; a product on each side beside a sum of doubles: by congruence of the products (*PROVE-MUL-MEMO*), no multiplier is asked
;; about. Where the two registers are one, the factors are equal only by that, and two multipliers are past the budget
(let* ((a '(logior 8388608 (wrap 23 (:reg ra)))) (b '(logior 8388608 (wrap 23 (:reg rb))))
       (sum '(fadd :f64 :rne (ash (wrap 11 (:reg ra)) 45) (ash (wrap 11 (:reg rb)) 45)))
       (*prove-budget* 20000))
  (flet ((shown (what assume x y)
           (format t "~A: ~(~A~)~%" what
                   (car (prove-same `(wrap 64 (logxor ,sum (* ,a ,b))) `(wrap 64 (logxor ,sum (* ,x ,y)))
                                    :fields '((ra . 5) (rb . 5)) :assume assume)))))
    (shown "a product beside a sum of doubles, its factors changed over" nil b a)
    (shown "the square of one of them, where they are one register" '(= ra rb) b b)
    (shown "the square of one of them" nil b b)))

;; a temporary of the shared cover (COVER-SHARED) keeps the two facts its reader's tile asks for: its width as a range, and in
;; its name the low bits that are 0 (a double's sign, which stands beside its exponent and significand)
(let ((*uwidth-leaf* (lambda (x) (and (eq (car x) :call-result) (third x)))))
  (flet ((facts (x) (list (low-zero-bits x) (multiple-value-list (double-facts x)) (multiple-value-list (const-range x)))))
    (format t "a temporary of 64 bits: ~S~%  whose low 63 are 0: ~S~%  of 11 bits: ~S~%" (facts '(:call-result (%dag 1) 64))
            (facts '(:call-result (%dag 1 63) 64)) (facts '(:call-result (%dag 1) 11)))))
