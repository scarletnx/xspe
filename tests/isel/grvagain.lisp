;;;; grvagain.lisp - a compare whose negation is there too is read again (DEFINE-GRV-FUSE-AGAIN, src/core/grvpass.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The found rules make (bnot (ult a b)) the kind (ule b a) as a graph is built. Where (ult a b) is live as well, the pass before the
;;;; fusions may put the bnot back: here for two back ends of this test, EVEN, where all kinds cost 1 and band takes a bnot
;;;; for nothing, and LESS, where a compare costs 3. Small graphs that say where it does and where it does not, then random
;;;; ones: the same values, and a price that never goes up.

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *ga-compares* '("eq" "ne" "ult" "ule" "slt" "sle" "eq64" "ne64" "ult64" "ule64" "slt64" "sle64"))
  (defun ga-emit (plan x bind) (declare (ignore plan x bind)) nil)
  (defun ga-price (name compare) (if (member name *ga-compares* :test #'string=) compare 1))
  (defun ga-kinds (compare) (loop for (name) in (grv-kind-list) collect (list name (ga-price name compare) t)))
  (defparameter *ga-fusions* '((("band" 0 ("bnot" 1)) 1 t) (("band" ("bnot" 0) 1) 1 t))))

(defmacro ga-back-end (prefix compare)
  `(progn (define-grv-fuse-switches ,prefix ,*ga-fusions* ga-emit)
          (define-grv-fuse-again ,prefix ,(ga-kinds compare) ,*ga-fusions*)))
(ga-back-end even 1)
(ga-back-end less 3)

(defun ga-say (what ok) (format t "~A: ~:[FAIL~;ok~]~%" what ok))
(defun ga-kind (x) (first (nth (1- (aref *grv-kind* x)) (grv-kind-list))))
(defun ga-reads (x &rest nodes) (equal nodes (loop for k below (aref *grv-nargs* x) collect (grv-arg-of x k))))

(defun ga-fuse (back-end)
  (grv-dead)
  (if (eq back-end 'even)
      (grv-p-fuse even-fuse-match even-fuse-inner even-fuse-again)
      (grv-p-fuse less-fuse-match less-fuse-inner less-fuse-again)))

(defun ga-cost (compare)
  "what the graph costs: its live nodes that no fusion took"
  (loop for x below *grv-n* when (and (grv-live-p x) (= (aref *grv-p-absorbed* x) 0)) sum (ga-price (ga-kind x) compare)))

(defun ga-graph (make)
  "MAKE's nodes on two inputs a b -> its list; each of the first two is a value that is read"
  (grv-reset)
  (let* ((a (grv "input" :imm 0)) (b (grv "input" :imm 1)) (nodes (funcall make a b)) (s (grv "state0" :imm 0)))
    (loop for v in (subseq nodes 0 2) for k from 0
          do (setq s (grv-node (grv-kind "output") +grv-state+ k s
                               (if (= (aref *grv-type* v) +grv-bool+) (grv "select" v (grv "const" :imm (+ 5 k)) (grv "const" :imm 9)) v) 0 2)))
    (grv-root s)
    nodes))

;; the compare is read by a select; its negation too: the arms change places and the negation is gone
(destructuring-bind (one two c n) (ga-graph (lambda (a b)
                                              (let* ((c (grv "ult" a b)) (n (grv "bnot" c)))
                                                (list (grv "select" c a b) (grv "select" n (grv "add" a b) b) c n))))
  (ga-say "a rule makes the negation a compare" (equal (ga-kind n) "ule"))
  (ga-fuse 'even)
  (ga-say "a select takes the negation at its place" (and (ga-reads two c (grv-arg-of two 1) (grv "add" (grv-arg-of one 1) (grv-arg-of one 2)))
                                                          (not (grv-live-p n)))))

;; band takes it by a fusion, bor does not: for a back end where a compare costs what a bnot does, only the first is worth it
(flet ((logic (kind)
         (ga-graph (lambda (a b)
                     (let* ((p (grv "eq" a (grv "const" :imm 7))) (c (grv "slt" a b)) (n (grv "bnot" c)))
                       (list (grv "select" c a b)
                             (if (eq kind :and) (grv "band" p n) (grv "bor" p n)) c n))))))
  (destructuring-bind (one two c n) (logic :and)
    (declare (ignore one))
    (ga-fuse 'even)
    (ga-say "a band takes it by a fusion" (and (equal (ga-kind n) "bnot") (ga-reads n c) (= (aref *grv-p-absorbed* n) 1) (/= (aref *grv-p-fuse* two) 0))))
  (destructuring-bind (one two c n) (logic :or)
    (declare (ignore one two c))
    (ga-fuse 'even)
    (ga-say "a bor does not, and the compare stays" (equal (ga-kind n) "sle")))
  (destructuring-bind (one two c n) (logic :or)
    (declare (ignore one two))
    (ga-fuse 'less)
    (ga-say "where a compare costs more, it is a bnot" (and (equal (ga-kind n) "bnot") (ga-reads n c)))))

;; a rule takes it for nothing only where it makes the reader's own kind: another kind has another price
(let ((core::*grv-rules* '(("select" (("bnot" c) a b) (:node "select" c b a) nil) ("band" (("bnot" a) b) (:node "ult" a b) nil))))
  (ga-say "a rule that makes another kind is not for nothing" (equal (nth-value 1 (core::grv-p-again-in-place '("bnot") 'z)) '(("select" 0)))))

;; the compare is in one arm and its negation in the other: neither reads the other's
(flet ((arms (outside)
         (grv-reset)
         (let* ((a (grv "input" :imm 0)) (b (grv "input" :imm 1)) (s (grv "state0" :imm 0)) (n 0) (c (if outside (grv "ult" a b) 0)) (g 0)
                (then (grv-region-open)))
           (grv-stage 0 (grv "select" (grv "ult" a b) a (grv "const" :imm 3)))
           (grv-region-close then 1)
           (let ((else (grv-region-open)))
             (setq n (grv "ule" b a))
             (grv-stage 0 (grv "select" n b (grv "const" :imm 4)))
             (grv-region-close else 1)
             (setq g (grv-gamma (grv "eq" a (grv "const" :imm 1)) then else)))
           (setq s (grv-node (grv-kind "output") +grv-state+ 0 s (grv-out g 0 +grv-u32+) 0 2))
           (when outside (setq s (grv-node (grv-kind "output") +grv-state+ 1 s (grv "select" c a b) 0 2)))
           (grv-root s)
           n)))
  (let ((n (arms nil))) (ga-fuse 'less) (ga-say "not from the other arm" (equal (ga-kind n) "ule")))
  (let ((n (arms t))) (ga-fuse 'less) (ga-say "from outside the arm" (equal (ga-kind n) "bnot"))))

;; random graphs in which many a compare has its negation: the same values, and never a higher price
(push (lambda ()
        (let* ((c (gz-bool)) (n (grv "bnot" c)))
          (push (grv "select" c (gz-u32) (gz-u32)) *gz-32*)
          (case (gz-random 4)
            (0 (push n *gz-b*))
            (1 (push (grv "select" n (gz-u32) (gz-u32)) *gz-32*))
            (2 (push (grv "band" n (gz-bool)) *gz-b*))
            (t (push (grv "band" (gz-bool) n) *gz-b*)))))
      *gz-more*)

(defun ga-frame (seed set)
  (let ((f (make-array 8192 :element-type 'u32 :initial-element 0)))
    (setq *gz-seed* (+ 77 (* seed 31) set))
    (setf (aref f +gf-ctl+) 255 (aref f (+ +gf-ctl+ 1)) 255)
    (dotimes (k 3) (dotimes (l 8) (setf (aref f (+ +gf-in+ (* 8 k) l)) (wrap 32 (if (= set 0) (gz-random 64) (gz-number))))))
    f))

(dolist (back-end '(even less))
  (let ((bk (make-array 4096 :element-type 'u32 :initial-element 0)) (compare (if (eq back-end 'even) 1 3)) (full 0) (wrong nil) (dearer nil)
        (before 0) (after 0) (changed 0))
    (dotimes (seed 100)
      (gz-graph seed)
      (if (= *grv-full* 1)
          (incf full)
          (let ((f1 (loop for s below 4 collect (ga-frame seed s))) (f2 (loop for s below 4 collect (ga-frame seed s))) (c1 0) (c2 0))
            (grv-dead)
            (dolist (f f1) (grvrun f bk))
            (if (eq back-end 'even) (grv-p-fuse even-fuse-match even-fuse-inner) (grv-p-fuse less-fuse-match less-fuse-inner))
            (setq c1 (ga-cost compare))
            (ga-fuse back-end)
            (setq c2 (ga-cost compare))
            (incf before c1) (incf after c2)
            (when (/= c1 c2) (incf changed))
            (when (> c2 c1) (push seed dearer))
            (dolist (f f2) (grvrun f bk))
            (unless (loop for a in f1 for b in f2 always (loop for i from +gf-out+ below (+ +gf-out+ 48) always (= (aref a i) (aref b i))))
              (push seed wrong)))))
    (format t "~(~A~): ~D random graphs, ~D too large, ~D of them cheaper, all together ~D before and ~D after~%"
            back-end 100 full changed before after)
    (ga-say "  the same values" (null wrong))
    (ga-say "  none dearer" (null dearer))))
