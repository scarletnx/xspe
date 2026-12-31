;;;; grvfind.lisp - the search for rules of grv's switch (src/core/grvfind.lisp): it finds the rules that a hand wrote, under any names of the leaves, keeps none that the proof refuses, and GRV-NODE applies them.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The oracle is what grvpass.lisp had by hand before the search (#6028): the negation of an integer comparison is the
;;;; opposite one. The build's own found rules are loaded here too (XSPE_GRV_FOUND), so the search gets the list without them.

(in-package :isel)

(defparameter *gft-oracle*
  '(("bnot" (("eq" a b)) (:node "ne" a b))
    ("bnot" (("ne" a b)) (:node "eq" a b))
    ("bnot" (("ult" a b)) (:node "ule" b a))
    ("bnot" (("ule" a b)) (:node "ult" b a))
    ("bnot" (("slt" a b)) (:node "sle" b a))
    ("bnot" (("sle" a b)) (:node "slt" b a))
    ("bnot" (("eq64" x y)) (:node "ne64" x y))
    ("bnot" (("ne64" x y)) (:node "eq64" x y))
    ("bnot" (("ult64" x y)) (:node "ule64" y x))
    ("bnot" (("ule64" x y)) (:node "ult64" y x))
    ("bnot" (("slt64" x y)) (:node "sle64" y x))
    ("bnot" (("sle64" x y)) (:node "slt64" y x)))
  "the rules by hand, their leaves named as the search names them")

(defun gft-say (label ok) (format t "~A: ~D~%" label (if ok 1 0)))

(defun gft-canon (rule)
  "RULE without its leaves' names, the operands of an equality, which is symmetric, in one order"
  (destructuring-bind (kind pattern (node made . args)) (core:grv-find-canon rule)
    (list kind pattern
          (list* node made (if (member made '("eq" "ne" "eq64" "ne64") :test #'string=) (sort (copy-list args) #'< :key #'second)
                               args)))))

(defun gft-find (&rest more)
  "the search as the build runs it, but for MORE; without the found rules in what is known"
  (multiple-value-bind (rules how)
      (apply #'core:grv-find-rules
             (append more (list :prove (lambda (r) (grv-prove-nested-rule r t)) :value #'grv-eval-rule-expr
                                :samples *grv-fuse-samples*
                                :rules (remove-if (lambda (r) (member (subseq r 0 3) core:*grv-found* :test #'equal))
                                                  (grv-rule-list)))))
    (values rules how)))

(defun gft-compare (label found)
  (multiple-value-bind (again missed new) (core:grv-find-compare found *gft-oracle*)
    (format t "~A: found again ~D, missed ~D, new ~D~%" label (length again) (length missed) (length new))
    (dolist (r missed) (format t "  missed ~S~%" r))
    (dolist (r new) (format t "  new ~S~%" r))))

;; 1. the whole set, held against the oracle; and what the build wrote is what is found here
(multiple-value-bind (found how) (gft-find)
  (gft-compare "the build's search" found)
  (format t "  ~(~{~A ~D~^, ~}~)~%" how)
  (gft-say "the build's file has the same rules" (equal found core:*grv-found*)))

;; 2. the comparison names what is missing: without the 64-bit kinds half of them are
(gft-compare "without the 64-bit kinds"
             (gft-find :kinds (remove-if (lambda (k) (member :u64 (grv-kind-prop k :okinds)))
                                         (core:grv-find-kinds core:*grv-find-outer*))))

;; 3. with its own rules known the search has nothing to add
(multiple-value-bind (found how) (gft-find :rules (grv-rule-list))
  (gft-say "nothing found twice" (and (null found) (= (getf how :known) (1+ (length *gft-oracle*))))))

;; 4. alpha-equivalence: other names of the leaves, in another order, give the same rules
(let ((other (gft-find :leaves '((:u32 c a b) (:bool r p q) (:u64 z x y)))))
  (gft-say "the leaves' names do not matter"
           (and (not (equal other (gft-find))) (equal (mapcar #'gft-canon other) (mapcar #'gft-canon *gft-oracle*)))))

;; 5. symmetry: equality's class has the swap once it is proved, an order's has not; the negation's class has its operand's
(let ((eg (core:make-sleg)))
  (flet ((app (term) (core:sleg-add-expr eg term))
         (order (term) (core:sleg-group-order (core:sleg-class-group (core:sleg-class-of eg (core:sleg-add-expr eg term))))))
    (app '(core::|bnot| (core::|eq| a b)))
    (app '(core::|bnot| (core::|ult| a b)))
    (core:sleg-union eg (app '(core::|eq| a b)) (app '(core::|eq| b a)))
    (core:sleg-saturate eg nil)
    (gft-say "eq is symmetric, ult is not"
             (and (= (order '(core::|eq| a b)) 2) (= (order '(core::|bnot| (core::|eq| a b))) 2)
                  (= (order '(core::|ult| a b)) 1) (= (order '(core::|bnot| (core::|ult| a b))) 1)))
    (gft-say "one class whatever the names, its slots told apart"
             (and (core:sleg-equiv-p eg (app '(core::|bnot| (core::|eq| a b))) (app '(core::|bnot| (core::|eq| b a))))
                  (= (core:sleg-app-id (app '(core::|ult| a b))) (core:sleg-app-id (app '(core::|ult| b a))))
                  (not (core:sleg-equiv-p eg (app '(core::|ult| a b)) (app '(core::|ult| b a))))))))

;; 6. a planted false rule: the proof refuses it
(let ((false-rule '("bnot" (("ult" a b)) (:node "ult" b a))))
  (gft-say "the false rule is refused" (null (grv-prove-nested-rule false-rule t)))
  (gft-say "and the true one beside it is not" (grv-prove-nested-rule '("bnot" (("ult" a b)) (:node "ule" b a)) t)))

;; 7. two samples let false candidates through to the proof: it refuses them, and the rules are the same
(multiple-value-bind (found how) (gft-find :samples (subseq *grv-fuse-samples* 0 2))
  (gft-say "false candidates are refused, the rules stay" (and (> (getf how :refused) 0) (equal found (gft-find)))))

;; 8. a prover that believes everything is caught by the comparison
(gft-say "without the proof the comparison shows it"
         (multiple-value-bind (again missed new)
             (core:grv-find-compare (gft-find :samples (subseq *grv-fuse-samples* 0 2) :prove (constantly t)) *gft-oracle*)
           (declare (ignore again))
           (or missed new)))

;; 9. prices: where the made kind costs more than what it takes away a back end is refused, and where it has no plan for it
(flet ((dearer (plans) (mapcar #'rest (core:grv-found-dearer plans))))
  (format t "dearer: cheaper ~S, even ~S, dearer ~S, no plan ~S, no price for the pattern ~S~%"
          (dearer '(("bnot" 1 nil) ("ult" 3 nil) ("ule" 3 nil))) (dearer '(("bnot" 0 nil) ("ult" 3 nil) ("ule" 3 nil)))
          (dearer '(("bnot" 1 nil) ("ult" 3 nil) ("ule" 5 nil))) (dearer '(("bnot" 1 nil) ("ult" 3 nil)))
          (dearer '(("ult" 3 nil)))))
;; and where the inner node is read elsewhere too it stays, so that the made one is paid against the outer one alone. A back end that
;; fuses mends that once the uses are known (isel_grvagain); one that does not is refused (isel_grvfind_dearer)
(flet ((twice (plans) (mapcar #'rest (core:grv-found-dearer plans t))))
  (format t "read twice: even ~S, dearer ~S, no price for the pattern ~S~%"
          (twice '(("bnot" 3 nil) ("ult" 3 nil) ("ule" 3 nil))) (twice '(("bnot" 1 nil) ("ult" 3 nil) ("ule" 3 nil)))
          (twice '(("bnot" 1 nil)))))

;; 10. what a back end needs no fused form of
(gft-say "a found rule takes the fusion's place" (core:grv-rules-take-p '("bnot" ("ult" 0 1))))
(gft-say "and only that one's" (not (core:grv-rules-take-p '("select" ("ult" 0 1) 0 1))))

;; 11. at run time: a graph that no pass has seen has the opposite comparison and no negation
(defmacro gft-made (kind opposite a b swap)
  `(let ((x (grv "bnot" (grv ,kind ,a ,b))))
     (declare (type u32 x))
     (and (= (aref *grv-kind* x) (grv-kind ,opposite))
          (= (grv-arg-of x 0) ,(if swap b a)) (= (grv-arg-of x 1) ,(if swap a b)))))

(defun gft-run ()
  (grv-reset)
  (let* ((a (grv "input" :imm 0)) (b (grv "input" :imm 1)) (c (grv "pack64" a b)) (d (grv "pack64" b a)))
    (declare (type u32 a b c d))
    (gft-say "run time, 32 bits" (and (gft-made "eq" "ne" a b nil) (gft-made "ne" "eq" a b nil)
                                      (gft-made "ult" "ule" a b t) (gft-made "ule" "ult" a b t)
                                      (gft-made "slt" "sle" a b t) (gft-made "sle" "slt" a b t)))
    (gft-say "run time, 64 bits" (and (gft-made "eq64" "ne64" c d nil) (gft-made "ne64" "eq64" c d nil)
                                      (gft-made "ult64" "ule64" c d t) (gft-made "ule64" "ult64" c d t)
                                      (gft-made "slt64" "sle64" c d t) (gft-made "sle64" "slt64" c d t)))
    ;; a float comparison has no opposite: with a NaN both are false
    (let ((x (grv "bnot" (grv "flt" a b))))
      (declare (type u32 x))
      (gft-say "a float comparison keeps its negation" (= (aref *grv-kind* x) (grv-kind "bnot"))))))
(gft-run)
