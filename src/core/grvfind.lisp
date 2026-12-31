;;;; grvfind.lisp - build time: the search that finds rules of grv.lisp's switch in the slotted e-graph (sleg.lisp), each proved.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A rule that says that one node does what two do is not written by hand: it is found here when the kit is built
;;;; (docs/isel.md, "The rules of grv, found"; #6028). What is searched is a set of outer kinds (*GRV-FIND-OUTER*), each with an
;;;; operand made by every integer kind of that operand's type:
;;;;
;;;;   1. the terms: each kind on leaves that differ, and each outer kind on such a node. A class of the e-graph is the same class
;;;;      under every renaming of its slots, so (ult a b) stands for (ult b a) too, and one term a kind is enough.
;;;;   2. the rules that are known (DEFGRV-RULE's that are equalities) run to their end: what they find already is not found again.
;;;;   3. a term and one before it, under each renaming that keeps the leaves' types, whose values agree on every sample are a
;;;;      candidate. The e-graph drops the ones that follow from what is proved (congruence: bnot of (eq b a) once (eq a b) =
;;;;      (eq b a) is); the others are proved or refused, and one proved is a union. A term with itself under a renaming is a
;;;;      symmetry of its class.
;;;;   4. from the class of each two-node term the cheapest term is read back. Cheaper than the term is a rule.
;;;;
;;;; This file names no prover: PROVE is the caller's (rule -> true when it holds for all values; cmake/grvfind.lisp gives
;;;; grvrules.lisp's, SAT), as is VALUE (term, ((leaf . value) ...) -> its value), so that core stays below isel.
;;;;
;;;; A term is written as a rule's pattern is: a leaf a symbol, a constant an integer, a node (kind operand ...).
;;;;
;;;; Build time only: loaded after sleg.lisp (XSPE_CORE_SLEG) and grv.lisp by the step that writes the rules
;;;; (cmake/grvfound.cmake); no kit has it.

(in-package :core)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(*grv-find-outer* *grv-find-leaves* grv-find-kinds grv-find-terms grv-find-rules grv-find-canon grv-find-compare
            grv-find-price grv-write-found-rules))

  (defparameter *grv-find-outer* '("bnot") "the outer kinds of the two-node terms whose rules are searched")

  (defparameter *grv-find-leaves* '((:u32 a b c) (:bool p q r) (:u64 x y z)) "the names of the leaves of each type")

  (defun grv-find-undefined-p (form)
    (or (eq form 'undefined-behavior) (and (consp form) (some #'grv-find-undefined-p form))))

  (defun grv-find-kinds (outer)
    "the kinds that are searched with those of OUTER: they give a type that one of OUTER gives or takes, have a meaning for all
     values of their operands, and are no float (a NaN's comparison is not the negation of its opposite, and the proof has no
     IEEE primitives)"
    (let ((types (loop for o in outer append (cons (grv-kind-prop o :type) (grv-kind-prop o :okinds)))))
      (loop for (name . k) in (grv-kind-list)
            when (and (getf k :fold) (getf k :params) (not (getf k :float)) (member (getf k :type) types)
                      (not (grv-find-undefined-p (getf k :body))))
              collect name)))

  (defun grv-find-node (kind leaves &optional used)
    "KIND on leaves of its operands' types that differ from each other and from USED"
    (let ((taken used))
      (cons kind (loop for type in (grv-kind-prop kind :okinds)
                       collect (let ((leaf (find-if-not (lambda (x) (member x taken)) (rest (assoc type leaves)))))
                                 (unless leaf (error "grvfind: ~A needs more leaves of the type ~S than ~S" kind type leaves))
                                 (push leaf taken)
                                 leaf)))))

  (defun grv-find-terms (outer kinds leaves)
    "each of KINDS on leaves, then each kind of OUTER with one operand such a node and the others leaves"
    (append (loop for k in kinds collect (grv-find-node k leaves))
            (loop for o in outer
                  append (loop for type in (grv-kind-prop o :okinds) for i from 0
                               append (loop for k in kinds
                                            when (eq (grv-kind-prop k :type) type)
                                              collect (let* ((inner (grv-find-node k leaves))
                                                             (term (grv-find-node o leaves (rest inner))))
                                                        (setf (nth (1+ i) term) inner)
                                                        term))))))

  (defun grv-find-term-leaves (term)
    "TERM's leaves with their types ((leaf . type) ...), in the order they first appear"
    (let ((out nil))
      (labels ((walk (x type)
                 (cond ((integerp x) nil)
                       ((symbolp x) (unless (assoc x out) (push (cons x type) out)))
                       (t (loop for y in (rest x) for ty in (grv-kind-prop (first x) :okinds) do (walk y ty))))))
        (walk term nil))
      (nreverse out)))

  (defun grv-find-renamings (from to)
    "each injective map of the leaves FROM to the leaves TO, both ((leaf . type) ...), that keeps the types"
    (if (null from)
        (list nil)
        (loop for (leaf . type) in to
              when (eq type (cdar from))
                append (mapcar (lambda (m) (acons (caar from) leaf m))
                               (grv-find-renamings (rest from) (remove leaf to :key #'car))))))

  (defun grv-find-envs (samples leaves)
    "the leaves' values ((leaf . value) ...), one for each of SAMPLES, lists (u32 u32 bool bool), as it is and with the leaves of
     a type all equal: (ult a b) and (ule a b) differ nowhere else. A 64-bit value is two samples' words"
    (let ((n (length samples)) (out nil))
      (flet ((value (type i j)
               (let ((s (nth (mod (+ i (* 7 (floor j 2))) n) samples)) (s2 (nth (mod (+ i 5 (* 7 (floor j 2))) n) samples)))
                 (ecase type
                   (:u32 (nth (mod j 2) s))
                   (:bool (nth (+ 2 (mod j 2)) s))
                   (:u64 (logior (nth (mod j 2) s) (ash (nth (mod j 2) s2) 32)))))))
        (dolist (same '(nil t) (nreverse out))
          (dotimes (i n)
            (push (loop for (type . names) in leaves
                        append (loop for name in names for j from 0 collect (cons name (value type i (if same 0 j)))))
                  out))))))

  ;;; ---- terms and rules in the e-graph's notation: a kind's name as a symbol, a pattern's leaf ?leaf

  (defun grv-find-sleg-term (term &optional pattern)
    (cond ((integerp term) term)
          ((symbolp term) (if pattern (intern (format nil "?~A" term) :core) term))
          (t (cons (intern (first term) :core) (mapcar (lambda (x) (grv-find-sleg-term x pattern)) (rest term))))))

  (defun grv-find-term-back (x)
    "the e-graph's term X as a term: its operators are the kinds' names"
    (if (consp x) (cons (symbol-name (first x)) (mapcar #'grv-find-term-back (rest x))) x))

  (defun grv-find-known-rules (rules)
    "the rules of grv.lisp's list RULES that are equalities of values, for SLEG-SATURATE: no float model's, no gamma's arm"
    (loop for (kind pattern result model) in rules
          unless (or model (and (consp result) (eq (first result) :arm)))
            collect (let* ((n 0)
                           (pat (labels ((name (x) (cond ((and (symbolp x) (string= (symbol-name x) "_"))
                                                          (intern (format nil "_~D" (incf n)) :core))
                                                         ((consp x) (cons (first x) (mapcar #'name (rest x))))
                                                         (t x))))
                                  (mapcar #'name pattern))))
                      (labels ((made (x) (cond ((atom x) x)
                                               ((eq (first x) :const) (second x))
                                               (t (cons (second x) (mapcar #'made (cddr x)))))))
                        (make-sleg-rule (format nil "~A ~S" kind pattern) (grv-find-sleg-term (cons kind pat) t)
                                        (grv-find-sleg-term (if (integerp result) (nth result pat) (made result)) t))))))

  ;;; ---- the search

  (defun grv-find-result (term)
    "TERM as a rule's result"
    (cond ((integerp term) (list :const term))
          ((symbolp term) term)
          (t (list* :node (first term) (mapcar #'grv-find-result (rest term))))))

  (defun grv-find-price (term price)
    "the sum of PRICE (kind -> its price) over TERM's nodes"
    (if (consp term)
        (+ (funcall price (first term)) (loop for x in (rest term) sum (grv-find-price x price)))
        0))

  (defun grv-find-rules (&key prove value samples (outer *grv-find-outer*) (kinds (grv-find-kinds outer)) (leaves *grv-find-leaves*)
                              (rules (grv-rule-list)) (price (constantly 1)))
    "the rules (kind pattern result) that the terms of OUTER and KINDS have beside RULES, and how they were found: (:terms n
     :known n :derived n :proved n :refused n :symmetries n), KNOWN the two-node terms that RULES make cheaper already"
    (let* ((eg (make-sleg)) (known (grv-find-known-rules rules)) (terms (grv-find-terms outer kinds leaves))
           (envs (grv-find-envs samples leaves)) (seen nil) (n-known 0) (derived 0) (proved 0) (refused 0) (symmetries 0)
           (out nil))
      (labels ((app (term) (sleg-add-expr eg (grv-find-sleg-term term)))
               (values-of (term) (mapcar (lambda (env) (funcall value term env)) envs))
               (cost (op args child-costs)
                 (declare (ignore args))
                 (+ (if (member op '(var const)) 0 (funcall price (symbol-name op))) (reduce #'+ child-costs)))
               (cheapest (term)
                 (multiple-value-bind (x c) (sleg-extract eg (app term) :cost-fn #'cost)
                   (values (grv-find-term-back x) c)))
               (settle (term other vals)
                 "TERM = OTHER looked up, or tried on the samples and proved -> true when it is now known"
                 (cond ((sleg-equiv-p eg (app term) (app other)) (incf derived) t)
                       ((not (equal vals (values-of other))) nil)
                       ((funcall prove (list (first term) (rest term) (grv-find-result other)))
                        (incf proved)
                        (sleg-union eg (app term) (app other))
                        (sleg-saturate eg known)
                        t)
                       (t (incf refused) nil))))
        (mapc #'app terms)
        (sleg-saturate eg known)
        (let ((before (mapcar (lambda (term) (nth-value 1 (cheapest term))) terms)))
          (dolist (term terms)
            (let ((vals (values-of term)) (own (grv-find-term-leaves term)) (type (grv-kind-prop (first term) :type)))
              (dolist (m (grv-find-renamings own own))
                (when (and (some (lambda (e) (not (eq (car e) (cdr e)))) m) (settle term (sublis m term) vals))
                  (incf symmetries)))
              (dolist (old (reverse seen))
                (when (eq type (grv-kind-prop (first old) :type))
                  (dolist (m (grv-find-renamings (grv-find-term-leaves old) own))
                    (settle term (sublis m old) vals))))
              (push term seen)))
          (loop for term in terms for was in before
                when (some #'consp (rest term))
                  do (multiple-value-bind (best c) (cheapest term)
                       (cond ((< was (grv-find-price term price)) (incf n-known))
                             ((< c was) (push (list (first term) (rest term) (grv-find-result best)) out))))))
        (values (nreverse out)
                (list :terms (length terms) :known n-known :derived derived :proved proved :refused refused
                      :symmetries symmetries)))))

  (defun grv-find-canon (rule)
    "RULE with its leaves named 0, 1 ... in the order they first appear: equal for two rules that differ in the names alone"
    (let ((names nil))
      (labels ((walk (x)
                 (cond ((consp x) (cons (first x) (mapcar #'walk (rest x))))
                       ((symbolp x)
                        (unless (assoc x names) (push (cons x (length names)) names))
                        (list :leaf (cdr (assoc x names))))
                       (t x))))
        (list (first rule) (mapcar #'walk (second rule)) (walk (third rule))))))

  (defun grv-find-compare (found oracle)
    "FOUND held against the rules ORACLE written by hand, whatever either calls its leaves -> (values again missed new)"
    (flet ((same (r list) (member (grv-find-canon r) list :test #'equal :key #'grv-find-canon)))
      (values (remove-if-not (lambda (r) (same r oracle)) found)
              (remove-if (lambda (r) (same r found)) oracle)
              (remove-if (lambda (r) (same r oracle)) found))))

  (defun grv-write-found-rules (rules how)
    "print the file that grv.lisp takes its found rules from (*GRV-FOUND-RULES*)"
    (let ((*package* (find-package :core)) (*print-pretty* nil))
      (format t ";;;; the rules of grv.lisp's switch that src/core/grvfind.lisp found when the build was made, each proved by SAT~%")
      (format t ";;;; ~(~{~A ~D~^, ~}~)~%" how)
      (format t "(in-package :core)~%(eval-when (:compile-toplevel :load-toplevel :execute)~%  (defparameter *grv-found-rules*~%    '(~{~S~^~%      ~})))~%"
              rules))))
