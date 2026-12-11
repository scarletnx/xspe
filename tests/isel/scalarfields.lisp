;; SPDX-License-Identifier: GPL-3.0-or-later
;; the field spellings (tile.lisp's FIELD-SUM-ALTERNATIVES, FIELD-MOVE-ALTERNATIVES,
;; CHOICE-COMMON-ALTERNATIVES) in the scalar cover too (VOCABULARY-ALTERNATIVES' :i64 kind), not only
;; lane by lane: a single's double in a 64-bit register of x86-64, each field read off, moved and or'ed
;; in, is covered as two fields read in one go and the constant added once: 9 forms (15 without them)
(in-package :isel)
(defun sf-cover (name e widths)
  (with-isel-host ((isel-host :x86))
    (let ((*uwidth-leaf* (lambda (x) (cdr (assoc x widths :test #'equal))))
          (*print-pretty* nil) (*print-right-margin* 200))
      (multiple-value-bind (c p) (cover (simp e) :i64 (mapcar #'car widths) (make-hash-table :test 'equal))
        (if (null c)
            (format t "~A: no cover~%" name)
            (let ((ssa (first (writes-ssa (list (cons '(:i64) p)) (lambda (x) (declare (ignore x)) :i64)))))
              (format t "~A: ~D forms, cost ~D~%" name (length ssa) c)
              (dolist (o ssa) (format t "  ~S~%" o))))))))
(sf-cover "the double of a single"
          '(if (= (bit-field (:reg a) 23 8) 0) (ash (bit-at (:reg a) 31) 63)
               (logior (ash (bit-at (:reg a) 31) 63) (ash (+ (bit-field (:reg a) 23 8) 896) 52) (ash (bit-field (:reg a) 0 23) 29)))
          '(((:reg a) . 32)))
