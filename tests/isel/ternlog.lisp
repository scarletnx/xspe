;;;; ternlog.lisp - bitwise functions of three lanes as a form's truth table (core/truthtable.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; 1. Every form that has a truth table for its immediate is found by its lane body, and each of the 256
;;;;    immediates of its SDM body computes TERN-LANE's lane.
;;;; 2. Blends, trees of and, or, exclusive or and complement, and choices, over lanes of 8 to 64 bits: the plan
;;;;    has the form, costs less than that of a host table without it, which has none, and both are proved.
;;;; 3. A lane whose value has bits above it is no truth table of its operands.
;;;; 4. A plan of lanes on ymm registers has the form's ymm one.
;;;; Run once with a build CPU of every feature and once with one without AVX-512 (hostzen3.lisp), where there is no
;;;; such form and every plan is the one it was. The plans are proved, not run: no test here needs AVX-512.

(in-package :isel)
(setq *print-pretty* nil)

(defparameter *tn-bad* 0)
(defun tn-check (ok what &rest values)
  (unless ok (incf *tn-bad*) (format t "WRONG ~A~{ ~S~}~%" what values)))

(defparameter *tn-host* (isel-host :x86))
(defparameter *tn-ops* (remove-duplicates (mapcar (lambda (tl) (getf tl :op)) (x86-tern-tiles))))
(defparameter *tn-small*
  (let ((h (copy-list *tn-host*)) (tiles (remove-if (lambda (tl) (member (getf tl :op) *tn-ops*)) (x86-tiles))))
    (setf (getf h :tiles) (lambda () tiles))
    h))

(defun tn-cover (guest host)
  "-> cost and plan of GUEST on HOST"
  (with-isel-host (host)
    (let ((*uwidth-leaf* (lambda (x) (and (consp x) (eq (car x) :reg) 128))))
      (cover (simp guest) :v128 '((:reg a) (:reg b) (:reg c)) (make-hash-table :test 'equal)))))

(defun tn-proved-p (guest plan)
  (eq (car (prove-same guest (host-plan-expr plan *tn-host*) :reg-width 128)) :proved))

;; 1. the forms, each immediate on operands whose bits hold the eight cases, in every byte
(tn-check (eq (and *tn-ops* t) (and (isa.x86:x86-form-host-p 'isa.x86::vpternlogd.xmm.xmm.xmm/m128.imm8) t)) "the forms" *tn-ops*)
(dolist (op *tn-ops*)
  (let* ((tl (find op (x86-tiles) :key (lambda (x) (getf x :op)))) (fn (eval `(function (lambda ,(getf tl :params) ,(getf tl :body)))))
         (a (* #xF0 (floor (ones 128) 255))) (b (* #xCC (floor (ones 128) 255))) (c (* #xAA (floor (ones 128) 255))))
    (dotimes (table 256)
      (let ((v (* table (floor (ones 128) 255))))
        (tn-check (eql (funcall fn a b c table) v) op table)
        (tn-check (eql (tern-lane 128 table a b c) v) 'tern-lane table)))))

;; 2. lane maps of two operations or more over three values
(loop for (w . body) in '((32 . (logior (logand a b) (logand (wrap 32 (lognot a)) c)))
                          (8 . (logior (logand a b) (logand (wrap 8 (lognot a)) c)))
                          (16 . (logxor a (logior b c)))
                          (64 . (logand (wrap 64 (lognot (logxor a b))) c))
                          (32 . (logxor (logxor a b) c))
                          (32 . (wrap 32 (lognot (logand (logand a b) c))))
                          (32 . (if (> (sext 32 a) (sext 32 b)) b c))
                          (32 . (if (= a 0) c (logand b c)))
                          ;; a denormal float as 0 of its sign
                          (32 . (if (= (logand a #x7F800000) 0) (logand a #x80000000) a))
                          (32 . (logand a (logior b (if (> (sext 32 a) (sext 32 c)) #xFFFFFFFF 0))))
                          (32 . (if (or (= a b) (= a c)) b 0))
                          (32 . (logxor (logxor (logand a b) (wrap 32 (+ b c))) c)))
      do (let ((guest `(vmap ,w (lambda (a b c) ,body) (:reg a) (:reg b) (:reg c))))
           (multiple-value-bind (cost plan) (tn-cover guest *tn-host*)
             (multiple-value-bind (small-cost small-plan) (tn-cover guest *tn-small*)
               (flet ((has (p) (intersection (plan-ops p) *tn-ops*)))
                 (tn-check (and plan small-plan) "no plan:" w body)
                 (when (and plan small-plan)
                   (format t "~D ~(~S~): ~D, ~D without~%" w body cost small-cost)
                   (tn-check (not (has small-plan)) "a form the host has not:" w body small-plan)
                   (tn-check (if *tn-ops* (and (has plan) (< cost small-cost)) (equal plan small-plan)) "plan:" w body plan)
                   (tn-check (and (tn-proved-p guest plan) (tn-proved-p guest small-plan)) "not proved:" w body plan)))))))

;; 3. a complement not cut to its lane has bits above it; cut, it is a table
(flet ((table (x) (tern-imm x '(a b c) 8)))
  (tn-check (null (table '(logior a (lognot b)))) "a value wider than its lane")
  ;; each arm of a choice, and a cut below a complement, which is wider again
  (dolist (x '((if (= c 0) -1 b) (if (= c 0) (lognot a) b) (if (= c 0) b (lognot a)) (lognot (if (= c 0) (lognot a) b))
               (logior a (lognot (wrap 8 (logior b (lognot c)))))))
    (tn-check (null (tern-imm x (if (mentions-p x '(=)) '((if (= c 0) #xFF 0) a b) '(a b c)) 8)) "a value wider than its lane:" x))
  (tn-check (eql (tern-imm '(wrap 8 (if (= c 0) (lognot a) b)) '((if (= c 0) #xFF 0) a b) 8) #x3A) "a choice cut to its lane")
  (tn-check (null (tern-node '(if (= c 0) a) 8)) "a choice of one arm")
  (tn-check (eql (table '(wrap 8 (logand c (lognot b)))) #x22) "c and not b"))

;; 4. on ymm registers, the lanes of both halves at once
(dolist (w '(8 16 32))
  (let* ((k (lane-kind (* 2 w))) (op (first *tn-ops*))
         (plan (and op (with-isel-host (*tn-host*)
                         (vec-wide-plan w `(:op ,op ,k (,k ,k ,k (:imm 8 :zext)) (:leaf a) (:leaf b) (:leaf c) (:leaf #xCA))
                                        '((a . (:leaf (:reg a))) (b . (:leaf (:reg b))) (c . (:leaf (:reg c))))
                                        (x86-vec-width-tiles (* 2 w)) (x86-vec-wide-tiles) *tile-cost*)))))
    (when op
      (tn-check (and plan (tn-proved-p `(vmap ,w (lambda (a b c) (logior (logand a b) (logand (wrap ,w (lognot a)) c)))
                                              (:reg a) (:reg b) (:reg c))
                                       plan))
                "on ymm registers:" w plan))))

(format t "ternlog: ~:[~D WRONG~;PASS~*~], ~D forms~%" (= *tn-bad* 0) *tn-bad* (length *tn-ops*))
