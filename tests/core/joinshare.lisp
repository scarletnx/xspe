;;;; joinshare.lisp - a form that is a graph stays one through the rewrites that a proof makes of it.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A form of 20 lists that each hold the last one twice is read as a tree of a million. JOIN-VIEW-UNFOLD and
;;;; JOIN-VIEW-FOLD (regs.lisp) and ABSTRACT-COMMON-FIELD-EXPRS (analysis.lisp) give back about as many lists as they got:
;;;; copied once a use, each later pass of a proof walks the tree.

(in-package :core)

(defstruct (js (:conc-name js-))
  (gpr (make-array 4 :element-type '(unsigned-byte 64) :initial-element 0) :type (simple-array (unsigned-byte 64) (4)))
  (hi (make-array 4 :element-type '(unsigned-byte 64) :initial-element 0) :type (simple-array (unsigned-byte 64) (4)))
  (pc 0 :type (unsigned-byte 16))
  (npc 0 :type (unsigned-byte 16)))

(defisa js :width 16 :endian :little :state js)
(defregs js
  (gpr :count 4 :width 64 :zero 0 :role :gpr)
  (hi :count 4 :width 64)
  (v :count 4 :width 128 :join (gpr hi)))
(defcontrol js :pc (js-pc cpu) :npc (js-npc cpu) :addr-width 16 :insn-bytes 2)

(defun js-conses (x)
  "the lists of X, each counted once however often it is read"
  (let ((seen (make-hash-table :test 'eq)))
    (labels ((walk (x) (when (and (consp x) (not (gethash x seen))) (setf (gethash x seen) t) (walk (car x)) (walk (cdr x)))))
      (walk x))
    (hash-table-count seen)))

(defun js-twice (x levels) (dotimes (i levels x) (setq x (list 'logxor x x))))

(defun js-check (what x want got)
  (unless (equal (js-leaf got) want) (error "joinshare: ~A gives ~S, not ~S" what (js-leaf got) want))
  ;; DAG-WALK keeps no table for its first 64 lists, so a few hundred more are made
  (when (> (js-conses got) (+ 1000 (js-conses x)))
    (error "joinshare: ~A made ~D lists of ~D: the graph became its tree" what (js-conses got) (js-conses x)))
  (format t "~A: ~S, the graph stays one~%" what want))

(defun js-leaf (x) (loop while (and (consp x) (eq (car x) 'logxor)) do (setq x (second x)) finally (return x)))

(let ((view '(:rf v 1)) (parts '(logior (ash (:rf hi 1) 64) (:reg 1))))
  (js-check "unfold" (js-twice view 20) parts (join-view-unfold (js-twice view 20) 'js))
  (js-check "fold" (js-twice parts 20) view (join-view-fold (js-twice parts 20) 'js)))

;; the common part of both sides as one input: 12 levels, for its own search still reads the tree
(let* ((common '(wrap 32 (+ (ash n 3) (logxor n 5) (logand n 7) (* n 9) (- n 1))))
       (x (js-twice `(:reg ,common) 12)))
  (multiple-value-bind (a b assume count) (abstract-common-field-exprs x (js-twice `(:reg ,common) 12) nil '((n . 5)) #'identity nil)
    (declare (ignore assume))
    (js-check "abstract, A" x '(:reg (:abs-common-u 1 32)) a)
    (js-check "abstract, B" x '(:reg (:abs-common-u 1 32)) b)
    (format t "~D common part~%" count)))
