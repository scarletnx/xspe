;;;; permi2.lisp - a byte gather of two registers by a third is one VPERMI2B where the host has it.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The tests' cost model is x86v4's, whose features have no AVX512_VBMI, so no other test covers with the form.
;;;; Here the model is znver4's, which prices it. Two gathers by bit 4 of each control byte, the bytes counted from
;;;; the bottom and from the top (as VMX counts them): the plan has a form that gathers from two registers, costs less
;;;; than that of a tile list without one, which has none, and both are proved. The plans are not run: no test here
;;;; needs AVX512_VBMI.

(in-package :isel)
(setq *print-pretty* nil)
;; the tiles are made at their first use, with the forms the cost model prices
(setq *cost-cpu* 'isa.x86::znver4)

(defparameter *p2-bad* 0)
(defun p2-check (ok what &rest values)
  (unless ok (incf *p2-bad*) (format t "WRONG ~A~{ ~S~}~%" what values)))

(defparameter *p2-host* (isel-host :x86))
(defparameter *p2-ops* '(isa.x86::vpermi2b.xmm.xmm.xmm/m128 isa.x86::vpermt2b.xmm.xmm.xmm/m128))
(defparameter *p2-tiles* (x86-tiles))
(defparameter *p2-small* (remove-if (lambda (tl) (member (getf tl :op) *p2-ops*)) *p2-tiles*))

(defun p2-cover (guest tiles)
  "-> cost and plan of GUEST on the x86 host with TILES, which its byte gathers read by name, not from the host table"
  (with-isel-host (*p2-host*)
    (let ((*x86-tiles* tiles)
          (*uwidth-leaf* (lambda (x) (and (consp x) (eq (car x) :reg) 128))))
      (cover (simp guest) :v128 '((:reg a) (:reg b) (:reg c)) (make-hash-table :test 'equal)))))

(p2-check (find (first *p2-ops*) (x86-tiles) :key (lambda (tl) (getf tl :op))) "no VPERMI2B among the tiles")
(loop for (what at) in '(("from the bottom" (bit-field k 0 4)) ("from the top" (- 15 (bit-field k 0 4))))
      do (let ((guest `(vmap 8 (lambda (k) (if (logbitp 4 k) (lane-le 8 (:reg b) ,at) (lane-le 8 (:reg a) ,at))) (:reg c))))
           (multiple-value-bind (cost plan) (p2-cover guest *p2-tiles*)
             (multiple-value-bind (small-cost small-plan) (p2-cover guest *p2-small*)
               (format t "~A: ~D ~(~S~), ~D without~%" what cost (and plan (plan-ops plan)) small-cost)
               (p2-check (and plan (intersection (plan-ops plan) *p2-ops*)) "no gather of two registers:" what plan)
               (p2-check (and small-plan (not (intersection (plan-ops small-plan) *p2-ops*))) "without the form:" what small-plan)
               (p2-check (and cost small-cost (< cost small-cost)) "not cheaper:" what cost small-cost)
               (dolist (p (list plan small-plan))
                 (p2-check (and p (eq (car (prove-same guest (host-plan-expr p *p2-host*) :reg-width 128)) :proved))
                           "not proved:" what p))))))

(format t "permi2: ~:[~D WRONG~;PASS~*~]~%" (= *p2-bad* 0) *p2-bad*)
