;;;; spilla64.lisp - A64 host spill-area eligibility, selection, and emission (:i64, :v128, tree-cap).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Verifies that src/rec/gen.lisp enables the guest state's spill area on :a64 (SPILL-APPLIES-P,
;;;; default SPILL-KEY-PRICE, VARIANT-SPILL, GEN-VARIANT) for:
;;;;   1. Shared :v128 subplans exceeding +REC-NVSCRATCH+ (refused with 0 slots, native with 64).
;;;;   2. Shared :i64 subplans exceeding (REC-GEN-NSCRATCH) (refused with 0 slots, native with 64).
;;;;   3. Tree-cap overflow DAGs (> +REC-INSN-MAX-BYTES+ as trees, compact under spill).

(in-package :rec)

(defun a64-op-node (op &rest children)
  (let ((tile (or (tile-of op) (error "no A64 tile ~S" op))))
    (list* :op op (getf tile :rkind) (getf tile :okinds) children)))

(defun count-forms (head tree)
  "how many forms of TREE begin with the symbol HEAD"
  (cond ((atom tree) 0)
        ((eq (car tree) head) (+ 1 (loop for x in (cdr tree) sum (count-forms head x))))
        (t (loop for x on tree while (consp x) sum (count-forms head (car x))))))

(let ((insn (find-insn 'isa.spu::spu 'isa.spu::a))
      (isel::*prove-isa* 'isa.spu::spu))
  ;; 1. :v128 shared subplans exceeding A64's +rec-nvscratch+ plus tree-cap expansion
  (let* ((n (+ +rec-nvscratch+ 4))
         (s (loop for i below n
                  collect (a64-op-node "add-advsimd-single-simd/q1-s2"
                                       (if (< i (floor n 2)) '(:leaf (:reg isa.spu::ra)) '(:leaf (:reg isa.spu::rb)))
                                       (list :leaf (+ #x30000 (mod i 12))))))
         (chain (lambda (xs) (reduce (lambda (a b) (a64-op-node "orr-advsimd-reg/q1" a b)) xs)))
         (x (a64-op-node "add-advsimd-single-simd/q1-s2" (funcall chain s) (funcall chain (reverse s)))))
    (dotimes (k 7)
      (setq x (a64-op-node "orr-advsimd-reg/q1" x
                           (a64-op-node "add-advsimd-single-simd/q1-s2" x '(:leaf (:reg isa.spu::rb))))))
    (let ((v (list 0 nil (list (cons '(:gpr isa.spu::rt) x)) nil)))
      (let ((*rec-gen-spill-slots* 0))
        (when (spill-applies-p (third v))
          (error "spill-applies-p true on :a64 with 0 spill slots"))
        (unless (rec-unfit-line insn (list v))
          (error "expected :a64 :v128 tree-cap DAG to be unfit with 0 spill slots")))
      (let ((*rec-gen-spill-slots* 64))
        (unless (spill-applies-p (third v))
          (error "spill-applies-p nil on :a64 with 64 spill slots"))
        (when (rec-unfit-line insn (list v))
          (error "expected :a64 :v128 DAG to fit with 64 spill slots: ~A" (rec-unfit-line insn (list v))))
        (let ((sp (variant-spill (third v))))
          (unless (and sp (<= (getf (cdr sp) :vtemps) +rec-nvscratch+) (> (getf (cdr sp) :slots) 0))
            (error "unexpected :a64 :v128 variant-spill: ~S" sp))
          (multiple-value-bind (emit count) (gen-variant (third v))
            (declare (ignore count))
            (let ((sout (count-forms 'rec-spill-out emit))
                  (sin  (count-forms 'rec-spill-in emit)))
              (unless (and (> sout 0) (> sin 0))
                (error ":a64 :v128 gen-variant emitted no spill ops (out=~D in=~D)" sout sin))
              (format t "a64 :v128 spill: level ~D, vtemps ~D <= ~D, slots ~D, out ~D, in ~D~%"
                      (getf (cdr sp) :spill) (getf (cdr sp) :vtemps) +rec-nvscratch+
                      (getf (cdr sp) :slots) sout sin)))))))

  ;; 2. :i64 shared subplans exceeding A64's (rec-gen-nscratch) plus tree-cap expansion
  (let* ((ncap (rec-gen-nscratch))
         (n (+ ncap 4))
         (s (loop for i below n
                  collect (a64-op-node "add-addsub-shift-64"
                                       (if (< i (floor n 2)) '(:leaf (:reg isa.spu::ra)) '(:leaf (:reg isa.spu::rb)))
                                       (list :leaf (+ 1 i)))))
         (chain (lambda (xs) (reduce (lambda (a b) (a64-op-node "add-addsub-shift-64" a b)) xs)))
         (x (a64-op-node "add-addsub-shift-64" (funcall chain s) (funcall chain (reverse s)))))
    (dotimes (k 8)
      (setq x (a64-op-node "add-addsub-shift-64" x
                           (a64-op-node "add-addsub-shift-64" x '(:leaf (:reg isa.spu::rb))))))
    (let ((v (list 0 nil (list (cons '(:slot isa.spu::fpscr 32) x)) nil)))
      (let ((*rec-gen-spill-slots* 0))
        (unless (rec-unfit-line insn (list v))
          (error "expected :a64 :i64 tree-cap DAG to be unfit with 0 spill slots")))
      (let ((*rec-gen-spill-slots* 64))
        (when (rec-unfit-line insn (list v))
          (error "expected :a64 :i64 DAG to fit with 64 spill slots: ~A" (rec-unfit-line insn (list v))))
        (let ((sp (variant-spill (third v))))
          (unless (and sp (<= (getf (cdr sp) :temps) ncap) (> (getf (cdr sp) :slots) 0))
            (error "unexpected :a64 :i64 variant-spill: ~S" sp))
          (multiple-value-bind (emit count) (gen-variant (third v))
            (declare (ignore count))
            (let ((sout (count-forms 'rec-spill-out emit))
                  (sin  (count-forms 'rec-spill-in emit)))
              (unless (and (> sout 0) (> sin 0))
                (error ":a64 :i64 gen-variant emitted no spill ops (out=~D in=~D)" sout sin))
              (format t "a64 :i64 spill: level ~D, temps ~D <= ~D, slots ~D, out ~D, in ~D~%"
                      (getf (cdr sp) :spill) (getf (cdr sp) :temps) ncap
                      (getf (cdr sp) :slots) sout sin))))))))
