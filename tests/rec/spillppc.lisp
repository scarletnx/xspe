;;;; spillppc.lisp - PPC64 host spill-area eligibility, selection, and emission (:i64, :v128, tree-cap).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Verifies that src/rec/gen.lisp enables the guest state's spill area on :ppc (SPILL-APPLIES-P,
;;;; default SPILL-KEY-PRICE, VARIANT-SPILL, GEN-VARIANT) for:
;;;;   1. Shared :v128 subplans exceeding +REC-NVSCRATCH+ (refused with 0 slots, native with 64).
;;;;   2. Shared :i64 subplans exceeding (REC-GEN-NSCRATCH) (refused with 0 slots, native with 64).
;;;;   3. Tree-cap overflow DAGs (> +REC-INSN-MAX-BYTES+ as trees, compact under spill).

(in-package :rec)

(defun ppc-op-node (op &rest children)
  (let ((tile (or (tile-of op) (error "no PPC64 tile ~S" op))))
    (list* :op op (getf tile :rkind) (getf tile :okinds) children)))

(defun count-forms (head tree)
  "how many forms of TREE begin with the symbol HEAD"
  (cond ((atom tree) 0)
        ((eq (car tree) head) (+ 1 (loop for x in (cdr tree) sum (count-forms head x))))
        (t (loop for x on tree while (consp x) sum (count-forms head (car x))))))

(let ((insn (find-insn 'isa.spu::spu 'isa.spu::a))
      (isel::*prove-isa* 'isa.spu::spu))
  ;; 1. :v128 shared subplans exceeding PPC64's +rec-nvscratch+ (20) plus tree-cap expansion
  (let* ((n (+ +rec-nvscratch+ 4))
         (s (loop for i below n
                  collect (ppc-op-node 'isa.ppc::vand
                                       (if (< i (floor n 2)) '(:leaf (:reg isa.spu::ra)) '(:leaf (:reg isa.spu::rb)))
                                       (list :leaf (+ #x30000 (mod i 12))))))
         (chain (lambda (xs) (reduce (lambda (a b) (ppc-op-node 'isa.ppc::vor a b)) xs)))
         (x (ppc-op-node 'isa.ppc::vxor (funcall chain s) (funcall chain (reverse s)))))
    ;; Wrap in 7 doubling steps so tree expansion exceeds +rec-insn-max-bytes+ / 4 (4096 ops)
    (dotimes (k 7)
      (setq x (ppc-op-node 'isa.ppc::vor x (ppc-op-node 'isa.ppc::vxor x '(:leaf (:reg isa.spu::rb))))))
    (let ((v (list 0 nil (list (cons '(:gpr isa.spu::rt) x)) nil)))
      (let ((*rec-gen-spill-slots* 0))
        (when (spill-applies-p (third v))
          (error "spill-applies-p true on :ppc with 0 spill slots"))
        (unless (rec-unfit-line insn (list v))
          (error "expected :ppc :v128 tree-cap DAG to be unfit with 0 spill slots")))
      (let ((*rec-gen-spill-slots* 64))
        (unless (spill-applies-p (third v))
          (error "spill-applies-p nil on :ppc with 64 spill slots"))
        (when (rec-unfit-line insn (list v))
          (error "expected :ppc :v128 DAG to fit with 64 spill slots: ~A" (rec-unfit-line insn (list v))))
        (let ((sp (variant-spill (third v))))
          (unless (and sp (<= (getf (cdr sp) :vtemps) +rec-nvscratch+) (> (getf (cdr sp) :slots) 0))
            (error "unexpected :ppc :v128 variant-spill: ~S" sp))
          (multiple-value-bind (emit count) (gen-variant (third v))
            (declare (ignore count))
            (let ((sout (count-forms 'rec-spill-out emit))
                  (sin  (count-forms 'rec-spill-in emit)))
              (unless (and (> sout 0) (> sin 0))
                (error ":ppc :v128 gen-variant emitted no spill ops (out=~D in=~D)" sout sin))
              (format t "ppc :v128 spill: level ~D, vtemps ~D <= ~D, slots ~D, out ~D, in ~D~%"
                      (getf (cdr sp) :spill) (getf (cdr sp) :vtemps) +rec-nvscratch+
                      (getf (cdr sp) :slots) sout sin)))))))

  ;; 2. :i64 shared subplans exceeding PPC64's (rec-gen-nscratch) plus tree-cap expansion
  (let* ((ncap (rec-gen-nscratch))
         (n (+ ncap 4))
         (s (loop for i below n
                  collect (ppc-op-node 'isa.ppc::add
                                       (if (< i (floor n 2)) '(:leaf (:reg isa.spu::ra)) '(:leaf (:reg isa.spu::rb)))
                                       (list :leaf (+ 1 i)))))
         (chain (lambda (xs) (reduce (lambda (a b) (ppc-op-node 'isa.ppc::or a b)) xs)))
         (x (ppc-op-node 'isa.ppc::xor (funcall chain s) (funcall chain (reverse s)))))
    (dotimes (k 8)
      (setq x (ppc-op-node 'isa.ppc::or x (ppc-op-node 'isa.ppc::xor x '(:leaf (:reg isa.spu::rb))))))
    (let ((v (list 0 nil (list (cons '(:slot isa.spu::fpscr 32) x)) nil)))
      (let ((*rec-gen-spill-slots* 0))
        (unless (rec-unfit-line insn (list v))
          (error "expected :ppc :i64 tree-cap DAG to be unfit with 0 spill slots")))
      (let ((*rec-gen-spill-slots* 64))
        (when (rec-unfit-line insn (list v))
          (error "expected :ppc :i64 DAG to fit with 64 spill slots: ~A" (rec-unfit-line insn (list v))))
        (let ((sp (variant-spill (third v))))
          (unless (and sp (<= (getf (cdr sp) :temps) ncap) (> (getf (cdr sp) :slots) 0))
            (error "unexpected :ppc :i64 variant-spill: ~S" sp))
          (multiple-value-bind (emit count) (gen-variant (third v))
            (declare (ignore count))
            (let ((sout (count-forms 'rec-spill-out emit))
                  (sin  (count-forms 'rec-spill-in emit)))
              (unless (and (> sout 0) (> sin 0))
                (error ":ppc :i64 gen-variant emitted no spill ops (out=~D in=~D)" sout sin))
              (format t "ppc :i64 spill: level ~D, temps ~D <= ~D, slots ~D, out ~D, in ~D~%"
                      (getf (cdr sp) :spill) (getf (cdr sp) :temps) ncap
                      (getf (cdr sp) :slots) sout sin)))))))

  ;; 3. SAT-integrated :leaf rematerialization vs spill on PPC64
  (let* ((ncap (rec-gen-nscratch))
         (*rec-gen-spill-slots* 64)
         (cheap-leaves (loop for i from 1 to 10 collect (list :leaf i)))
         (ops0 (loop for i below (- ncap 4)
                     collect (ppc-op-node 'isa.ppc::add
                                          '(:leaf (:reg isa.spu::ra))
                                          (nth (mod i (length cheap-leaves)) cheap-leaves))))
         (c0a (reduce (lambda (a b) (ppc-op-node 'isa.ppc::or a b)) ops0))
         (c0b (reduce (lambda (a b) (ppc-op-node 'isa.ppc::or a b)) (reverse ops0)))
         (lch0 (reduce (lambda (a b) (ppc-op-node 'isa.ppc::add a b)) cheap-leaves))
         (x0 (ppc-op-node 'isa.ppc::xor (ppc-op-node 'isa.ppc::or c0a c0b) lch0))
         (ws0 (list (cons '(:slot isa.spu::fpscr 32) x0)))
         (sp0 (variant-spill ws0)))
    (unless (and sp0 (= (getf (cdr sp0) :spill) 1)
                 (= (getf (cdr sp0) :slots) 0)
                 (null (getf (cdr sp0) :spill-keys))
                 (> (length (getf (cdr sp0) :remat-keys)) 0)
                 (<= (getf (cdr sp0) :temps) ncap))
      (error "expected :ppc cheap leaves to rematerialize with 0 spill slots: ~S" sp0))
    (multiple-value-bind (emit0 count0) (gen-variant-1 ws0 sp0)
      (declare (ignore count0))
      (unless (and (= (count-forms 'rec-spill-out emit0) 0)
                   (= (count-forms 'rec-spill-in emit0) 0))
        (error "expected 0 rec-spill-out/in for cheap-leaf remat on :ppc"))))

  ;; Expensive 64-bit constants (ppc-leaf-cost = 5 > std + ld = 2) spill normally on PPC64
  (let* ((ncap (rec-gen-nscratch))
         (*rec-gen-spill-slots* 64)
         (exp-leaves (loop for i below 6
                           collect (list :leaf (+ #x1111222233334400 (* i #x0001000100010001)))))
         (ops (loop for i below (+ ncap 1)
                    collect (ppc-op-node 'isa.ppc::add
                                         '(:leaf (:reg isa.spu::ra))
                                         (if (< i (length exp-leaves))
                                             (nth i exp-leaves)
                                             (list :leaf (+ #x100 i))))))
         (c1 (reduce (lambda (a b) (ppc-op-node 'isa.ppc::or a b)) ops))
         (c2 (reduce (lambda (a b) (ppc-op-node 'isa.ppc::or a b)) (reverse ops)))
         (c3 (reduce (lambda (a b) (ppc-op-node 'isa.ppc::or a b)) ops))
         (e1 (reduce (lambda (a b) (ppc-op-node 'isa.ppc::add a b)) exp-leaves))
         (x (ppc-op-node 'isa.ppc::xor
                         (ppc-op-node 'isa.ppc::or c1 c2)
                         (ppc-op-node 'isa.ppc::or c3 e1))))
    (dotimes (k 8)
      (setq x (ppc-op-node 'isa.ppc::or x (ppc-op-node 'isa.ppc::xor x '(:leaf (:reg isa.spu::rb))))))
    (let* ((ws (list (cons '(:slot isa.spu::fpscr 32) x)))
           (sp (variant-spill ws))
           (kinds (spill-kinds ws))
           (uses (spill-uses ws kinds))
           (exp-spilled (count-if (lambda (k) (member (cdr k) exp-leaves :test #'equal))
                                  (getf (cdr sp) :spill-keys))))
      (dolist (el exp-leaves)
        (when (spill-key-remat-p (cons :i64 el) uses 2)
          (error "expected 64-bit constant ~S to be too expensive to remat on PPC64" el)))
      (unless (and sp (= (getf (cdr sp) :spill) 1)
                   (> exp-spilled 0)
                   (> (getf (cdr sp) :slots) 0)
                   (every (lambda (k) (not (member (cdr k) exp-leaves :test #'equal)))
                          (getf (cdr sp) :remat-keys)))
        (error "expected 64-bit expensive leaves to spill on :ppc: ~S" sp)))))
