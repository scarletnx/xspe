;;;; grvverify.lisp - a grv graph's invariants checked: the arena, the regions, the order of the nodes, what sees what, gammas and thetas.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; For the tests that build or rewrite graphs, loaded after grvpass.lisp and before them. No kit has it.

(in-package :core)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(grv-region-encloses-p grv-verify-invariants)))

(defun grv-region-encloses-p (anc r)
  "true when region ANC is R or an enclosing ancestor of R"
  (let ((q r))
    (loop
      (when (= q anc) (return t))
      (when (= q 0) (return nil))
      (setq q (aref *grv-rg-parent* q)))))

(defun grv-verify-invariants ()
  "verify all core RVSDG arena, region, topological-order, visibility, and gamma/theta invariants -> T (or error)"
  (when (/= *grv-full* 0) (error "grv-verify: arena overflow flag *GRV-FULL* is set"))
  (when (/= *grv-cur* 0) (error "grv-verify: unclosed region *GRV-CUR*=~D" *grv-cur*))
  (when (> *grv-n* +grv-nodes+) (error "grv-verify: *GRV-N* ~D exceeds +GRV-NODES+" *grv-n*))
  (when (> *grv-nargs-used* +grv-args+) (error "grv-verify: *GRV-NARGS-USED* ~D exceeds +GRV-ARGS+" *grv-nargs-used*))
  (when (> *grv-nregions* +grv-regions+) (error "grv-verify: *GRV-NREGIONS* ~D exceeds +GRV-REGIONS+" *grv-nregions*))
  (when (> *grv-nroots* +grv-roots+) (error "grv-verify: *GRV-NROOTS* ~D exceeds +GRV-ROOTS+" *grv-nroots*))
  (dotimes (i *grv-nroots*)
    (let ((rt (aref *grv-root* i)))
      (unless (< rt *grv-n*)
        (error "grv-verify: root ~D node ~D out of range (~D)" i rt *grv-n*))))
  (loop for r from 1 below *grv-nregions* do
    (let ((parent (aref *grv-rg-parent* r))
          (first (aref *grv-rg-first* r))
          (end (aref *grv-rg-end* r))
          (owner (aref *grv-rg-owner* r))
          (nres (aref *grv-rg-nres* r)))
      (unless (< parent r)
        (error "grv-verify: region ~D parent ~D is not strictly earlier" r parent))
      (unless (and (<= first end) (<= end *grv-n*))
        (error "grv-verify: region ~D span [~D, ~D) out of bounds (*GRV-N*=~D)" r first end *grv-n*))
      (when (and (/= owner +grv-none+) (/= owner +grv-dropped+))
        (unless (and (< owner *grv-n*) (>= owner end))
          (error "grv-verify: region ~D owner ~D must follow region end ~D" r owner end))
        (dotimes (j nres)
          (let ((rv (grv-result r j)))
            (unless (< rv owner)
              (error "grv-verify: region ~D result ~D (~D) does not precede owner ~D" r j rv owner))
            (unless (grv-region-encloses-p (aref *grv-region* rv) r)
              (error "grv-verify: region ~D result ~D (~D in region ~D) not visible in region ~D"
                     r j rv (aref *grv-region* rv) r)))))))
  (dotimes (x *grv-n*)
    (let ((k (aref *grv-kind* x))
          (r (aref *grv-region* x))
          (na (aref *grv-nargs* x)))
      (when (= k 0) (error "grv-verify: node ~D has invalid kind 0" x))
      (unless (< r *grv-nregions*)
        (error "grv-verify: node ~D has invalid region ~D" x r))
      (unless (<= (+ (aref *grv-arg0* x) na) *grv-nargs-used*)
        (error "grv-verify: node ~D operands exceed *GRV-NARGS-USED*" x))
      (dotimes (j na)
        (let ((op (grv-arg-of x j)))
          (unless (< op x)
            (error "grv-verify: topological violation at node ~D operand ~D (~D >= ~D)" x j op x))
          (unless (grv-region-encloses-p (aref *grv-region* op) r)
            (error "grv-verify: visibility violation at node ~D (r~D) operand ~D (~D in r~D)"
                   x r j op (aref *grv-region* op)))))
      (cond
        ((= k (grv-kind "gamma"))
         (let ((rt (logand (aref *grv-imm* x) #xFFFF))
               (re (logand (ash (aref *grv-imm* x) -16) #xFFFF)))
           (unless (and (> rt 0) (< rt *grv-nregions*) (> re 0) (< re *grv-nregions*))
             (error "grv-verify: gamma ~D has invalid arm regions (~D, ~D)" x rt re))
           (when (and (/= (aref *grv-rg-owner* rt) +grv-dropped+)
                      (/= (aref *grv-rg-owner* re) +grv-dropped+))
             (unless (and (= (aref *grv-rg-owner* rt) x) (= (aref *grv-rg-owner* re) x))
               (error "grv-verify: gamma ~D arm owners (~D, ~D) mismatch"
                      x (aref *grv-rg-owner* rt) (aref *grv-rg-owner* re)))
             (unless (= (aref *grv-rg-nres* rt) (aref *grv-rg-nres* re))
               (error "grv-verify: gamma ~D arm result counts differ (~D vs ~D)"
                      x (aref *grv-rg-nres* rt) (aref *grv-rg-nres* re))))))
        ((= k (grv-kind "theta"))
         (let ((br (wrap 32 (aref *grv-imm* x))))
           (unless (and (> br 0) (< br *grv-nregions*))
             (error "grv-verify: theta ~D has invalid body region ~D" x br))
           (unless (= (aref *grv-rg-owner* br) x)
             (error "grv-verify: theta ~D body region ~D owner ~D mismatch"
                    x br (aref *grv-rg-owner* br)))
           (unless (= (aref *grv-rg-nres* br) (+ na 1))
             (error "grv-verify: theta ~D body has ~D results, want ~D"
                    x (aref *grv-rg-nres* br) (+ na 1)))
           (unless (= (aref *grv-type* (grv-result br na)) +grv-bool+)
             (error "grv-verify: theta ~D loop predicate is not +GRV-BOOL+" x)))))))
  t)
