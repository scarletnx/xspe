;;;; ir3.lisp - the Adreno host layer: ir3's integer ALU instructions on one 32-bit lane as tiles.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; As i915.lisp is gen 9's: a tile is one form of an ir3 instruction (src/isa/adreno/alu.lisp's DEFIR3SEM at the
;;;; full width, 32 bits) with its choices fixed: no (sat), no source modifier, a compare's condition one of the
;;;; six (cmps.u.lt ... cmps.s.ne). Its lane kinds :u32 (a full register's 32 bits) and :bool (a register of 0 or
;;;; 1: what cmps writes and what sel.b32 tests): a bool's logic is and.b, or.b and xor.b on those registers. The
;;;; tile's :op names the form; IR3-TILE-EMIT gives the instruction and its condition. The price of a tile is 1
;;;; (one issue: Mesa's ir3 schedules every ALU instruction alike, ir3_delay.c), but for madsh.m16 and the 24-bit
;;;; products, kept above the plain forms. The host table :ir3-scalar is what grvadreno.lisp's plans cover grv
;;;; with (cmake/grvadreno.lisp). The forms' table is ir3forms.lisp's.

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun ir3-tile (spec)
    "the tile of SPEC (an entry of *IR3-TILE-SPECS*)"
    (destructuring-bind (op name cond rkind okinds &key (cost 1)) spec
      (declare (ignore cost))
      (let* ((sem (or (isa.adreno:find-ir3-sem name 32) (error "ir3.lisp: no semantics of ~A at 32 bits" name)))
             (params (subseq '(s0 s1 s2) 0 (length okinds)))
             (body (ir3-cond-select (isa.adreno:ir3-sem-form sem :srcs params :sat 0 :cond (or cond 0))))
             ;; a bool operand is 0 or 1: sel.b32's test of not zero is grv's (= c 1); a bool's result its b2i
             (body (if (string= op "sel.b32") '(if (= s1 1) s0 s2) body)))
        (list :op op :rkind rkind :params params :okinds okinds
              :body (canon (let-inline (explicit-conditions body))) :lanes 1))))

  (defvar *ir3-tiles* nil)

  (defun ir3-tiles ()
    "every ir3 form as a tile"
    (or *ir3-tiles* (setq *ir3-tiles* (mapcar #'ir3-tile *ir3-tile-specs*))))

  (defun ir3-tile-cost (op kind)
    (declare (ignore kind))
    (or (getf (nthcdr 5 (assoc op *ir3-tile-specs* :test #'string=)) :cost) 1))

  (defun ir3-leaf-p (expr kind leaves)
    (or (and (eq kind :u32) (or (member expr leaves) (integerp expr)))
        (and (eq kind :bool) (or (member expr leaves) (eql expr 0) (eql expr 1)))))

  (defun ir3-operand-value (kind x)
    (if (eq kind :u32) `(wrap 32 ,x) x))

  (define-isel-host :ir3-scalar
    :tiles ir3-tiles :leaf-p ir3-leaf-p :cost ir3-tile-cost :operand ir3-operand-value :partial t :expand t))
