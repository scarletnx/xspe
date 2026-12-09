;;;; c60.lisp - CDC's 60-bit central processor as an isel host: tiles from any model's DEFC60 semantics, for any guest.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The host layer of src/isa/cdc60 (pair name c60, XSPE_PAIR_NAME_cdc60),
;;;; built by the DEFINSN host builder every register host shares
;;;; (host.lisp: INSN-TILES, INSN-HOST), as the PDP-11's (p11.lisp). A tile
;;;; is an instruction whose one write is an X register (the field i) or a
;;;; word of central memory, its operands X registers (j, k) and fields:
;;;; the boolean, shift, mask, count and long-add units (10-23, 36, 37,
;;;; 43, 47) and the SX forms on B0 (an 18-bit constant extended). The
;;;; floating point units' bodies are calls (float.lisp): no tile; an
;;;; SA form writes A and X; a branch writes P. The 60-bit words and the
;;;; one's complement adder (IX: A - B - borrow) are the e-graph's to
;;;; connect with a guest's spelling (the axioms of host-cdc.lisp:
;;;; OC-SUB-BORROW, OC-XOR-ONES).
;;;;
;;;; Prices: src/isa/cdc60/cost.lisp (the 6600's unit times, minor cycles).

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(c60-host c60-tiles))

  (defvar *c60-tiles* (make-hash-table :test 'eq) "a model's ISA -> its tiles")

  (defun c60-tiles (isa)
    "the tiles of model ISA: each instruction with one result (INSN-TILE: an X, A or B register, or a store)"
    (or (gethash isa *c60-tiles*)
        (setf (gethash isa *c60-tiles*) (remove nil (mapcar #'insn-tile (isa-insn-list isa))))))

  (defun c60-tile-cost (isa)
    (let ((m (intern (symbol-name isa) :keyword)))
      (lambda (op kind)
        (declare (ignore kind))
        (max 1 (or (isa.cdc60:cdc60-insn-cost-units m op) 1)))))

  (defun c60-host (isa)
    "the host table of CDC 60-bit model ISA"
    (insn-host isa :tiles (lambda () (c60-tiles isa)) :cost (c60-tile-cost isa))))
