;;;; seedforget.lisp - which seeds a block still knows behind an instruction whose variants leave cases to others
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A seed is a test of bits in a slot of the state that a block makes once (emit.lisp, REC-NOTE-SEED-OK). An instruction
;;;; may keep the slot in its first variant and write it in the one that takes what the first leaves, or what that one
;;;; leaves in turn, or in the interpreter's step: all of them run behind the first's code, so none may change a bit that
;;;; the next instruction takes as tested. Each row is an instruction of three variants at most, made by hand, and two
;;;; seeds of the A64's FPSR tested before it: the inexact flag set, which a flag that is ORed in leaves true, and a bit
;;;; that is no sticky flag, clear. Printed: what the generator has forget, and which of the two are known behind it.
(in-package :rec)

(defun op-node (op &rest children)
  (let ((tile (or (isel::x86-tile-of op) (error "no x86 tile ~S" op)))) (list* :op op (getf tile :rkind) (getf tile :okinds) children)))

(defparameter *slot* '(:slot isa.a64::fpsr 32))
(defparameter *keeps* '(:leaf (:slot isa.a64::fpsr)))
(defparameter *sets* (op-node 'isa.x86::or.r32.r/m32 *keeps* '(:leaf isa.a64::rn)))
(defparameter *clears* (op-node 'isa.x86::and.r32.r/m32 *keeps* '(:leaf isa.a64::rn)))
(defparameter *leaves* '((:trap) . (:leaf (:reg isa.a64::rn))) "the write of a variant that leaves cases")
(defparameter *inexact* '(seed isa.a64::fpsr 4 1 1))

(defun known-behind (forms seed)
  "is SEED (slot bit width value), tested before the FORMS ran, known behind them? The slot stands at offset 0"
  (destructuring-bind (bit width value) (cddr seed)
    (setq *rec-seed-ok-n* 0)
    (rec-note-seed-ok 0 (ash (1- (ash 1 width)) bit) (ash value bit) 0)
    (dolist (f forms) (destructuring-bind (off mask only) (cdr f) (when (= (third off) 0) (rec-seed-forget 0 mask only))))
    (rec-seed-ok-p 0 (ash (1- (ash 1 width)) bit) (ash value bit))))

(let ((isel::*prove-isa* 'isa.a64::a64) (*print-pretty* nil) (wide '(:slot isa.a64::fpsr 64)))
  (dolist (row `(("one that leaves nothing and keeps the slot" ((,*inexact*) (,*slot* . ,*keeps*)))
                 ("one without a seed, the same" (() (,*slot* . ,*keeps*)))
                 ("it sets bits, and leaves nothing" (() (,*slot* . ,*sets*)))
                 ("it keeps the slot, the next case and the last set bits"
                  ((,*inexact*) (,*slot* . ,*keeps*) ,*leaves*) ((,*inexact*) (,*slot* . ,*sets*) ,*leaves*) (() (,*slot* . ,*sets*)))
                 ("the next case clears bits" ((,*inexact*) (,*slot* . ,*keeps*) ,*leaves*) ((,*inexact*) (,*slot* . ,*clears*) ,*leaves*) (() (,*slot* . ,*sets*)))
                 ("the last clears bits, behind a next case that keeps them"
                  ((,*inexact*) (,*slot* . ,*keeps*) ,*leaves*) ((,*inexact*) (,*slot* . ,*keeps*) ,*leaves*) (() (,*slot* . ,*clears*)))
                 ("the same with no seed" (() (,*slot* . ,*keeps*) ,*leaves*) (() (,*slot* . ,*keeps*) ,*leaves*) (() (,*slot* . ,*clears*)))
                 ("the last of some fields clears bits, that of all keeps them"
                  (() (,*slot* . ,*keeps*) ,*leaves*) (((= isa.a64::rd 0)) (,*slot* . ,*clears*)) (() (,*slot* . ,*keeps*)))
                 ("no case behind it: the interpreter" (() (,*slot* . ,*keeps*) ,*leaves*))
                 ("no case behind the next one" ((,*inexact*) (,*slot* . ,*keeps*) ,*leaves*) ((,*inexact*) (,*slot* . ,*keeps*) ,*leaves*))
                 ("a case behind it for some fields alone" (() (,*slot* . ,*keeps*) ,*leaves*) (((= isa.a64::rd 0)) (,*slot* . ,*keeps*)))
                 ("bits are set in 32 of a slot of 64" ((,*inexact*) (,wide . ,*sets*)))))
    (let* ((fit (loop for (guards . writes) in (cdr row) collect (list 0 guards writes nil)))
           (forms (variants-seed-forgets (first fit) fit)))
      (format t "~A:~%  ~:[nothing is forgotten~;~:*~{forget ~(~{~*~8,'0X~:[~;, but for what is set~]~}~)~^; ~}~]~%" (first row)
              (loop for (nil off mask only) in forms collect (list off mask (= only 1))))
      (format t "  known behind it: the flag set ~:[no~;yes~], the other bit clear ~:[no~;yes~]~%"
              (known-behind forms *inexact*) (known-behind forms '(seed isa.a64::fpsr 20 1 0))))))

;; the flags that an operation only sets, as each guest here declares them
(dolist (m '((isa.a64::a64 isa.a64::fpsr) (isa.a64::a64 isa.a64::fpcr) (isa.ppc::ppu isa.ppc::fpscr) (isa.ppc::ppu isa.ppc::msr)))
  (format t "~(~A~)'s sticky flags in ~:*~:*~*~(~A~): ~8,'0X~%" (first m) (second m) (core::sticky-flags-mask (first m) (second m))))
