;;;; follow-wasm.lisp - follow.lisp's instruction onto WebAssembly: isel's plan, the module by src/isa/wasm's emitter,
;;;; and the DEFINSN's own results on samples (lines STEP, MODULE, V).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isel)

;;; ---- onto WebAssembly -----------------------------------------------------------------------------------

(defun f-steps ()
  "isel's plan of the instruction's first case, as steps (%N op arguments...)"
  (multiple-value-bind (plans refusals) (guest-plans *f-isa* (wasm-host) :names (list (insn-name (f-insn))))
    (unless plans (error "follow: no plan for ~A: ~S" *f-name* refusals))
    (let ((targets (third (second (first plans)))))
      (unless (= (length targets) 1) (error "follow: ~A writes ~D places in its first case; one is followed here" *f-name* (length targets)))
      (format t "CASE ~S~%" (second (second (first plans))))
      (format t "TARGET ~S~%" (car (first targets)))
      (plan-ssa (cdr (first targets))))))

(defun f-operands (steps)
  "the registers the steps read, in order"
  (let ((out nil))
    (dolist (s steps (reverse out))
      (dolist (a (cddr s))
        (cond ((and (consp a) (eq (first a) :reg)) (unless (member a out :test #'equal) (push a out)))
              ((and (symbolp a) (eql 0 (search "%" (symbol-name a)))))
              (t (error "follow: the plan's argument ~S is neither a register nor a step: not written here" a)))))))

(defun f-emit (name &rest immediates)
  "the instruction NAME by the description's own assembler, into the module"
  (let ((bytes (apply #'isa.wasm::wasm-assemble name immediates)))
    (dotimes (k (length bytes)) (isa.wasm::wasm-emit-u8 (aref bytes k)))))

(defconstant +f-at+ #x1000)

(defun f-body (steps operands)
  (let ((n (length operands)))
    (loop for s in steps
          for k from 0
          do (dolist (a (cddr s))
               (f-emit "local.get" (if (consp a)
                                       (position a operands :test #'equal)
                                       (+ n (1- (parse-integer (subseq (symbol-name a) 1)))))))
             (f-emit (string-downcase (symbol-name (second s))))
             (f-emit "local.set" (+ n k)))
    (f-emit "local.get" (+ n (1- (length steps))))
    (f-emit "end")))

(defun f-module (steps operands)
  "one exported function f, its parameters the registers read, its result the last step's: written by src/isa/wasm/emit.lisp"
  (unless (= (length operands) 2) (error "follow: ~D operands; two are written here" (length operands)))
  (isa.wasm::wasm-module-begin +f-at+ 4096)
  (isa.wasm::with-section (:type)
    (isa.wasm::wasm-emit-count 1)
    (isa.wasm::wasm-emit-functype (:i64 :i64) (:i64)))
  (isa.wasm::with-section (:func) (isa.wasm::wasm-emit-count 1) (isa.wasm::wasm-emit-count 0))
  (isa.wasm::with-section (:export)
    (isa.wasm::wasm-emit-count 1)
    (isa.wasm::wasm-emit-name "f")
    (isa.wasm::wasm-emit-extern :func)
    (isa.wasm::wasm-emit-count 0))
  (isa.wasm::with-section (:code)
    (isa.wasm::wasm-emit-count 1)
    (isa.wasm::with-size
      (isa.wasm::wasm-emit-count 1)
      (isa.wasm::wasm-emit-count (length steps))
      (isa.wasm::wasm-emit-valtype :i64)
      (f-body steps operands)))
  (let ((len (isa.wasm::wasm-module-end)))
    (when (= len 0) (error "follow: the emitter refused the module (~D)" isa.wasm::*we-why*))
    (format t "MODULE~{ ~D~}~%" (loop for k below len collect (mem-read 8 (+ +f-at+ k))))))

;;; ---- the DEFINSN itself, on samples ----------------------------------------------------------------------

(defun f-samples (word)
  "every pair of the edge values, then random pairs; each with what the DEFINSN's own function writes"
  (let* ((i (f-insn)) (fields (insn-fields i)) (regs (rest (insn-asm i)))
         (at (lambda (op) (ldb (byte (third (assoc op fields)) (second (assoc op fields))) word)))
         (make (find-symbol (format nil "MAKE-~A" (symbol-name (isa-state (find-isa *f-isa*))))
                            (symbol-package (isa-state (find-isa *f-isa*)))))
         (gpr (find-symbol (format nil "~A-GPR" (symbol-name (isa-state (find-isa *f-isa*))))
                           (symbol-package (isa-state (find-isa *f-isa*)))))
         (edges (list 0 1 #xFFFFFFFFFFFFFFFF #x7FFFFFFFFFFFFFFF #x8000000000000000 #x7FFFFFFF #x80000000 #xFFFFFFFF))
         (state (funcall make))
         (count 0))
    (unless (and make gpr) (error "follow: the state of ~S has no registers named GPR" *f-isa*))
    (labels ((one (a b)
               (setf (aref (funcall gpr state) (funcall at (second regs))) a
                     (aref (funcall gpr state) (funcall at (third regs))) b)
               (funcall (insn-fn i) state word)
               (incf count)
               (format t "V ~X ~X ~X~%" a b (aref (funcall gpr state) (funcall at (first regs))))))
      (dolist (a edges) (dolist (b edges) (one a b)))
      (dotimes (k 1000) (let* ((a (random-bits 64)) (b (random-bits 64))) (one a b))))
    (format t "SAMPLES ~D~%" count)))

(defun f-run-wasm ()
  (let ((word (f-word)))
    (let* ((steps (f-steps)) (operands (f-operands steps)))
      (dolist (s steps) (format t "STEP ~(~S~)~%" s))
      (f-module steps operands)
      (f-samples word))))
