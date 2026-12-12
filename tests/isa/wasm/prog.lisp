;;;; prog.lisp - lower the WebAssembly executor and run a stack expression.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.wasm)
(defvar *cpu* (make-wasm))
(declaim (type wasm *cpu*))

(defmacro execute-expression (&rest forms)
  `(progn
     ,@(loop for form in forms collect
         (multiple-value-bind (name args next word) (wasm-read (apply #'wasm-assemble form))
           (declare (ignore name next))
           `(progn (setf (wasm-imm *cpu*) ,(or (first args) 0))
                   (wasm-execute *cpu* ,word))))))

(define-entry main "main" ()
  (execute-expression ("i32.const" 6) ("i32.const" 7) ("i32.mul"))
  (host-write-dec (wrap 32 (aref (wasm-stack *cpu*) 0)))
  (host-newline))
