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

;; the instructions FORMS as bytes at guest AT
(defmacro write-code (at &rest forms)
  `(progn ,@(loop for b in (loop for form in forms append (coerce (apply #'wasm-assemble form) 'list)) for i from at
                  collect `(mem-write 8 ,i ,b))))

(defmacro write-values (values)
  `(progn ,@(loop for v in values collect `(progn (host-write-dec ,v) (host-write-string " ")))))

(define-entry main "main" ()
  (execute-expression ("i32.const" 6) ("i32.const" 7) ("i32.mul"))
  (host-write-dec (wrap 32 (aref (wasm-stack *cpu*) 0)))
  (host-newline)
  ;; the same from guest memory by WASM-STEP, a branch over a trap, and a byte that is no instruction
  (write-code #x1000 ("i32.const" 6) ("i32.const" 7) ("i32.mul") ("br" 0) ("unreachable"))
  (write-code #x1080 ("i32.const" -2) ("i32.add"))
  (mem-write 8 #x1083 #xFF)
  (setf (wasm-pc *cpu*) #x1000 (wasm-sp *cpu*) 0 (wasm-target *cpu*) #x1080)
  (let ((steps 0))
    (declare (type u32 steps))
    (loop while (and (= (wasm-exc *cpu*) 0) (< steps 20)) do
      (wasm-step *cpu*)
      (setq steps (+ steps 1)))
    (write-values (steps (wasm-pc *cpu*) (wasm-exc *cpu*) (wrap 32 (aref (wasm-stack *cpu*) 0)))))
  (host-newline))
#-ctil (main)
