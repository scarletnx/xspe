;;;; cost.lisp - the price of each WebAssembly instruction under core's generic model and each engine's.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A line: the instruction, its kind and units under GENERIC-CPU, then its units in each engine, with a * where the
;;;; engine's model has no row and the kind's price stands. Every instruction must have a price in every model.

(in-package :isa.wasm)

(let ((engines '(v8 spidermonkey jsc wasmtime)) (insns (isa-insn-list 'wasm)))
  (format t "instruction kind generic~{ ~(~A~)~}~%" engines)
  (dolist (i insns)
    (multiple-value-bind (e kind) (wasm-insn-cost i)
      (unless (and e (> (cost-units e) 0)) (error "~A has no price" (insn-name i)))
      (format t "~(~A ~A~) ~D" (insn-name i) kind (cost-units e))
      (dolist (engine engines)
        (multiple-value-bind (e class) (wasm-insn-cost i engine)
          (unless (and e (> (cost-units e) 0)) (error "~A has no price in ~A" (insn-name i) engine))
          (format t " ~D~:[*~;~]" (cost-units e) (string= (symbol-name class) (symbol-name (insn-name i))))))
      (terpri)))
  (dolist (engine engines)
    (let ((classes (cost-model-classes engine)))
      ;; a row of no instruction would be a price that nothing reads
      (dolist (c classes)
        (unless (find (symbol-name c) insns :key (lambda (i) (symbol-name (insn-name i))) :test #'string=)
          (error "~A prices ~A, which is no instruction" engine c)))
      (format t "~(~A~): ~D of ~D measured~%" engine (length classes) (length insns)))))
