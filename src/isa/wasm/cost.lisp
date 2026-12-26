;;;; cost.lisp - what each WebAssembly instruction costs: an engine's measured model, else what its semantics do.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A wasm module runs on an engine, not on a core: the price of an instruction is that of the code the engine
;;;; makes of it. A model of an engine (cost/<engine>.lisp) has a row for each instruction, its class the
;;;; instruction's own name, that tools/isameas measured in that engine. An instruction without a row there, and
;;;; every one under core's GENERIC-CPU, is priced as RV64's are (src/isa/rv64/cost.lisp): derived from its
;;;; DEFINSN semantics via DERIVE-INSN-COST (src/core/cost/derive.lisp), so an instruction has a price once it
;;;; has semantics.

(in-package :isa.wasm)

(defun wasm-insn-cost (insn &optional (model 'generic-cpu))
  "-> the cost-entry of WebAssembly instruction INSN (an insn-info or its name) under MODEL, and its class there:
   the instruction's name when MODEL measured it, else the kind that core's generic model prices it as"
  (let* ((i (if (symbolp insn) (find-insn 'wasm insn) insn))
         (class (intern (symbol-name (insn-name i)) :keyword))
         (e (cost-class-entry model class)))
    (if e (values e class) (derive-insn-cost i 'generic-cpu :isa 'wasm))))

(defun wasm-insn-cost-units (insn &optional (model 'generic-cpu))
  "INSN's price as the matcher sums it (COST-UNITS)"
  (cost-units (wasm-insn-cost insn model)))
