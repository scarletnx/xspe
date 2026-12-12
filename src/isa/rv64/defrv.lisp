;;;; defrv.lisp - RISC-V encodings (generated, gen/*.lisp) and DEFRV, an instruction's semantics on its encoding.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The encodings come from the specification's machine-readable form, not
;;;; from a person: tools/isagen/rv64.lisp writes gen/opcodes.lisp (RV64),
;;;; gen/rv32.lisp (RV32), and gen/rv128.lisp (RV128) from riscv-opcodes
;;;; [RVOPC] (and QEMU's target/riscv/insn32.decode [QEMU] for RV128), one
;;;; line per instruction of the extensions it reads:
;;;;
;;;;   (defrvenc add "0000000 rs2:5 rs1:5 000 rd:5 01100 11" :ext :rv-i)
;;;;
;;;; in definsn's notation (src/core/isa.lisp: MSB first, name:width a
;;;; field, the field names riscv-opcodes' arg_lut.csv uses). DEFRVENC only
;;;; records it. The semantics, written from [RVUNPRIV], name the
;;;; instruction and take its encoding from that table.

(in-package :isa.rv64)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *rv64-encodings* nil "((name encoding ext) ...), the last defined first")

  (defun rv64-encoding (name)
    "the encoding string of instruction NAME (from gen/*.lisp)"
    (or (second (assoc name *rv64-encodings*))
        (error "no RISC-V encoding ~S in src/isa/rv64/gen (tools/isagen/rv64.lisp reads only some extensions)" name)))

  (defun rv64-encodings ()
    "every encoding read: ((name encoding ext) ...) in the generated order"
    (reverse *rv64-encodings*))

  (defun rv64-feature (name)
    "the model feature of instruction NAME's extension: riscv-opcodes' tag
     without its rv/rv32/rv64/rv128 prefix (:rv64-m -> :m, :rv128-i -> :i)"
    (let* ((ext (symbol-name (or (third (assoc name *rv64-encodings*))
                                 (error "no RISC-V encoding ~S" name))))
           (dash (position #\- ext)))
      (intern (subseq ext (1+ dash)) :keyword))))

(defmacro defrvenc (name encoding &key ext)
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (setq *rv64-encodings* (cons (list ',name ,encoding ,ext)
                                  (remove ',name *rv64-encodings* :key #'first)))
     ',name))

;; the instruction exists when its encoding is in the active XLEN table and the model has its extension
(defmacro defrv (name &rest options-and-body)
  (if (assoc name *rv64-encodings*)
      `(definsn rv64 ,name ,(rv64-encoding name) (:feature ,(rv64-feature name)) ,@options-and-body)
      `',name))
