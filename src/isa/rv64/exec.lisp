;;;; exec.lisp - RISC-V (RV32/RV64/RV128) as a guest: executor, decoder, step and run loop.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.rv64)

(defun rv64-illegal (cpu insn)
  (declare (type rv64 cpu) (type (unsigned-byte 32) insn) (ignore insn))
  (with-isa (rv64) (raise :illegal)))

;; (rv64-execute cpu insn) and (rv64-decode insn) -> the instruction's index
;; or -1, decision trees made from the DEFRV encodings (src/core/isa.lisp)
(define-executor rv64-execute rv64 :illegal rv64-illegal)
(define-decoder rv64-decode rv64)

(defmacro define-rv-exec ()
  (let ((alen (if (= *rv-xlen* 128) 64 *rv-xlen*)))
    `(progn
       (defun rv64-fetch (addr)
         "the instruction word at ADDR: 32 bits, little-endian"
         (declare (type (unsigned-byte ,alen) addr))
         (rv-load 32 addr))

       (defun rv64-step (cpu)
         (declare (type rv64 cpu))
         (with-isa (rv64)
           (let ((insn (rv64-fetch (insn-pc))))
             (step-begin)
             (rv64-execute cpu insn)
             (when (= (rv64-exc cpu) 0)
               (step-end)))))

       (defun rv64-run (cpu stop max)
         (declare (type rv64 cpu) (type (unsigned-byte ,alen) stop) (type (unsigned-byte 32) max))
         (let ((n 0))
           (declare (type (unsigned-byte 32) n))
           (loop
             (when (or (= (rv64-pc cpu) stop) (/= (rv64-exc cpu) 0) (>= n max)) (return n))
             (rv64-step cpu)
             (setq n (+ n 1))))))))

(define-rv-exec)
