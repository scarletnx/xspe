;;;; rv64zicsr.lisp - Zicsr and Zifencei semantics (7 instructions, XLEN 32/64/128).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [RVUNPRIV] chapters 3 (Zifencei) and 9 (Zicsr).

(in-package :isa.rv64)

;;; ---- Zicsr ([RVUNPRIV] 9.1) -----------------------------------------------

(defrv csrrw (:asm "csrrw" rd csr rs1) (:doc "Atomic Read/Write CSR")
  (let ((val (reg gpr rs1))
        (old (if (/= rd 0) (rv-csr-read cpu csr) 0)))
    (rv-csr-write cpu csr val)
    (set-reg gpr rd old)))

(defrv csrrs (:asm "csrrs" rd csr rs1) (:doc "Atomic Read and Set Bits in CSR")
  (let ((mask (reg gpr rs1))
        (old (rv-csr-read cpu csr)))
    (when (/= rs1 0)
      (rv-csr-write cpu csr (logior old mask)))
    (set-reg gpr rd old)))

(defrv csrrc (:asm "csrrc" rd csr rs1) (:doc "Atomic Read and Clear Bits in CSR")
  (let ((mask (reg gpr rs1))
        (old (rv-csr-read cpu csr)))
    (when (/= rs1 0)
      (rv-csr-write cpu csr (logand old (xwrap (lognot mask)))))
    (set-reg gpr rd old)))

(defrv csrrwi (:asm "csrrwi" rd csr zimm5) (:doc "Atomic Read/Write CSR Immediate")
  (let ((old (if (/= rd 0) (rv-csr-read cpu csr) 0)))
    (rv-csr-write cpu csr zimm5)
    (set-reg gpr rd old)))

(defrv csrrsi (:asm "csrrsi" rd csr zimm5) (:doc "Atomic Read and Set Bits in CSR Immediate")
  (let ((old (rv-csr-read cpu csr)))
    (when (/= zimm5 0)
      (rv-csr-write cpu csr (logior old zimm5)))
    (set-reg gpr rd old)))

(defrv csrrci (:asm "csrrci" rd csr zimm5) (:doc "Atomic Read and Clear Bits in CSR Immediate")
  (let ((old (rv-csr-read cpu csr)))
    (when (/= zimm5 0)
      (rv-csr-write cpu csr (logand old (xwrap (lognot zimm5)))))
    (set-reg gpr rd old)))

;;; ---- Zifencei ([RVUNPRIV] 3.1) --------------------------------------------

(defrv fence.i (:asm "fence.i") (:doc "Instruction-Fetch Fence")
  (progn nil))
