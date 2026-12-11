;;;; rv64i.lisp - RV64I base integer semantics (52 instructions: rv_i + rv64_i).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Each body is written from [RVUNPRIV] (chapters 2 and 4, RV32I and RV64I,
;;;; version 2.1) in the core vocabulary (docs/lisp.md), so that the same
;;;; body is what the interpreter runs (the guest role) and what isel matches
;;;; (the host role). Encodings come from gen/opcodes.lisp (DEFRV).

(in-package :isa.rv64)

;;; ---- upper immediates ([RVUNPRIV] 2.4.1, 4.2.1) ---------------------------

(defrv lui (:asm "lui" rd imm20) (:doc "Load Upper Immediate")
  (set-reg gpr rd (wrap 64 (u-imm))))

(defrv auipc (:asm "auipc" rd imm20) (:doc "Add Upper Immediate to PC")
  (set-reg gpr rd (wrap 64 (+ (rv64-pc cpu) (u-imm)))))

;;; ---- integer register-immediate ([RVUNPRIV] 2.4.1, 4.2.1) -----------------

(defrv addi (:asm "addi" rd rs1 (simm imm12)) (:doc "Add Immediate")
  (set-reg gpr rd (wrap 64 (+ (reg gpr rs1) (i-imm)))))

(defrv slti (:asm "slti" rd rs1 (simm imm12)) (:doc "Set Less Than Immediate")
  (set-reg gpr rd (b2i (< (sext 64 (reg gpr rs1)) (i-imm)))))

(defrv sltiu (:asm "sltiu" rd rs1 (simm imm12)) (:doc "Set Less Than Immediate Unsigned")
  (set-reg gpr rd (b2i (< (reg gpr rs1) (wrap 64 (i-imm))))))

(defrv xori (:asm "xori" rd rs1 (simm imm12)) (:doc "Exclusive OR Immediate")
  (set-reg gpr rd (logxor (reg gpr rs1) (wrap 64 (i-imm)))))

(defrv ori (:asm "ori" rd rs1 (simm imm12)) (:doc "OR Immediate")
  (set-reg gpr rd (logior (reg gpr rs1) (wrap 64 (i-imm)))))

(defrv andi (:asm "andi" rd rs1 (simm imm12)) (:doc "AND Immediate")
  (set-reg gpr rd (logand (reg gpr rs1) (wrap 64 (i-imm)))))

(defrv slli (:asm "slli" rd rs1 shamtd) (:doc "Shift Left Logical Immediate")
  (set-reg gpr rd (wrap 64 (ash (reg gpr rs1) shamtd))))

(defrv srli (:asm "srli" rd rs1 shamtd) (:doc "Shift Right Logical Immediate")
  (set-reg gpr rd (ash (reg gpr rs1) (- shamtd))))

(defrv srai (:asm "srai" rd rs1 shamtd) (:doc "Shift Right Arithmetic Immediate")
  (set-reg gpr rd (wrap 64 (ash (sext 64 (reg gpr rs1)) (- shamtd)))))

(defrv addiw (:asm "addiw" rd rs1 (simm imm12)) (:doc "Add Word Immediate")
  (set-reg gpr rd (wrap 64 (sext 32 (+ (wrap 32 (reg gpr rs1)) (i-imm))))))

(defrv slliw (:asm "slliw" rd rs1 shamtw) (:doc "Shift Left Logical Word Immediate")
  (set-reg gpr rd (wrap 64 (sext 32 (ash (wrap 32 (reg gpr rs1)) shamtw)))))

(defrv srliw (:asm "srliw" rd rs1 shamtw) (:doc "Shift Right Logical Word Immediate")
  (set-reg gpr rd (wrap 64 (sext 32 (ash (wrap 32 (reg gpr rs1)) (- shamtw))))))

(defrv sraiw (:asm "sraiw" rd rs1 shamtw) (:doc "Shift Right Arithmetic Word Immediate")
  (set-reg gpr rd (wrap 64 (sext 32 (ash (sext 32 (reg gpr rs1)) (- shamtw))))))

;;; ---- integer register-register ([RVUNPRIV] 2.4.2, 4.2.2) ------------------

(defrv add (:asm "add" rd rs1 rs2) (:doc "Add")
  (set-reg gpr rd (wrap 64 (+ (reg gpr rs1) (reg gpr rs2)))))

(defrv sub (:asm "sub" rd rs1 rs2) (:doc "Subtract")
  (set-reg gpr rd (wrap 64 (- (reg gpr rs1) (reg gpr rs2)))))

(defrv sll (:asm "sll" rd rs1 rs2) (:doc "Shift Left Logical")
  (set-reg gpr rd (wrap 64 (ash (reg gpr rs1) (wrap 6 (reg gpr rs2))))))

(defrv slt (:asm "slt" rd rs1 rs2) (:doc "Set Less Than")
  (set-reg gpr rd (b2i (< (sext 64 (reg gpr rs1)) (sext 64 (reg gpr rs2))))))

(defrv sltu (:asm "sltu" rd rs1 rs2) (:doc "Set Less Than Unsigned")
  (set-reg gpr rd (b2i (< (reg gpr rs1) (reg gpr rs2)))))

(defrv xor (:asm "xor" rd rs1 rs2) (:doc "Exclusive OR")
  (set-reg gpr rd (logxor (reg gpr rs1) (reg gpr rs2))))

(defrv srl (:asm "srl" rd rs1 rs2) (:doc "Shift Right Logical")
  (set-reg gpr rd (ash (reg gpr rs1) (- (wrap 6 (reg gpr rs2))))))

(defrv sra (:asm "sra" rd rs1 rs2) (:doc "Shift Right Arithmetic")
  (set-reg gpr rd (wrap 64 (ash (sext 64 (reg gpr rs1)) (- (wrap 6 (reg gpr rs2)))))))

(defrv or (:asm "or" rd rs1 rs2) (:doc "OR")
  (set-reg gpr rd (logior (reg gpr rs1) (reg gpr rs2))))

(defrv and (:asm "and" rd rs1 rs2) (:doc "AND")
  (set-reg gpr rd (logand (reg gpr rs1) (reg gpr rs2))))

(defrv addw (:asm "addw" rd rs1 rs2) (:doc "Add Word")
  (set-reg gpr rd (wrap 64 (sext 32 (+ (wrap 32 (reg gpr rs1)) (wrap 32 (reg gpr rs2)))))))

(defrv subw (:asm "subw" rd rs1 rs2) (:doc "Subtract Word")
  (set-reg gpr rd (wrap 64 (sext 32 (- (wrap 32 (reg gpr rs1)) (wrap 32 (reg gpr rs2)))))))

(defrv sllw (:asm "sllw" rd rs1 rs2) (:doc "Shift Left Logical Word")
  (set-reg gpr rd (wrap 64 (sext 32 (ash (wrap 32 (reg gpr rs1)) (wrap 5 (reg gpr rs2)))))))

(defrv srlw (:asm "srlw" rd rs1 rs2) (:doc "Shift Right Logical Word")
  (set-reg gpr rd (wrap 64 (sext 32 (ash (wrap 32 (reg gpr rs1)) (- (wrap 5 (reg gpr rs2))))))))

(defrv sraw (:asm "sraw" rd rs1 rs2) (:doc "Shift Right Arithmetic Word")
  (set-reg gpr rd (wrap 64 (sext 32 (ash (sext 32 (reg gpr rs1)) (- (wrap 5 (reg gpr rs2))))))))

;;; ---- loads and stores ([RVUNPRIV] 2.6, 4.3) -------------------------------

(defrv lb (:asm "lb" rd (simm imm12) rs1) (:doc "Load Byte")
  (set-reg gpr rd (wrap 64 (sext 8 (mem 8 (+ (reg gpr rs1) (i-imm)))))))

(defrv lh (:asm "lh" rd (simm imm12) rs1) (:doc "Load Halfword")
  (set-reg gpr rd (wrap 64 (sext 16 (mem 16 (+ (reg gpr rs1) (i-imm)))))))

(defrv lw (:asm "lw" rd (simm imm12) rs1) (:doc "Load Word")
  (set-reg gpr rd (wrap 64 (sext 32 (mem 32 (+ (reg gpr rs1) (i-imm)))))))

(defrv lbu (:asm "lbu" rd (simm imm12) rs1) (:doc "Load Byte Unsigned")
  (set-reg gpr rd (mem 8 (+ (reg gpr rs1) (i-imm)))))

(defrv lhu (:asm "lhu" rd (simm imm12) rs1) (:doc "Load Halfword Unsigned")
  (set-reg gpr rd (mem 16 (+ (reg gpr rs1) (i-imm)))))

(defrv lwu (:asm "lwu" rd (simm imm12) rs1) (:doc "Load Word Unsigned")
  (set-reg gpr rd (mem 32 (+ (reg gpr rs1) (i-imm)))))

(defrv ld (:asm "ld" rd (simm imm12) rs1) (:doc "Load Doubleword")
  (set-reg gpr rd (mem 64 (+ (reg gpr rs1) (i-imm)))))

(defrv sb (:asm "sb" rs2 (s-off imm12hi imm12lo) rs1) (:doc "Store Byte")
  (set-mem 8 (+ (reg gpr rs1) (s-imm)) (wrap 8 (reg gpr rs2))))

(defrv sh (:asm "sh" rs2 (s-off imm12hi imm12lo) rs1) (:doc "Store Halfword")
  (set-mem 16 (+ (reg gpr rs1) (s-imm)) (wrap 16 (reg gpr rs2))))

(defrv sw (:asm "sw" rs2 (s-off imm12hi imm12lo) rs1) (:doc "Store Word")
  (set-mem 32 (+ (reg gpr rs1) (s-imm)) (wrap 32 (reg gpr rs2))))

(defrv sd (:asm "sd" rs2 (s-off imm12hi imm12lo) rs1) (:doc "Store Doubleword")
  (set-mem 64 (+ (reg gpr rs1) (s-imm)) (reg gpr rs2)))

;;; ---- jumps and conditional branches ([RVUNPRIV] 2.5) ----------------------

(defrv jal (:asm "jal" rd (j-rel jimm20)) (:doc "Jump and Link")
  (let ((link (wrap 64 (+ (rv64-pc cpu) 4))))
    (set-reg gpr rd link)
    (branch-to (pc-rel (j-imm)))))

(defrv jalr (:asm "jalr" rd rs1 (simm imm12)) (:doc "Jump and Link Register")
  (let ((target (logand (wrap 64 (+ (reg gpr rs1) (i-imm))) #xFFFFFFFFFFFFFFFE))
        (link (wrap 64 (+ (rv64-pc cpu) 4))))
    (set-reg gpr rd link)
    (branch-to target)))

(defrv beq (:asm "beq" rs1 rs2 (b-rel bimm12hi bimm12lo)) (:doc "Branch if Equal")
  (when (= (reg gpr rs1) (reg gpr rs2))
    (branch-to (pc-rel (b-imm)))))

(defrv bne (:asm "bne" rs1 rs2 (b-rel bimm12hi bimm12lo)) (:doc "Branch if Not Equal")
  (when (/= (reg gpr rs1) (reg gpr rs2))
    (branch-to (pc-rel (b-imm)))))

(defrv blt (:asm "blt" rs1 rs2 (b-rel bimm12hi bimm12lo)) (:doc "Branch if Less Than")
  (when (< (sext 64 (reg gpr rs1)) (sext 64 (reg gpr rs2)))
    (branch-to (pc-rel (b-imm)))))

(defrv bge (:asm "bge" rs1 rs2 (b-rel bimm12hi bimm12lo)) (:doc "Branch if Greater or Equal")
  (when (>= (sext 64 (reg gpr rs1)) (sext 64 (reg gpr rs2)))
    (branch-to (pc-rel (b-imm)))))

(defrv bltu (:asm "bltu" rs1 rs2 (b-rel bimm12hi bimm12lo)) (:doc "Branch if Less Than Unsigned")
  (when (< (reg gpr rs1) (reg gpr rs2))
    (branch-to (pc-rel (b-imm)))))

(defrv bgeu (:asm "bgeu" rs1 rs2 (b-rel bimm12hi bimm12lo)) (:doc "Branch if Greater or Equal Unsigned")
  (when (>= (reg gpr rs1) (reg gpr rs2))
    (branch-to (pc-rel (b-imm)))))

;;; ---- memory ordering and environment ([RVUNPRIV] 2.7, 2.8) ----------------

(defrv fence (:asm "fence" pred succ) (:doc "Memory Fence")
  (progn nil))

(defrv ecall (:asm "ecall") (:doc "Environment Call")
  (raise :ecall))

(defrv ebreak (:asm "ebreak") (:doc "Environment Breakpoint")
  (raise :ebreak))
