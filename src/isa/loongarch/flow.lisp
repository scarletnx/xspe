;;;; flow.lisp - LoongArch branch and jump semantics.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [LAREF] Vol. 1 v1.10 section 2.2.4 (Branch) and 3.2.4 (FP Branch).
;;;; Note: gen/opcodes.lisp provides :imm descriptors with :shl 2 for all
;;;; branch and jirl offsets, so DEFLA binds OFFS / IMM to the byte offset.

(in-package :isa.loongarch)

(defla beqz (:doc "Branch if Equal to Zero")
  (when (= (la-reg-u rj) 0)
    (branch-to (la-addr (+ (loongarch-pc cpu) offs)))))

(defla bnez (:doc "Branch if Not Equal to Zero")
  (when (/= (la-reg-u rj) 0)
    (branch-to (la-addr (+ (loongarch-pc cpu) offs)))))

(defla bceqz (:doc "Branch if FP Condition Flag Equal Zero")
  (when (= (aref (loongarch-fcc cpu) cj) 0)
    (branch-to (la-addr (+ (loongarch-pc cpu) offs)))))

(defla bcnez (:doc "Branch if FP Condition Flag Not Equal Zero")
  (when (/= (aref (loongarch-fcc cpu) cj) 0)
    (branch-to (la-addr (+ (loongarch-pc cpu) offs)))))

(defla jirl (:doc "Jump Indirect and Link")
  (let ((target (la-addr (+ (la-reg-u rj) imm))))
    (set-reg gpr rd (la-addr (+ (loongarch-pc cpu) 4)))
    (branch-to target)))

(defla b (:doc "Unconditional Branch")
  (branch-to (la-addr (+ (loongarch-pc cpu) offs))))

(defla bl (:doc "Branch and Link (r1 = pc + 4)")
  (set-reg gpr 1 (la-addr (+ (loongarch-pc cpu) 4)))
  (branch-to (la-addr (+ (loongarch-pc cpu) offs))))

(defla beq (:doc "Branch if Equal")
  (when (= (la-reg-u rj) (la-reg-u rd))
    (branch-to (la-addr (+ (loongarch-pc cpu) offs)))))

(defla bne (:doc "Branch if Not Equal")
  (when (/= (la-reg-u rj) (la-reg-u rd))
    (branch-to (la-addr (+ (loongarch-pc cpu) offs)))))

(defla blt (:doc "Branch if Less Than Signed")
  (when (< (la-reg-s rj) (la-reg-s rd))
    (branch-to (la-addr (+ (loongarch-pc cpu) offs)))))

(defla bge (:doc "Branch if Greater or Equal Signed")
  (when (>= (la-reg-s rj) (la-reg-s rd))
    (branch-to (la-addr (+ (loongarch-pc cpu) offs)))))

(defla bltu (:doc "Branch if Less Than Unsigned")
  (when (< (la-reg-u rj) (la-reg-u rd))
    (branch-to (la-addr (+ (loongarch-pc cpu) offs)))))

(defla bgeu (:doc "Branch if Greater or Equal Unsigned")
  (when (>= (la-reg-u rj) (la-reg-u rd))
    (branch-to (la-addr (+ (loongarch-pc cpu) offs)))))
