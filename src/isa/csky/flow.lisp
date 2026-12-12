;;;; flow.lisp - C-SKY ABIv1 and ABIv2 branches, calls and returns.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Note the architectural PC-base difference between ABIv1 and ABIv2 (verified
;;;; against GNU binutils opcodes/csky-dis.c):
;;;;   ABIv1: relative branches use PC + 2 + (sext(11, off) << 1);
;;;;          jmpi/jsri fetch target from ((PC + 2 + (off8 << 2)) & ~3).
;;;;   ABIv2: relative branches use PC + (sext(N, off) << 1);
;;;;          jmpi/jsri fetch target from ((PC + (off16 << 2)) & ~3).

(in-package :isa.csky)

;;; ====================================================================
;;; ABIv1 (CK610) control flow
;;; ====================================================================

(defcsky v1.br (:doc "br disp11")
  (branch-now (wrap 32 (+ (csky-pc cpu) 2 (wrap 32 (ash (sext 11 o0) 1))))))

(defcsky v1.bt (:doc "bt disp11")
  (when (= (cbit) 1)
    (branch-now (wrap 32 (+ (csky-pc cpu) 2 (wrap 32 (ash (sext 11 o0) 1)))))))

(defcsky v1.bf (:doc "bf disp11")
  (when (= (cbit) 0)
    (branch-now (wrap 32 (+ (csky-pc cpu) 2 (wrap 32 (ash (sext 11 o0) 1)))))))

(defcsky v1.bsr (:doc "bsr disp11")
  (set-reg r 15 (wrap 32 (+ (csky-pc cpu) 2)))
  (branch-now (wrap 32 (+ (csky-pc cpu) 2 (wrap 32 (ash (sext 11 o0) 1))))))

(defcsky v1.jmp (:doc "jmp rx")
  (branch-now (reg r o0)))

(defcsky v1.rts (:doc "rts (jmp r15)")
  (branch-now (reg r 15)))

(defcsky v1.jsr (:doc "jsr rx")
  (let ((dest (reg r o0)))
    (set-reg r 15 (wrap 32 (+ (csky-pc cpu) 2)))
    (branch-now dest)))

(defcsky v1.jmpi (:doc "jmpi [pc+2+(imm8<<2)]")
  (let ((addr (logand (wrap 32 (+ (csky-pc cpu) 2 (ash o0 2))) #xFFFFFFFC)))
    (branch-now (mcall rd32 addr))))

(defcsky v1.jsri (:doc "jsri [pc+2+(imm8<<2)]")
  (let* ((addr (logand (wrap 32 (+ (csky-pc cpu) 2 (ash o0 2))) #xFFFFFFFC))
         (dest (mcall rd32 addr)))
    (set-reg r 15 (wrap 32 (+ (csky-pc cpu) 2)))
    (branch-now dest)))

;;; ====================================================================
;;; ABIv2 (CK801..CK860) control flow
;;; ====================================================================

(defcsky br.16 (:doc "br16 disp10")
  (branch-now (wrap 32 (+ (csky-pc cpu) (wrap 32 (ash (sext 10 o0) 1))))))

(defcsky br.32 (:doc "br32 disp16")
  (branch-now (wrap 32 (+ (csky-pc cpu) (wrap 32 (ash (sext 16 o0) 1))))))

(defcsky bt.16 (:doc "bt16 disp10")
  (when (= (cbit) 1)
    (branch-now (wrap 32 (+ (csky-pc cpu) (wrap 32 (ash (sext 10 o0) 1)))))))

(defcsky bt.32 (:doc "bt32 disp16")
  (when (= (cbit) 1)
    (branch-now (wrap 32 (+ (csky-pc cpu) (wrap 32 (ash (sext 16 o0) 1)))))))

(defcsky bf.16 (:doc "bf16 disp10")
  (when (= (cbit) 0)
    (branch-now (wrap 32 (+ (csky-pc cpu) (wrap 32 (ash (sext 10 o0) 1)))))))

(defcsky bf.32 (:doc "bf32 disp16")
  (when (= (cbit) 0)
    (branch-now (wrap 32 (+ (csky-pc cpu) (wrap 32 (ash (sext 16 o0) 1)))))))

(defcsky bsr.32 (:doc "bsr32 disp26")
  (set-reg r 15 (wrap 32 (+ (csky-pc cpu) 4)))
  (branch-now (wrap 32 (+ (csky-pc cpu) (wrap 32 (ash (sext 26 o0) 1))))))

(defcsky jmp.16 (:doc "jmp16 rx") (branch-now (reg r o0)))
(defcsky jmp.32 (:doc "jmp32 rx") (branch-now (reg r o0)))
(defcsky rts.16 (:doc "rts16 (jmp r15)") (branch-now (reg r 15)))
(defcsky rts.32 (:doc "rts32 (jmp r15)") (branch-now (reg r 15)))

(defcsky jsr.16 (:doc "jsr16 rx")
  (let ((dest (reg r o0)))
    (set-reg r 15 (wrap 32 (+ (csky-pc cpu) 2)))
    (branch-now dest)))

(defcsky jsr.32 (:doc "jsr32 rx")
  (let ((dest (reg r o0)))
    (set-reg r 15 (wrap 32 (+ (csky-pc cpu) 4)))
    (branch-now dest)))

(defcsky jmpi.32 (:doc "jmpi32 [pc+(imm16<<2)]")
  (let ((addr (logand (wrap 32 (+ (csky-pc cpu) (ash o0 2))) #xFFFFFFFC)))
    (branch-now (mcall rd32 addr))))

(defcsky jsri.32 (:doc "jsri32 [pc+(imm16<<2)]")
  (let* ((addr (logand (wrap 32 (+ (csky-pc cpu) (ash o0 2))) #xFFFFFFFC))
         (dest (mcall rd32 addr)))
    (set-reg r 15 (wrap 32 (+ (csky-pc cpu) 4)))
    (branch-now dest)))

;; Compare-and-branch against zero (ABIv2 CK803+)
(defcsky bez.32 (:doc "bez rx, disp16")
  (when (= (reg r o0) 0)
    (branch-now (wrap 32 (+ (csky-pc cpu) (wrap 32 (ash (sext 16 o1) 1)))))))

(defcsky bnez.32 (:doc "bnez rx, disp16")
  (when (/= (reg r o0) 0)
    (branch-now (wrap 32 (+ (csky-pc cpu) (wrap 32 (ash (sext 16 o1) 1)))))))

(defcsky bhz.32 (:doc "bhz rx, disp16 (signed > 0)")
  (when (> (sext 32 (reg r o0)) 0)
    (branch-now (wrap 32 (+ (csky-pc cpu) (wrap 32 (ash (sext 16 o1) 1)))))))

(defcsky blsz.32 (:doc "blsz rx, disp16 (signed <= 0)")
  (when (<= (sext 32 (reg r o0)) 0)
    (branch-now (wrap 32 (+ (csky-pc cpu) (wrap 32 (ash (sext 16 o1) 1)))))))

(defcsky blz.32 (:doc "blz rx, disp16 (signed < 0)")
  (when (< (sext 32 (reg r o0)) 0)
    (branch-now (wrap 32 (+ (csky-pc cpu) (wrap 32 (ash (sext 16 o1) 1)))))))

(defcsky bhsz.32 (:doc "bhsz rx, disp16 (signed >= 0)")
  (when (>= (sext 32 (reg r o0)) 0)
    (branch-now (wrap 32 (+ (csky-pc cpu) (wrap 32 (ash (sext 16 o1) 1)))))))

(defcsky bnezad.32 (:doc "bnezad rx, disp16 (decrement and branch if non-zero)")
  (let ((v (wrap 32 (- (reg r o0) 1))))
    (set-reg r o0 v)
    (when (/= v 0)
      (branch-now (wrap 32 (+ (csky-pc cpu) (wrap 32 (ash (sext 16 o1) 1))))))))
