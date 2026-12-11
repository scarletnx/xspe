;;;; rv64m.lisp - RV64M integer multiply and divide semantics (13 instructions).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [RVUNPRIV] chapter 7 (RV32M / RV64M standard extension, Table 7.1).

(in-package :isa.rv64)

;;; ---- 64-bit multiply ([RVUNPRIV] 7.1) -------------------------------------

(defrv mul (:asm "mul" rd rs1 rs2) (:doc "Multiply")
  (set-reg gpr rd (wrap 64 (* (reg gpr rs1) (reg gpr rs2)))))

(defrv mulh (:asm "mulh" rd rs1 rs2) (:doc "Multiply High Signed-Signed")
  (set-reg gpr rd (mulh 64 (reg gpr rs1) (reg gpr rs2) :signed)))

(defrv mulhsu (:asm "mulhsu" rd rs1 rs2) (:doc "Multiply High Signed-Unsigned")
  (set-reg gpr rd (mulh 64 (reg gpr rs1) (reg gpr rs2) :signed-unsigned)))

(defrv mulhu (:asm "mulhu" rd rs1 rs2) (:doc "Multiply High Unsigned-Unsigned")
  (set-reg gpr rd (mulh 64 (reg gpr rs1) (reg gpr rs2) :unsigned)))

;;; ---- 64-bit divide and remainder ([RVUNPRIV] 7.2, Table 7.1) --------------

(defrv div (:asm "div" rd rs1 rs2) (:doc "Divide Signed")
  (let ((ua (reg gpr rs1))
        (ub (reg gpr rs2)))
    (set-reg gpr rd
             (cond ((= ub 0) #xFFFFFFFFFFFFFFFF)
                   ((and (= ua #x8000000000000000) (= ub #xFFFFFFFFFFFFFFFF))
                    #x8000000000000000)
                   (t (wrap 64 (truncate (sext 64 ua) (sext 64 ub))))))))

(defrv divu (:asm "divu" rd rs1 rs2) (:doc "Divide Unsigned")
  (let ((ua (reg gpr rs1))
        (ub (reg gpr rs2)))
    (set-reg gpr rd (if (= ub 0) #xFFFFFFFFFFFFFFFF (truncate ua ub)))))

(defrv rem (:asm "rem" rd rs1 rs2) (:doc "Remainder Signed")
  (let ((ua (reg gpr rs1))
        (ub (reg gpr rs2)))
    (set-reg gpr rd
             (cond ((= ub 0) ua)
                   ((and (= ua #x8000000000000000) (= ub #xFFFFFFFFFFFFFFFF)) 0)
                   (t (wrap 64 (rem (sext 64 ua) (sext 64 ub))))))))

(defrv remu (:asm "remu" rd rs1 rs2) (:doc "Remainder Unsigned")
  (let ((ua (reg gpr rs1))
        (ub (reg gpr rs2)))
    (set-reg gpr rd (if (= ub 0) ua (rem ua ub)))))

;;; ---- 32-bit word multiply/divide/remainder ([RVUNPRIV] 7.1, 7.2) ----------

(defrv mulw (:asm "mulw" rd rs1 rs2) (:doc "Multiply Word")
  (set-reg gpr rd (wrap 64 (sext 32 (* (wrap 32 (reg gpr rs1)) (wrap 32 (reg gpr rs2)))))))

(defrv divw (:asm "divw" rd rs1 rs2) (:doc "Divide Word Signed")
  (let ((ua (wrap 32 (reg gpr rs1)))
        (ub (wrap 32 (reg gpr rs2))))
    (set-reg gpr rd
             (cond ((= ub 0) #xFFFFFFFFFFFFFFFF)
                   ((and (= ua #x80000000) (= ub #xFFFFFFFF)) #xFFFFFFFF80000000)
                   (t (wrap 64 (sext 32 (truncate (sext 32 ua) (sext 32 ub)))))))))

(defrv divuw (:asm "divuw" rd rs1 rs2) (:doc "Divide Word Unsigned")
  (let ((ua (wrap 32 (reg gpr rs1)))
        (ub (wrap 32 (reg gpr rs2))))
    (set-reg gpr rd
             (if (= ub 0) #xFFFFFFFFFFFFFFFF (wrap 64 (sext 32 (truncate ua ub)))))))

(defrv remw (:asm "remw" rd rs1 rs2) (:doc "Remainder Word Signed")
  (let ((ua (wrap 32 (reg gpr rs1)))
        (ub (wrap 32 (reg gpr rs2))))
    (set-reg gpr rd
             (cond ((= ub 0) (wrap 64 (sext 32 ua)))
                   ((and (= ua #x80000000) (= ub #xFFFFFFFF)) 0)
                   (t (wrap 64 (sext 32 (rem (sext 32 ua) (sext 32 ub)))))))))

(defrv remuw (:asm "remuw" rd rs1 rs2) (:doc "Remainder Word Unsigned")
  (let ((ua (wrap 32 (reg gpr rs1)))
        (ub (wrap 32 (reg gpr rs2))))
    (set-reg gpr rd
             (if (= ub 0) (wrap 64 (sext 32 ua)) (wrap 64 (sext 32 (rem ua ub)))))))
