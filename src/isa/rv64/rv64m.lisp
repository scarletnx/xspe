;;;; rv64m.lisp - RISC-V integer multiply and divide semantics (RV32M: 8, RV64M: 13).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [RVUNPRIV] chapter 7 (RV32M / RV64M / RV128M standard extension, Table 7.1).

(in-package :isa.rv64)

;;; ---- XLEN multiply ([RVUNPRIV] 7.1) ---------------------------------------

(defrv mul (:asm "mul" rd rs1 rs2) (:doc "Multiply")
  (set-reg gpr rd (xwrap (* (reg gpr rs1) (reg gpr rs2)))))

(defmacro define-rv-mulh ()
  (if (= *rv-xlen* 128)
      `(progn
         (defrv mulh (:asm "mulh" rd rs1 rs2) (:doc "Multiply High Signed-Signed")
           (set-reg gpr rd (rv-mulh128-s (reg gpr rs1) (reg gpr rs2))))
         (defrv mulhsu (:asm "mulhsu" rd rs1 rs2) (:doc "Multiply High Signed-Unsigned")
           (set-reg gpr rd (rv-mulh128-su (reg gpr rs1) (reg gpr rs2))))
         (defrv mulhu (:asm "mulhu" rd rs1 rs2) (:doc "Multiply High Unsigned-Unsigned")
           (set-reg gpr rd (rv-mulh128-u (reg gpr rs1) (reg gpr rs2)))))
      `(progn
         (defrv mulh (:asm "mulh" rd rs1 rs2) (:doc "Multiply High Signed-Signed")
           (set-reg gpr rd (mulh ,*rv-xlen* (reg gpr rs1) (reg gpr rs2) :signed)))
         (defrv mulhsu (:asm "mulhsu" rd rs1 rs2) (:doc "Multiply High Signed-Unsigned")
           (set-reg gpr rd (mulh ,*rv-xlen* (reg gpr rs1) (reg gpr rs2) :signed-unsigned)))
         (defrv mulhu (:asm "mulhu" rd rs1 rs2) (:doc "Multiply High Unsigned-Unsigned")
           (set-reg gpr rd (mulh ,*rv-xlen* (reg gpr rs1) (reg gpr rs2) :unsigned))))))

(define-rv-mulh)

;;; ---- XLEN divide and remainder ([RVUNPRIV] 7.2, Table 7.1) ----------------

(defrv div (:asm "div" rd rs1 rs2) (:doc "Divide Signed")
  (let ((ua (reg gpr rs1))
        (ub (reg gpr rs2)))
    (set-reg gpr rd
             (cond ((= ub 0) (xallones))
                   ((and (= ua (xsmin)) (= ub (xallones))) (xsmin))
                   (t (xwrap (truncate (xsext ua) (xsext ub))))))))

(defrv divu (:asm "divu" rd rs1 rs2) (:doc "Divide Unsigned")
  (let ((ua (reg gpr rs1))
        (ub (reg gpr rs2)))
    (set-reg gpr rd (if (= ub 0) (xallones) (truncate ua ub)))))

(defrv rem (:asm "rem" rd rs1 rs2) (:doc "Remainder Signed")
  (let ((ua (reg gpr rs1))
        (ub (reg gpr rs2)))
    (set-reg gpr rd
             (cond ((= ub 0) ua)
                   ((and (= ua (xsmin)) (= ub (xallones))) 0)
                   (t (xwrap (rem (xsext ua) (xsext ub))))))))

(defrv remu (:asm "remu" rd rs1 rs2) (:doc "Remainder Unsigned")
  (let ((ua (reg gpr rs1))
        (ub (reg gpr rs2)))
    (set-reg gpr rd (if (= ub 0) ua (rem ua ub)))))

;;; ---- 32-bit word multiply/divide/remainder ([RVUNPRIV] 7.1, 7.2) ----------

(defrv mulw (:asm "mulw" rd rs1 rs2) (:doc "Multiply Word")
  (set-reg gpr rd (xwrap (sext 32 (* (wrap 32 (reg gpr rs1)) (wrap 32 (reg gpr rs2)))))))

(defrv divw (:asm "divw" rd rs1 rs2) (:doc "Divide Word Signed")
  (let ((ua (wrap 32 (reg gpr rs1)))
        (ub (wrap 32 (reg gpr rs2))))
    (set-reg gpr rd
             (cond ((= ub 0) (xallones))
                   ((and (= ua #x80000000) (= ub #xFFFFFFFF)) (xwrap (sext 32 #x80000000)))
                   (t (xwrap (sext 32 (truncate (sext 32 ua) (sext 32 ub)))))))))

(defrv divuw (:asm "divuw" rd rs1 rs2) (:doc "Divide Word Unsigned")
  (let ((ua (wrap 32 (reg gpr rs1)))
        (ub (wrap 32 (reg gpr rs2))))
    (set-reg gpr rd
             (if (= ub 0) (xallones) (xwrap (sext 32 (truncate ua ub)))))))

(defrv remw (:asm "remw" rd rs1 rs2) (:doc "Remainder Word Signed")
  (let ((ua (wrap 32 (reg gpr rs1)))
        (ub (wrap 32 (reg gpr rs2))))
    (set-reg gpr rd
             (cond ((= ub 0) (xwrap (sext 32 ua)))
                   ((and (= ua #x80000000) (= ub #xFFFFFFFF)) 0)
                   (t (xwrap (sext 32 (rem (sext 32 ua) (sext 32 ub)))))))))

(defrv remuw (:asm "remuw" rd rs1 rs2) (:doc "Remainder Word Unsigned")
  (let ((ua (wrap 32 (reg gpr rs1)))
        (ub (wrap 32 (reg gpr rs2))))
    (set-reg gpr rd
             (if (= ub 0) (xwrap (sext 32 ua)) (xwrap (sext 32 (rem ua ub)))))))
