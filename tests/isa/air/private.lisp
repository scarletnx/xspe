;;;; private.lisp - the AIR builder: a private variable, a module past a limit, the instruction codes (air_private).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.air)

(let* ((sh (make-air-shader))
       (n 0))
  (ais-begin-compute sh)
  (let* ((p (ais-alloca sh +aty-i32+ +aty-ptr-i32-priv+ 4))
         (v (ais-const-i32 sh 7)))
    (ais-store sh p v 4)
    (ais-load sh +aty-i32+ p 4)
    (ais-ret sh 0))
  (setf n (ais-finish sh))
  (format t "air private: module ~D bytes, failed ~D~%" n (ais-failed sh))
  (when (or (= n 0) (/= (ais-failed sh) 0))
    (error "air private: the module did not finish")))

;; an operation's code by its name, LLVM's own numbers ([LLVMBC]): a float operation has the integer one's
(loop for (op code class) in '(("add" 0 :binop) ("fadd" 0 :fop) ("fsub" 1 :fop) ("fmul" 2 :fop) ("fdiv" 4 :fop)
                               ("icmp.eq" 32 :icmp) ("fcmp.oeq" 1 :fcmp) ("bitcast" 11 :cast) ("fneg" 0 :unop))
      do (multiple-value-bind (c k) (air-op-code op)
           (format t "~A: ~A ~A~%" op c k)
           (unless (and (eql c code) (eq k class))
             (error "air private: ~A is ~A ~A, not ~A ~A" op c k code class))))
(when (air-op-code "air.fma.f32") (error "air private: a call has no instruction code"))

;; a chain of N adds is one function: past a table's limit there is no module, never one cut short
(defun chain-bytes (n)
  (let ((sh (make-air-shader)))
    (ais-begin-compute sh)
    (let ((v (ais-const-i32 sh 7)))
      (dotimes (i n) (setq v (ais-binop sh +aty-i32+ +binop-add+ v v))))
    (ais-ret sh 0)
    (values (ais-finish sh) (ais-failed sh))))
(dolist (n '(100 3000 9000))
  (multiple-value-bind (bytes failed) (chain-bytes n)
    (format t "a chain of ~D adds: ~A, failed ~D~%" n (if (= bytes 0) "no module" "a module") failed)))

;; the target of what is not a branch: refused, and no module
(let ((sh (make-air-shader)))
  (ais-begin-compute sh)
  (ais-ret sh 0)
  (ais-set-target sh 0 0 0)
  (format t "a target for a ret: ~A, failed ~D~%" (if (= (ais-finish sh) 0) "no module" "a module") (ais-failed sh)))

;; LLVM's own numbers (LLVMBitCodes.h's binary and cast codes, InstrTypes.h's predicates: [LLVMBC])
(dolist (c '(("fadd" 0 :fop) ("fsub" 1 :fop) ("fmul" 2 :fop) ("fdiv" 4 :fop) ("fneg" 0 :unop)
             ("add" 0 :binop) ("udiv" 3 :binop) ("shl" 7 :binop) ("lshr" 8 :binop) ("ashr" 9 :binop) ("xor" 12 :binop)
             ("zext" 1 :cast) ("sext" 2 :cast) ("fptosi" 4 :cast) ("sitofp" 6 :cast) ("bitcast" 11 :cast)
             ("icmp.eq" 32 :icmp) ("icmp.ult" 36 :icmp) ("icmp.slt" 40 :icmp) ("fcmp.oeq" 1 :fcmp) ("fcmp.olt" 4 :fcmp)
             ("air.fma" nil nil)))
  (multiple-value-bind (code class) (air-op-code (first c))
    (unless (and (eql code (second c)) (eq class (third c)))
      (error "air-op-code ~A: ~A ~A" (first c) code class))))
(format t "the codes of the instructions are LLVM's~%")
