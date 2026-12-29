;;;; flow.lisp - NDS32 32-bit and 16-bit jump and branch semantics.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [GDB-NDS32] interp.c. No delay slots; PC-relative
;;;; offsets are shifted left by 1 (halfword-aligned) relative to current PC.

(in-package :isa.nds32)

(defun nds-translation (cpu on bits)
  "Set (ON = 1) or clear PSW.IT (bit 0 of BITS) and PSW.DT (bit 1)."
  (declare (type nds32 cpu) (type (unsigned-byte 8) on bits))
  (let ((m (ash (logand bits 3) 6))
        (psw (aref (nds32-sr cpu) +sr-psw+)))
    (setf (aref (nds32-sr cpu) +sr-psw+)
          (if (= on 0) (logand psw (logxor m #xFFFFFFFF)) (logior psw m))))
  nil)

;;; ---- 32-bit jumps & branches ----------------------------------------------

(defnds j (:doc "Unconditional PC-Relative Jump")
  (branch-to (wrap 32 (+ (nds32-pc cpu) (ash (sext 24 i24s1) 1)))))

(defnds jal (:doc "Jump and Link ($lp = r30 = pc + 4)")
  (set-reg gpr 30 (wrap 32 (+ (nds32-pc cpu) 4)))
  (branch-to (wrap 32 (+ (nds32-pc cpu) (ash (sext 24 i24s1) 1)))))

(defnds jr (:doc "Jump Register")
  (branch-to (reg gpr rb)))

(defnds jr.dtitoff (:doc "Jump Register and Turn Translation Off (bit 0 PSW.IT, bit 1 PSW.DT)")
  (nds-translation cpu 0 dtitoff)
  (branch-to (reg gpr rb)))

(defnds jrnez (:doc "Jump Register if Nonzero")
  (when (/= (reg gpr rb) 0) (branch-to (reg gpr rb))))

(defnds ret (:doc "Return via Register")
  (branch-to (reg gpr rb)))

(defnds ret.dtitoff (:doc "Return via Register and Turn Translation Off")
  (nds-translation cpu 0 dtitoff)
  (branch-to (reg gpr rb)))

(defnds jral (:doc "Jump Register and Link (jral.iton, jral.ton: and Turn Translation On)")
  (let ((target (reg gpr rb)))
    (nds-translation cpu 1 dtiton)
    (set-reg gpr rt (wrap 32 (+ (nds32-pc cpu) 4)))
    (branch-to target)))

(defnds jralnez (:doc "Jump Register if Nonzero and Link (the link is always written)")
  (let ((target (reg gpr rb)))
    (set-reg gpr rt (wrap 32 (+ (nds32-pc cpu) 4)))
    (when (/= target 0) (branch-to target))))

(defnds beq (:doc "Branch if Equal")
  (when (= (reg gpr rt) (reg gpr ra))
    (branch-to (wrap 32 (+ (nds32-pc cpu) (ash (sext 14 i14s1) 1))))))

(defnds bne (:doc "Branch if Not Equal")
  (when (/= (reg gpr rt) (reg gpr ra))
    (branch-to (wrap 32 (+ (nds32-pc cpu) (ash (sext 14 i14s1) 1))))))

(defnds beqz (:doc "Branch if Equal Zero")
  (when (= (reg gpr rt) 0)
    (branch-to (wrap 32 (+ (nds32-pc cpu) (ash (sext 16 i16s1) 1))))))

(defnds bnez (:doc "Branch if Not Equal Zero")
  (when (/= (reg gpr rt) 0)
    (branch-to (wrap 32 (+ (nds32-pc cpu) (ash (sext 16 i16s1) 1))))))

(defnds bgez (:doc "Branch if Greater or Equal Zero")
  (when (>= (sext 32 (reg gpr rt)) 0)
    (branch-to (wrap 32 (+ (nds32-pc cpu) (ash (sext 16 i16s1) 1))))))

(defnds bltz (:doc "Branch if Less Than Zero")
  (when (< (sext 32 (reg gpr rt)) 0)
    (branch-to (wrap 32 (+ (nds32-pc cpu) (ash (sext 16 i16s1) 1))))))

(defnds bgtz (:doc "Branch if Greater Than Zero")
  (when (> (sext 32 (reg gpr rt)) 0)
    (branch-to (wrap 32 (+ (nds32-pc cpu) (ash (sext 16 i16s1) 1))))))

(defnds blez (:doc "Branch if Less or Equal Zero")
  (when (<= (sext 32 (reg gpr rt)) 0)
    (branch-to (wrap 32 (+ (nds32-pc cpu) (ash (sext 16 i16s1) 1))))))

(defnds bgezal (:doc "Branch if Greater or Equal Zero and Link ($lp is always written)")
  (let ((v (sext 32 (reg gpr rt))))
    (set-reg gpr 30 (wrap 32 (+ (nds32-pc cpu) 4)))
    (when (>= v 0)
      (branch-to (wrap 32 (+ (nds32-pc cpu) (ash (sext 16 i16s1) 1)))))))

(defnds bltzal (:doc "Branch if Less Than Zero and Link ($lp is always written)")
  (let ((v (sext 32 (reg gpr rt))))
    (set-reg gpr 30 (wrap 32 (+ (nds32-pc cpu) 4)))
    (when (< v 0)
      (branch-to (wrap 32 (+ (nds32-pc cpu) (ash (sext 16 i16s1) 1)))))))

(defnds beqc (:doc "Branch if Equal 11-bit Signed Constant")
  (when (= (sext 32 (reg gpr rt)) (sext 11 i11br3))
    (branch-to (wrap 32 (+ (nds32-pc cpu) (ash (sext 8 i8s1) 1))))))

(defnds bnec (:doc "Branch if Not Equal 11-bit Signed Constant")
  (when (/= (sext 32 (reg gpr rt)) (sext 11 i11br3))
    (branch-to (wrap 32 (+ (nds32-pc cpu) (ash (sext 8 i8s1) 1))))))

;;; ---- 16-bit compressed jumps & branches -----------------------------------

(defnds j8 (:doc "16-bit Unconditional PC-Relative Jump")
  (branch-to (wrap 32 (+ (nds32-pc cpu) (ash (sext 8 i8s1) 1)))))

(defnds jr5 (:doc "16-bit Jump Register")
  (branch-to (reg gpr ra5)))

(defnds jral5 (:doc "16-bit Jump Register and Link ($lp = pc + 2)")
  (let ((target (reg gpr ra5)))
    (set-reg gpr 30 (wrap 32 (+ (nds32-pc cpu) 2)))
    (branch-to target)))

(defnds ret5 (:doc "16-bit Return via Register")
  (branch-to (reg gpr ra5)))

(defnds add5.pc (:doc "16-bit Add PC to Register (ra5 = pc + ra5)")
  (set-reg gpr ra5 (wrap 32 (+ (nds32-pc cpu) (reg gpr ra5)))))

(defnds beqz38 (:doc "16-bit Branch if rt38 == 0")
  (when (= (reg gpr rt38) 0)
    (branch-to (wrap 32 (+ (nds32-pc cpu) (ash (sext 8 i8s1) 1))))))

(defnds bnez38 (:doc "16-bit Branch if rt38 != 0")
  (when (/= (reg gpr rt38) 0)
    (branch-to (wrap 32 (+ (nds32-pc cpu) (ash (sext 8 i8s1) 1))))))

(defnds beqs38 (:doc "16-bit Branch if rt38 == r5")
  (when (= (reg gpr rt38) (reg gpr 5))
    (branch-to (wrap 32 (+ (nds32-pc cpu) (ash (sext 8 i8s1) 1))))))

(defnds bnes38 (:doc "16-bit Branch if rt38 != r5")
  (when (/= (reg gpr rt38) (reg gpr 5))
    (branch-to (wrap 32 (+ (nds32-pc cpu) (ash (sext 8 i8s1) 1))))))

(defnds beqzs8 (:doc "16-bit Branch if r15 ($ta) == 0")
  (when (= (reg gpr 15) 0)
    (branch-to (wrap 32 (+ (nds32-pc cpu) (ash (sext 8 i8s1) 1))))))

(defnds bnezs8 (:doc "16-bit Branch if r15 ($ta) != 0")
  (when (/= (reg gpr 15) 0)
    (branch-to (wrap 32 (+ (nds32-pc cpu) (ash (sext 8 i8s1) 1))))))
