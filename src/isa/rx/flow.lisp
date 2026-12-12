;;;; flow.lisp - Renesas RX branches, calls, returns, and interrupt returns.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.rx)

(defrx bra (:doc "Unconditional PC-Relative Branch")
  (setf (rx-npc cpu) (wrap 32 (+ (rx-pc cpu) dsp))))

(defrx bra_l (:doc "Unconditional PC-Relative Branch by Register")
  (setf (rx-npc cpu) (wrap 32 (+ (rx-pc cpu) (aref (rx-r cpu) rd)))))

(defrx bcnd (:doc "Conditional PC-Relative Branch")
  (when (rx-psw-cond cpu cd)
    (setf (rx-npc cpu) (wrap 32 (+ (rx-pc cpu) dsp)))))

(defrx bsr (:doc "Branch to Subroutine (PC-Relative)")
  (rx-push cpu 2 (rx-npc cpu))
  (setf (rx-npc cpu) (wrap 32 (+ (rx-pc cpu) dsp))))

(defrx bsr_l (:doc "Branch to Subroutine by Register (PC-Relative)")
  (rx-push cpu 2 (rx-npc cpu))
  (setf (rx-npc cpu) (wrap 32 (+ (rx-pc cpu) (aref (rx-r cpu) rd)))))

(defrx jmp (:doc "Jump Absolute to Register")
  (setf (rx-npc cpu) (aref (rx-r cpu) rs)))

(defrx jsr (:doc "Jump to Subroutine Absolute via Register")
  (rx-push cpu 2 (rx-npc cpu))
  (setf (rx-npc cpu) (aref (rx-r cpu) rs)))

(defrx rts (:doc "Return from Subroutine")
  (setf (rx-npc cpu) (rx-pop cpu 2)))

(defrx rtsd_i (:doc "Return from Subroutine and Deallocate Stack Frame")
  (setf (aref (rx-r cpu) 0) (wrap 32 (+ (aref (rx-r cpu) 0) (ash imm 2))))
  (setf (rx-npc cpu) (rx-pop cpu 2)))

(defrx rtsd_irr (:doc "Return from Subroutine, Restore Registers rd..rd2, and Deallocate")
  (let* ((count (if (>= rd2 rd) (+ (- rd2 rd) 1) (+ (- 15 rd) 1)))
         (adj (- imm count))
         (r rd))
    (declare (type s64 count adj r))
    (setf (aref (rx-r cpu) 0) (wrap 32 (+ (aref (rx-r cpu) 0) (ash adj 2))))
    (loop while (and (<= r rd2) (< r 16)) do
      (setf (aref (rx-r cpu) (logand r 15)) (rx-pop cpu 2))
      (setq r (+ r 1)))
    (setf (rx-npc cpu) (rx-pop cpu 2))))

(defrx rte (:doc "Return from Exception (pop PC and PSW)")
  (let* ((new-pc (rx-pop cpu 2))
         (new-psw (rx-pop cpu 2)))
    (declare (type u32 new-pc new-psw))
    (rx-write-psw cpu new-psw)
    (setf (rx-npc cpu) new-pc)))

(defrx rtfi (:doc "Return from Fast Interrupt (restore BPC and BPSW)")
  (rx-write-psw cpu (rx-bpsw cpu))
  (setf (rx-npc cpu) (rx-bpc cpu)))
