;;;; flow.lisp - TI TMS320C6000 branches, calls, NOP, IDLE, control registers (MVC) and exceptions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; PC-relative branch targets use TI C6x Fetch Packet base PFC = (PC & ~31):
;;;;   B disp21 / CALLP disp21: target = PFC + (sext(21, cst) << 2)
;;;;   BNOP disp12 / BDEC / BPOS: target = PFC + (sext(N, off) << 2)

(in-package :isa.c6x)

(defc6x b.s (:doc "b.S disp21")
  (let ((pfc (logand (c6x-pc cpu) #xFFFFFFE0)))
    (branch-now (wrap 32 (+ pfc (wrap 32 (ash (sext 21 cst) 2)))))))

(defc6x b.s.2 (:doc "b.S2 xsrc2 (indirect branch)")
  (branch-now (rf (xside 1 x) src2)))

(defc6x b.s.3 (:doc "b.S2 IRP (return from maskable interrupt)")
  (branch-now (reg cr +cr-irp+)))

(defc6x b.s.4 (:doc "b.S2 NRP (return from NMI / exception)")
  (branch-now (reg cr +cr-nrp+)))

(defc6x bnop.s (:doc "bnop.S disp12, ucst3")
  (let ((pfc (logand (c6x-pc cpu) #xFFFFFFE0)))
    (branch-now (wrap 32 (+ pfc (wrap 32 (ash (sext 12 src2) 2)))))))

(defc6x bnop.s.2 (:doc "bnop.S2 xsrc2, ucst3")
  (branch-now (rf (xside 1 x) src2)))

(defc6x bdec.s (:doc "bdec.S disp10, dst (decrement; branch if old dst >= 0)")
  (let* ((v (rf s dst))
         (pfc (logand (c6x-pc cpu) #xFFFFFFE0)))
    (set-rf! s dst (wrap 32 (- v 1)))
    (when (>= (sext 32 v) 0)
      (branch-now (wrap 32 (+ pfc (wrap 32 (ash (sext 10 src) 2))))))))

(defc6x bpos.s (:doc "bpos.S disp10, dst (branch if dst >= 0)")
  (let ((pfc (logand (c6x-pc cpu) #xFFFFFFE0)))
    (when (>= (sext 32 (rf s dst)) 0)
      (branch-now (wrap 32 (+ pfc (wrap 32 (ash (sext 10 src) 2))))))))

(defc6x callp.s (:doc "callp.S disp21, B3 (call and save return address in B3)")
  (let ((pfc (logand (c6x-pc cpu) #xFFFFFFE0)))
    (set-rf! 1 3 (wrap 32 (+ (c6x-pc cpu) 4)))
    (branch-now (wrap 32 (+ pfc (wrap 32 (ash (sext 21 cst) 2)))))))

;; NOP & IDLE
(defc6x nop.nfu (:doc "nop [count]") nil)
(defc6x idle.nfu (:doc "idle (halt until interrupt)") (setf (c6x-stop cpu) 1))

;; Control register transfer (MVC: side B only)
(defc6x mvc.from_cr (:doc "mvc.S2 cr, dst")
  (set-rf! 1 dst (reg cr (logand src2 #x1f))))

(defc6x mvc.to_cr (:doc "mvc.S2 xsrc2, cr")
  (let ((idx (logand dst #x1f))
        (val (rf (xside 1 x) src2)))
    (cond
      ((= idx +cr-icr+) (set-reg cr +cr-ifr+ (logand (reg cr +cr-ifr+) (logxor #xFFFFFFFF val))))
      (t (set-reg cr idx val)))))

;; Interrupt enable/disable & software exception (C64x+)
(defc6x dint.nfu (:doc "dint (disable global interrupts, CSR.GIE <- 0)")
  (let ((csr (reg cr +cr-csr+)))
    (set-reg cr +cr-csr+ (logior (logand csr #xFFFFFFFC) (ash (logand csr 1) 1)))))

(defc6x rint.nfu (:doc "rint (restore CSR.GIE from CSR.PGIE)")
  (let ((csr (reg cr +cr-csr+)))
    (set-reg cr +cr-csr+ (logior (logand csr #xFFFFFFFE) (ldb (byte 1 1) csr)))))

(defc6x swe.nfu (:doc "swe (software exception)") (raise :swe))
(defc6x swenr.nfu (:doc "swenr (software exception, non-returnable)") (raise :swenr))
