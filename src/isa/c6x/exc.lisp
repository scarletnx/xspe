;;;; exc.lisp - TI TMS320C6000 exception delivery (ISTP/NRP), reset and test start.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Exception delivery (TI SPRU732):
;;;;   NRP <- PC (fault) or NPC (SWE)
;;;;   PC  <- (ISTP & #xFFFFFC00) + #x20  (NMI / exception vector at ISFP 1)

(in-package :isa.c6x)

(defc6xfn take-exception (code)
  (let* ((istp (logand (reg cr +cr-istp+) #xFFFFFC00))
         (handler (wrap 32 (+ istp #x20)))
         (ret-pc (if (= code +exc-swe+) (c6x-npc cpu) (c6x-pc cpu))))
    (set-reg cr +cr-nrp+ ret-pc)
    (setf (c6x-pc cpu) handler
          (c6x-npc cpu) handler)
    0))

(defc6xfn reset ()
  (dotimes (i 32)
    (set-reg a i 0)
    (set-reg b i 0)
    (set-reg cr i 0))
  (set-reg cr +cr-gfpgfr+ #x0700001D) ; GF(2^8), polynomial 1Dh
  (setf (c6x-pc cpu) 0 (c6x-npc cpu) 0
        (c6x-ll-valid cpu) 0 (c6x-ll-addr cpu) 0
        (c6x-exc cpu) 0 (c6x-stop cpu) 0 (c6x-refused cpu) 0)
  0)

(defc6xfn start (pc sp)
  (dotimes (i 32)
    (set-reg a i 0)
    (set-reg b i 0)
    (set-reg cr i 0))
  (set-reg cr +cr-gfpgfr+ #x0700001D) ; GF(2^8), polynomial 1Dh
  (set-reg b 15 sp) ; B15 = stack pointer (SP)
  (setf (c6x-pc cpu) pc (c6x-npc cpu) pc
        (c6x-ll-valid cpu) 0 (c6x-ll-addr cpu) 0
        (c6x-exc cpu) 0 (c6x-stop cpu) 0 (c6x-refused cpu) 0)
  0)
