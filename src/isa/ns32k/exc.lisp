;;;; exc.lisp - NS32000 trap and exception delivery.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; When INTBASE is non-zero, non-fatal traps dispatch through the Series 32000
;;;; Interrupt Dispatch Table at INTBASE + 4*vector (pushing PSR, MOD, PC and
;;;; loading the external procedure descriptor). When INTBASE is 0 (the default
;;;; in standalone tests), traps stop the CPU with the exception code recorded
;;;; in NS32K-EXC.

(in-package :isa.ns32k)

(defun ns32k-exc-vector (code)
  "Series 32000 trap vector index in INTBASE table (slots 4..10)"
  (declare (type (unsigned-byte 8) code))
  (cond ((= code +exc-fpu+)     4)  ; FPU
        ((= code +exc-priv+)    5)  ; ILL (privileged in user mode)
        ((= code +exc-svc+)     6)  ; SVC
        ((= code +exc-dvz+)     7)  ; DVZ
        ((= code +exc-flg+)     8)  ; FLG
        ((= code +exc-bpt+)     9)  ; BPT
        ((= code +exc-illegal+) 11) ; UND
        (t                      11)))

(defun ns32k-deliver-exc (cpu code)
  (declare (type ns32k-cpu cpu) (type (unsigned-byte 8) code))
  (let ((ib (ns32k-intbase cpu)))
    (if (or (= code +exc-refused+) (= ib 0))
        (setf (ns32k-stop cpu) (if (= code +exc-refused+) 2 1))
        (let* ((vec (ns32k-exc-vector code))
               (desc (ns32k-r32 cpu (n32 (+ ib (n32 (* vec 4))))))
               (new-mod (logand desc #xFFFF))
               (off (logand (ash desc -16) #xFFFF))
               (old-psr (ns32k-psr cpu))
               (old-mod (ns32k-mod cpu))
               (save-pc (if (or (= code +exc-svc+) (= code +exc-bpt+) (= code +exc-flg+))
                            (ns32k-pc cpu)
                            (ns32k-pc cpu))))
          ;; switch to supervisor mode and SP0
          (setf (ns32k-psr cpu) (logand old-psr (logand #xFFFF (lognot (logior +psr-u+ +psr-s+ +psr-t+ +psr-p+ +psr-i+)))))
          (ns32k-push16 cpu old-psr)
          (ns32k-push16 cpu old-mod)
          (ns32k-push32 cpu save-pc)
          (setf (ns32k-mod cpu) new-mod
                (ns32k-sb cpu) (ns32k-r32 cpu (the (unsigned-byte 32) new-mod))
                (ns32k-pc cpu) (n32 (+ (ns32k-r32 cpu (n32 (+ new-mod 8))) off))
                (ns32k-npc cpu) (ns32k-pc cpu)
                (ns32k-exc cpu) 0))))
  0)
