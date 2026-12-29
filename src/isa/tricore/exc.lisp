;;;; exc.lisp - Infineon TriCore BTV trap and BIV interrupt dispatch, reset.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [TC162ARCH] Vol. 1, 5 (Interrupt System) and 6 (Trap System). Exception
;;;; codes +exc-mmu+ (1) .. +exc-nmi+ (8) are the trap classes 0..7.
;;;;
;;;; Trap entry, 6.2: save the upper context; A[11] <- the return address: the
;;;; trapping instruction, but the next one after SYSCALL (an asynchronous trap
;;;; is taken between instructions, where the PC is the next one); D[15] <- TIN;
;;;; A[10] <- ISP when PSW.IS was 0; PSW.IO 2, IS 1, PRS 0, CDC 0, CDE 1, GW 0,
;;;; S <- SYSCON.TS; ICR.IE 0; PC <- BTV | class * 32. An empty free list makes
;;;; the entry an FCU trap, which saves nothing.
;;;;
;;;; Interrupt entry, 5.4, when ICR.IE = 1 and ICR.PIPN > ICR.CCPN: the same
;;;; with S <- SYSCON.IS and ICR.CCPN <- PIPN; PC <- BIV | PIPN * 32, or * 8
;;;; when BIV.VSS is 1.

(in-package :isa.tricore)

(defun tc-raise-irq (cpu prio)
  "Assert pending interrupt with priority PRIO (1..255) into ICR.PIPN."
  (declare (type tricore cpu) (type (unsigned-byte 8) prio))
  (let* ((icr (tricore-icr cpu))
         (cur (bit-field icr +icr-pipn-shift+ 8)))
    (when (> prio cur)
      (setf (tricore-icr cpu)
            (logior (logand icr #xFF00FFFF) (ash prio +icr-pipn-shift+)))))
  0)

(defun tc-clear-irq (cpu)
  "Clear pending interrupt priority (ICR.PIPN <- 0)."
  (declare (type tricore cpu))
  (setf (tricore-icr cpu) (logand (tricore-icr cpu) #xFF00FFFF))
  0)

(defun tc-irq-pending-p (cpu)
  "Return pending interrupt priority (1..255) if deliverable (ICR.IE=1 and PIPN > CCPN), else 0."
  (declare (type tricore cpu))
  (let ((icr (tricore-icr cpu)))
    (if (= (logand icr (tc-ie-mask cpu)) 0)
        0
        (let ((pipn (bit-field icr +icr-pipn-shift+ 8))
              (ccpn (logand icr +icr-ccpn-mask+)))
          (if (and (/= pipn 0) (> pipn ccpn)) pipn 0)))))

(defun tc-enter-handler (cpu old-psw s vec)
  "The state a handler starts in: the interrupt stack, PSW (S is its safety bit), ICR.IE 0, and PC = VEC."
  (declare (type tricore cpu) (type (unsigned-byte 32) old-psw vec) (type (unsigned-byte 1) s))
  (when (= (bit-at old-psw 9) 0)
    (setf (aref (tricore-a cpu) 10) (tricore-isp cpu)))
  (setf (tricore-psw cpu) (logior (logand old-psw #xFFFF0000) (ash s 14) #x00000A80))
  (tc-set-ie cpu 0)
  (setf (tricore-waiting cpu) 0
        (tricore-pc cpu) vec
        (tricore-npc cpu) vec)
  0)

(defun tc-trap-vector (cpu class)
  (declare (type tricore cpu) (type (unsigned-byte 8) class))
  (logior (logand (tricore-btv cpu) #xFFFFFFFE) (ash class 5)))

(defun tc-take-trap (cpu code tin)
  "Deliver TriCore trap CODE (+exc-mmu+..+exc-nmi+) with TIN through BTV."
  (declare (type tricore cpu) (type (unsigned-byte 8) code tin))
  (let ((old-psw (tricore-psw cpu))
        (ts (bit-at (tricore-syscon cpu) 4))
        (ret-pc (if (= code +exc-syscall+) (tricore-npc cpu) (tricore-pc cpu))))
    (declare (type (unsigned-byte 32) old-psw ret-pc) (type (unsigned-byte 1) ts))
    (setf (tricore-exc cpu) 0)
    (cond ((= (logand (tricore-fcx cpu) +pcxi-pcx-mask+) 0)
           (setf (aref (tricore-d cpu) 15) +tin-fcu+)
           (tc-enter-handler cpu old-psw ts (tc-trap-vector cpu (- +exc-ctx+ 1))))
          (t
           (tc-save-upper-ctx cpu)
           (setf (aref (tricore-a cpu) 11) ret-pc
                 (aref (tricore-d cpu) 15) tin)
           (tc-enter-handler cpu old-psw ts (tc-trap-vector cpu (logand (- code 1) 7))))))
  0)

(defun tc-take-interrupt (cpu prio)
  "Deliver TriCore hardware interrupt at priority PRIO (1..255) through BIV."
  (declare (type tricore cpu) (type (unsigned-byte 8) prio))
  (let* ((old-psw (tricore-psw cpu))
         (biv (tricore-biv cpu))
         (shift (if (/= (logand biv 1) 0) 3 5)))
    (declare (type (unsigned-byte 32) old-psw biv) (type (unsigned-byte 8) shift))
    (cond ((= (logand (tricore-fcx cpu) +pcxi-pcx-mask+) 0)
           (tc-take-trap cpu +exc-ctx+ +tin-fcu+))
          (t
           (tc-save-upper-ctx cpu)
           (setf (aref (tricore-a cpu) 11) (tricore-pc cpu))
           (tc-enter-handler cpu old-psw (bit-at (tricore-syscon cpu) 3)
                             (logior (logand biv #xFFFFFFFE) (ash prio shift)))
           (tc-set-ccpn cpu prio)
           (tc-clear-irq cpu))))
  0)

(defun tc-take-fcd (cpu)
  "The FCD trap, once the operation that used LCX's area is complete: PC is where it went."
  (declare (type tricore cpu))
  (when (= (tricore-fcd cpu) 1)
    (setf (tricore-fcd cpu) 0)
    (if (/= (tricore-sys-mode cpu) 0)
        (tc-take-trap cpu +exc-ctx+ +tin-fcd+)
        (tc-fault cpu +exc-ctx+ +tin-fcd+)))
  0)

(defun tc-reset (cpu pc cpuid rev)
  "Architectural reset of a TriCore of revision REV (Supervisor mode, MPU off, ICR=0, PC=PC)."
  (declare (type tricore cpu) (type (unsigned-byte 32) pc cpuid) (type (unsigned-byte 8) rev))
  (dotimes (i 16)
    (setf (aref (tricore-d cpu) i) 0
          (aref (tricore-a cpu) i) 0))
  (dotimes (i 36) (setf (aref (tricore-dprs cpu) i) 0))
  (dotimes (i 20) (setf (aref (tricore-cprs cpu) i) 0))
  (dotimes (i 8)
    (setf (aref (tricore-dpre cpu) i) 0
          (aref (tricore-dpwe cpu) i) 0
          (aref (tricore-cpxe cpu) i) 0))
  (dotimes (i 16384) (setf (aref (tricore-csfr cpu) i) 0))
  (setf (tc-dbgtcr) 1
        (aref (tricore-csfr cpu) (ash #x8100 -2)) #x300   ; PMA0, PMA1, PMA2
        (aref (tricore-csfr cpu) (ash #x8104 -2)) #x300
        (aref (tricore-csfr cpu) (ash #x8108 -2)) #xC000)
  (setf (tricore-psw cpu) #x00000B80
        (tricore-pcxi cpu) 0
        (tricore-fcx cpu) 0
        (tricore-lcx cpu) 0
        (tricore-syscon cpu) 0
        (tricore-btv cpu) 0
        (tricore-biv cpu) 0
        (tricore-icr cpu) 0
        (tricore-isp cpu) 0
        (tricore-cpu-id cpu) cpuid
        (tricore-core-id cpu) 0
        (tricore-pc cpu) pc
        (tricore-npc cpu) pc
        (tricore-exc cpu) 0
        (tricore-tin cpu) 0
        (tricore-stop cpu) 0
        (tricore-refused cpu) 0
        (tricore-rev cpu) rev
        (tricore-fcd cpu) 0
        (tricore-waiting cpu) 0
        (tricore-endinit cpu) 0)
  0)
