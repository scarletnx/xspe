;;;; intr.lisp - NDS32 interruption stack: exception and interrupt entry, IRET.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [LINUX-NDS32] gives the bits (asm/bitfield.h), the vectors (0 reset, 7
;;;; general exception, 8 system call, 9 + n interrupt n), and what an entry
;;;; leaves (kernel/ex-entry.S, ex-exit.S): PSW.INTL counts the levels; from the
;;;; third on only OIPC keeps the PC; translation is off and AEN clear ([GCC-NDS32]
;;;; adj_intr_lvl.inc sets it again); SP_USR and SP_PRIV swap with MISC_CTL's
;;;; SP_SHADOW_EN. Which level moves the P_ registers is *(unverified: from
;;;; memory)*: here the second, as their names (previous) say.

(in-package :isa.nds32)

(defmacro nds-sr (n) `(aref (nds32-sr cpu) ,n))

(defun nds-swap-sp (cpu from to)
  "Move $sp between its two shadows when the mode goes from POM = FROM to TO."
  (declare (type nds32 cpu) (type (unsigned-byte 32) from to))
  (when (/= (bit-at (nds-sr +sr-misc-ctl+) 4) 0)
    (cond ((and (= from 0) (/= to 0))
           (setf (nds-sr +sr-sp-usr+) (aref (nds32-r cpu) 31)
                 (aref (nds32-r cpu) 31) (nds-sr +sr-sp-priv+)))
          ((and (/= from 0) (= to 0))
           (setf (nds-sr +sr-sp-priv+) (aref (nds32-r cpu) 31)
                 (aref (nds32-r cpu) 31) (nds-sr +sr-sp-usr+)))))
  nil)

(defun nds-interruption (cpu vector itype eva ret)
  "Enter VECTOR, to come back to RET. ITYPE is without its vector field."
  (declare (type nds32 cpu) (type (unsigned-byte 8) vector) (type (unsigned-byte 32) itype eva ret))
  (let* ((psw (nds-sr +sr-psw+))
         (level (ldb (byte 2 1) psw))
         (ivb (nds-sr +sr-ivb+))
         ;; GIE, INTL, POM, BE (MMU_CFG.DE = 0), IT, DT, HSS, AEN, IFCON go
         (new (logior (logand psw #xFFFF5700) #x08)))
    (when (= level 1)
      (setf (nds-sr +sr-p-ipsw+) (nds-sr +sr-ipsw+)
            (nds-sr +sr-p-ipc+) (nds-sr +sr-ipc+)
            (nds-sr +sr-p-eva+) (nds-sr +sr-eva+)
            (nds-sr +sr-p-itype+) (nds-sr +sr-itype+)
            (nds-sr +sr-p-p0+) (aref (nds32-r cpu) 26)
            (nds-sr +sr-p-p1+) (aref (nds32-r cpu) 27)))
    (if (< level 2)
        (setf (nds-sr +sr-ipsw+) psw
              (nds-sr +sr-ipc+) ret
              (nds-sr +sr-eva+) eva
              (nds-sr +sr-itype+) (logior itype (ash vector 5)))
        (setf (nds-sr +sr-oipc+) ret))
    (setf (nds-sr +sr-psw+) (logior new (ash (min 3 (+ level 1)) 1)))
    (nds-swap-sp cpu (ldb (byte 2 3) psw) 1)
    ;; IVBASE is bits 31:16, ESZ bits 15:14: an entry is 4, 16, 64 or 256 bytes
    (setf (nds32-pc cpu)
          (logior (logand ivb #xFFFF0000)
                  (wrap 16 (ash vector (+ 2 (* 2 (ldb (byte 2 14) ivb))))))
          (nds32-npc cpu) (nds32-pc cpu)
          (nds32-ll-valid cpu) 0
          (nds32-exc cpu) +exc-none+))
  nil)

(defun nds-pop-interruption (cpu)
  "What IRET does but the jump: its address."
  (declare (type nds32 cpu))
  (let* ((psw (nds-sr +sr-psw+))
         (level (ldb (byte 2 1) psw))
         (target (if (= level 3) (nds-sr +sr-oipc+) (nds-sr +sr-ipc+))))
    (declare (type (unsigned-byte 32) target))
    (if (= level 3)
        (setf (nds-sr +sr-psw+) (logior (logand psw #xFFFFFFF9) 4))
        (let ((old (nds-sr +sr-ipsw+)))
          (setf (nds-sr +sr-psw+) old)
          (nds-swap-sp cpu (ldb (byte 2 3) psw) (ldb (byte 2 3) old))
          (when (= level 2)
            (setf (nds-sr +sr-ipsw+) (nds-sr +sr-p-ipsw+)
                  (nds-sr +sr-ipc+) (nds-sr +sr-p-ipc+)
                  (nds-sr +sr-eva+) (nds-sr +sr-p-eva+)
                  (nds-sr +sr-itype+) (nds-sr +sr-p-itype+)
                  (aref (nds32-r cpu) 26) (nds-sr +sr-p-p0+)
                  (aref (nds32-r cpu) 27) (nds-sr +sr-p-p1+)))))
    target))

(defun nds-deliver (cpu)
  "Turn the exception NDS-RUN stopped at into the machine's own entry; 1, or 0 for a
   stop that is none (standby, a refused instruction). PC is still the instruction's:
   the handler of a system call adds 4 itself."
  (declare (type nds32 cpu))
  (let ((swid (ash (logand (nds32-swid cpu) #x7FFF) 16)))
    (cond ((= (nds32-exc cpu) +exc-illegal+) (nds-interruption cpu 7 1 0 (nds32-pc cpu)) 1)
          ((= (nds32-exc cpu) +exc-trap+) (nds-interruption cpu 7 (logior swid 2) 0 (nds32-pc cpu)) 1)
          ((= (nds32-exc cpu) +exc-arith+) (nds-interruption cpu 7 3 0 (nds32-pc cpu)) 1)
          ((= (nds32-exc cpu) +exc-align+) (nds-interruption cpu 7 0 (nds32-fault cpu) (nds32-pc cpu)) 1)
          ;; a coprocessor exception (6) of CPID 0, subtype 2: an IEEE one
          ((= (nds32-exc cpu) +exc-float+) (nds-interruption cpu 7 #x20006 0 (nds32-pc cpu)) 1)
          ((= (nds32-exc cpu) +exc-syscall+) (nds-interruption cpu 8 swid 0 (nds32-pc cpu)) 1)
          ((= (nds32-exc cpu) +exc-break+) (nds-interruption cpu 6 swid 0 (nds32-pc cpu)) 1)
          (t 0))))

(defun nds-interrupt (cpu n)
  "Take interrupt N between two instructions if PSW.GIE lets it: 1 when taken. A
   standby ends either way. INT_MASK and INT_PEND are the interrupt controller's."
  (declare (type nds32 cpu) (type (unsigned-byte 8) n))
  (when (= (nds32-exc cpu) +exc-standby+)
    (setf (nds32-exc cpu) +exc-none+))
  (if (and (= (nds32-exc cpu) +exc-none+) (/= (logand (nds-sr +sr-psw+) 1) 0))
      (progn (nds-interruption cpu (+ 9 n) 0 0 (nds32-pc cpu)) 1)
      0))
