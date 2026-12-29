;;;; exc.lisp - TI TMS320C6000 interrupts, exceptions, reset and test start.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [TIC6X-CPU] chapters 5 and 6. The interrupt service table starts at ISTP.ISTB; entry
;;;; M is at M times 32 bytes. An interrupt is taken between packets when no branch is in
;;;; its delay slots; what started before completes, and the first packet of the service
;;;; routine runs nine cycles later. In C64x+ a taken interrupt saves TSR in ITSR, an NMI or
;;;; an exception in NTSR, and B IRP or B NRP brings it back at the branch's target.

(in-package :isa.c6x)

(defconstant +efr-sxf+ #x00000001)
(defconstant +efr-ixf+ #x00000002)
(defconstant +efr-exf+ #x40000000)
(defconstant +efr-nxf+ #x80000000)

(defconstant +ierr-opx+ #x008)
(defconstant +ierr-rcx+ #x010)
(defconstant +ierr-rax+ #x020)
(defconstant +ierr-prx+ #x040)
(defconstant +ierr-lbx+ #x080)

(defc6xfn go-vector (entry)
  "The first packet of the service routine of table entry ENTRY runs nine cycles from now."
  (let ((target (wrap 32 (+ (logand (reg cr +cr-istp+) #xFFFFFC00) (* 32 entry)))))
    (setf (c6x-pc cpu) target (c6x-npc cpu) target)
    (dotimes (i 8) (setf (aref (c6x-br-on cpu) i) 0))
    (setf (c6x-br-left cpu) 0 (c6x-idle cpu) 0 (c6x-stall cpu) 9 (c6x-lp-on cpu) 0)
    0))

;;; ---- Interrupts ----

(defc6xfn pending-interrupt ()
  "The number of the interrupt to take now: 1 NMI, 4-15 maskable, 0 none."
  (let ((flags (logand (reg cr +cr-ifr+) (reg cr +cr-ier+)))
        (exceptions (feature-case (:c64xp (logand (reg cr +cr-tsr+) +tsr-gee+)) (t 0))))
    (cond
      ((or (/= (c6x-br-left cpu) 0) (= (logand (reg cr +cr-ier+) 2) 0)) 0)
      ((and (= exceptions 0) (/= (logand flags 2) 0)) 1)
      ((= (logand (reg cr +cr-csr+) 1) 0) 0)
      (t (c6x-highest (logand flags #xFFF0))))))

(defc6xfn take-interrupt (m)
  (let ((pc (c6x-pc cpu)))
    (set-reg cr +cr-ifr+ (logand (reg cr +cr-ifr+) (logxor (ash 1 m) #xFFFFFFFF)))
    (if (= m 1)
        (progn
          (set-reg cr +cr-nrp+ pc)
          (set-reg cr +cr-ier+ (logand (reg cr +cr-ier+) #xFFFFFFFD))
          (feature-case
            (:c64xp
             (let ((tsr (reg cr +cr-tsr+)))
               (set-reg cr +cr-ntsr+ (logior tsr +ntsr-hwe+))
               (set-reg cr +cr-tsr+ (logior (logand tsr #x15) +tsr-int+))))
            (t nil)))
        (progn
          (set-reg cr +cr-irp+ pc)
          (feature-case
            (:c64xp
             (let ((tsr (reg cr +cr-tsr+)))
               (set-reg cr +cr-itsr+ tsr)
               (set-reg cr +cr-tsr+ (logior (logand tsr #x14) +tsr-int+))
               (mcall same-gie +cr-tsr+)))
            (t (let ((csr (reg cr +cr-csr+)))
                 (set-reg cr +cr-csr+ (logior (logand csr #xFFFFFFFC) (ash (logand csr 1) 1))))))))
    (mcall go-vector m)))

(defc6xfn return-context (kind)
  "What B IRP and B NRP restore, at their target."
  (cond
    ((= kind +br-irp+)
     (feature-case
       (:c64xp (set-reg cr +cr-tsr+ (logior (logand (reg cr +cr-itsr+) #xFFFF) (logand (reg cr +cr-tsr+) +tsr-gee+)))
               (mcall same-gie +cr-tsr+))
       (t (let ((csr (reg cr +cr-csr+)))
            (set-reg cr +cr-csr+ (logior (logand csr #xFFFFFFFE) (ldb (byte 1 1) csr)))))))
    ((= kind +br-nrp+)
     (set-reg cr +cr-ier+ (logior (reg cr +cr-ier+) 2))
     (feature-case
       (:c64xp (set-reg cr +cr-tsr+ (logior (logand (reg cr +cr-ntsr+) #xFFFF) (logand (reg cr +cr-tsr+) +tsr-gee+)))
               (mcall same-gie +cr-tsr+))
       (t nil))))
  0)

(defc6xfn irq (m)
  "The interrupt line M (4-15) rose."
  (set-reg cr +cr-ifr+ (logior (reg cr +cr-ifr+) (ash 1 (logand m 15))))
  0)
(defc6xfn nmi ()
  "NMI rose: an exception once TSR.GEE is set, an interrupt before."
  (feature-case
    (:c64xp (if (/= (logand (reg cr +cr-tsr+) +tsr-gee+) 0)
                (set-reg cr +cr-efr+ (logior (reg cr +cr-efr+) +efr-nxf+))
                (set-reg cr +cr-ifr+ (logior (reg cr +cr-ifr+) 2))))
    (t (set-reg cr +cr-ifr+ (logior (reg cr +cr-ifr+) 2))))
  0)
(defc6xfn excep ()
  "The external exception input of C64x+ rose."
  (set-reg cr +cr-efr+ (logior (reg cr +cr-efr+) +efr-exf+))
  0)

;;; ---- Exceptions (C64x+) ----

(defc6xfn note-exception (code)
  "Instruction exception CODE: C64x+ records it in EFR and IERR. Without exceptions, or for a
   case the manual leaves undefined, the CPU stops with the code."
  (feature-case
    (:c64xp
     (let ((ierr (case code
                   (#.+exc-illegal+ +ierr-opx+)
                   (#.+exc-privilege+ (logior +ierr-opx+ +ierr-prx+))
                   (#.+exc-access+ (logior +ierr-rax+ +ierr-prx+))
                   (#.+exc-loop+ +ierr-lbx+)
                   (#.+exc-conflict+ +ierr-rcx+)
                   (t 0))))
       (cond
         ((or (= code +exc-swe+) (= code +exc-swenr+))
          (set-reg cr +cr-efr+ (logior (reg cr +cr-efr+) +efr-sxf+))
          (setf (c6x-trap cpu) (logior (c6x-trap cpu) (if (= code +exc-swe+) 1 2))))
         ((and (/= ierr 0) (/= (logand (reg cr +cr-tsr+) +tsr-gee+) 0))
          (set-reg cr +cr-ierr+ (logior (reg cr +cr-ierr+) ierr))
          (set-reg cr +cr-efr+ (logior (reg cr +cr-efr+) +efr-ixf+))
          (setf (c6x-trap cpu) (logior (c6x-trap cpu) 4)))
         (t (setf (c6x-stop cpu) 2)))
       0))
    (t (setf (c6x-stop cpu) 2) 0)))

(defc6xfn take-exception ()
  "At the end of a packet: the exception to take, if any. C6X-TRAP holds what the packet
   raised: 1 SWE, 2 SWENR, 4 an internal exception."
  (feature-case
    (:c64xp
     (let* ((trap (c6x-trap cpu)) (tsr (reg cr +cr-tsr+)) (efr (reg cr +cr-efr+))
            (outside (if (= (logand (reg cr +cr-ier+) 2) 0)
                         0
                         (logior (logand efr +efr-nxf+)
                                 (if (/= (logand tsr +tsr-xen+) 0) (logand efr +efr-exf+) 0))))
            (pc (c6x-pc cpu)))
       (setf (c6x-trap cpu) 0)
       (when (and (/= (logand tsr +tsr-gee+) 0) (or (/= trap 0) (/= outside 0)))
         (let ((saved (logior tsr (if (/= (c6x-br-left cpu) 0) +tsr-ib+ 0)))
               ;; Supervisor mode, no interrupts, processing an exception.
               (new (logior (logand tsr #x14) +tsr-exc+)))
           (set-reg cr +cr-tsr+ new)
           (cond
             ((/= (logand tsr +tsr-exc+) 0)
              ;; An exception in an exception goes to the reset vector and spares NTSR and NRP.
              (set-reg cr +cr-itsr+ (logand saved #xFFFF))
              (set-reg cr +cr-irp+ pc)
              (set-reg cr +cr-ier+ (logand (reg cr +cr-ier+) #xFFFFFFFD))
              (mcall go-vector 0))
             ((and (= trap 2) (= outside 0))
              (set-reg cr +cr-tsr+ (logior new +tsr-ib+))
              (mcall go-vector 1)
              (setf (c6x-pc cpu) (reg cr +cr-rep+) (c6x-npc cpu) (reg cr +cr-rep+)))
             (t
              (set-reg cr +cr-ntsr+
                       (logior saved
                               (if (/= (logand trap 2) 0) +tsr-ib+ 0)
                               (if (or (/= (logand trap 4) 0) (/= outside 0)) +ntsr-hwe+ 0)))
              (set-reg cr +cr-nrp+ pc)
              (when (/= (logand outside +efr-nxf+) 0)
                (set-reg cr +cr-ier+ (logand (reg cr +cr-ier+) #xFFFFFFFD)))
              (mcall go-vector 1)))
           (mcall same-gie +cr-tsr+)
           1))
       0))
    (t (setf (c6x-trap cpu) 0) 0)))

;;; ---- Reset ----

(defc6xfn reset ()
  "The state after the reset pin [TIC6X-CPU] 5.3.4.1: general registers are undefined there."
  (dotimes (i 32)
    (set-reg a i 0)
    (set-reg b i 0)
    (set-reg cr i 0))
  (set-reg cr +cr-csr+ (logior (ash (model-value :cpu-id) 24) #x100)) ; little-endian
  (set-reg cr +cr-ier+ 1)
  (set-reg cr +cr-gfpgfr+ #x0700001D) ; GF(2^8), polynomial 1Dh
  (dotimes (i 16)
    (setf (aref (c6x-pw-a cpu) i) 0 (aref (c6x-pw-b cpu) i) 0
          (aref (c6x-cw-mask cpu) i) 0 (aref (c6x-co-mask cpu) i) 0
          (aref (c6x-if-clr cpu) i) 0))
  (dotimes (i 8) (setf (aref (c6x-br-on cpu) i) 0))
  (dotimes (i 4) (setf (aref (c6x-lq-n cpu) i) 0))
  (setf (c6x-pc cpu) 0 (c6x-npc cpu) 0
        (c6x-ll-valid cpu) 0 (c6x-ll-addr cpu) 0 (c6x-ll-data cpu) 0
        (c6x-exc cpu) 0 (c6x-stop cpu) 0 (c6x-refused cpu) 0 (c6x-trap cpu) 0
        (c6x-cycle cpu) 0 (c6x-stall cpu) 0 (c6x-idle cpu) 0 (c6x-left cpu) 0
        (c6x-br-left cpu) 0 (c6x-sq-n cpu) 0 (c6x-late cpu) 0 (c6x-lag cpu) 0
        (c6x-tsc cpu) 0 (c6x-tsc-on cpu) 0
        ;; no write of ILC or RILC is less than four cycles old
        (c6x-lp-on cpu) 0 (c6x-lp-back cpu) 0 (c6x-quiet cpu) 0
        (c6x-lp-ilc-at cpu) #x80000000 (c6x-lp-rilc-at cpu) #x80000000)
  0)

(defc6xfn start (pc sp)
  "Reset, then PC and the stack pointer B15."
  (mcall reset)
  (set-reg b 15 sp)
  (setf (c6x-pc cpu) pc (c6x-npc cpu) pc)
  0)
