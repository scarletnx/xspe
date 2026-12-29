;;;; traps.lisp - TriCore traps, contexts, interrupts and protection, against the architecture manual's rules.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [TC162ARCH] Vol. 1: Table 11 (the TINs of each class), 4 (contexts and
;;;; call depth), 5 (interrupts), 6.2 (trap entry), 10 (protection). The code
;;;; is at 1000h, BTV 2000h, BIV 4000h, ISP 7000h, and the free contexts are at
;;;; 8000h, 8040h, 8080h and 80C0h.

(in-package :isa.tricore)

(defun check-eq (label got want)
  (unless (eql got want)
    (error "FAIL ~A: got #x~X, want #x~X" label got want)))

(defun sys-cpu (forms &key (steps 1) init old)
  "A CPU after STEPS steps of FORMS in system mode, INIT applied first; TC1.6.2, or TC1.3.1 when OLD."
  (let ((cpu (make-tricore)))
    (tc-write-code #x1000 (tc-assemble forms #x1000))
    (loop for (at . link) in '((#x8000 . #x201) (#x8040 . #x202) (#x8080 . #x203) (#x80C0 . 0))
          do (tc-store 32 at link))
    (if old
        (tc131-sys-start cpu #x1000 #x2000 #x4000 #x7000 #x200 #x203)
        (tc162-sys-start cpu #x1000 #x2000 #x4000 #x7000 #x200 #x203))
    (setf (aref (tricore-a cpu) 10) #x6000)
    (when init (funcall init cpu))
    (dotimes (k steps cpu) (if old (tc131-step cpu) (tc162-step cpu)))))

(defun check-trap (label cpu class tin ret)
  (check-eq (format nil "~A: vector" label) (tricore-pc cpu) (+ #x2000 (* 32 class)))
  (check-eq (format nil "~A: TIN" label) (aref (tricore-d cpu) 15) tin)
  (when ret (check-eq (format nil "~A: return address" label) (aref (tricore-a cpu) 11) ret)))

(defmacro with-psw (v &rest more)
  `(lambda (cpu) (setf (tricore-psw cpu) ,v) ,@more))

;;; Trap entry, from user mode with the user stack and with interrupts on at priority 5
(let ((cpu (sys-cpu '((rc.syscall :const9 #x15))
                    :init (with-psw #x00000181 (setf (tricore-icr cpu) #x8005)))))
  (check-trap "syscall" cpu 6 #x15 #x1004)
  (check-eq "syscall A10" (aref (tricore-a cpu) 10) #x7000)
  (check-eq "syscall PSW" (tricore-psw cpu) #xA80)
  (check-eq "syscall ICR" (tricore-icr cpu) #x0005)
  (check-eq "syscall PCXI" (tricore-pcxi cpu) #x01700200)
  (check-eq "syscall FCX" (tricore-fcx cpu) #x201)
  (check-eq "saved PSW" (tc-load 32 #x8004) #x181)
  (check-eq "saved A10" (tc-load 32 #x8008) #x6000))

;;; Before TC1.6.1 PCXI has PCPN at 24, PIE at 23 and UL at 22, and ICR.IE is bit 8
(let ((cpu (sys-cpu '((rc.syscall :const9 1)) :old t :init (lambda (cpu) (setf (tricore-icr cpu) #x105)))))
  (check-trap "old syscall" cpu 6 1 #x1004)
  (check-eq "old PCXI" (tricore-pcxi cpu) #x05C00200))

;;; One synchronous trap a line: name, class, TIN, PSW, the instructions; the last one traps
(loop for (name class tin psw . forms) in
      '(("PRIV"  1 1 #x780 (rlc.mtcr :s1 0 :const16 #xFE20))
        ("PRIV, ENABLE from User-0" 1 1 #x380 (sys.enable))
        ("GRWP"  1 7 #xA80 (rr.mov-a :d 8 :s2 0))
        ("OPD"   2 3 #xB80 (rr2.mul-64 :d 1 :s1 0 :s2 0))
        ("ALN"   2 4 #xB80 (bo.ld-w-shortoff :s1d 0 :s2 10 :off10 1))
        ("ALN, LD.A" 2 4 #xB80 (bo.ld-a-shortoff :s1d 2 :s2 10 :off10 2))
        ("CDO"   3 2 #xBBF (b.call :disp24 8))
        ("CDU"   3 3 #xB80 (sys.svlcx) (sys.ret))
        ("CSU"   3 5 #xB81 (sys.ret))
        ("CTYP"  3 6 #xB81 (sys.svlcx) (sys.ret))
        ("OVF"   5 1 #x40000B80 (sys.trapv))
        ("SOVF"  5 2 #x20000B80 (sys.trapsv)))
      do (let ((n (length forms)))
           (check-trap name (sys-cpu forms :steps n :init (with-psw psw)) class tin (+ #x1000 (* 4 (- n 1))))))

;;; An opcode that nothing has, 000Ah
(let ((cpu (sys-cpu '((sc.mov :const8 0)) :init (lambda (cpu) (declare (ignore cpu)) (tc-store 16 #x1000 #x000A)))))
  (check-trap "IOPC" cpu 2 1 #x1000))

;;; FCU: no free context. Nothing is saved, and A11 is not promised.
(let ((cpu (sys-cpu '((b.call :disp24 8)) :init (lambda (cpu) (setf (tricore-fcx cpu) 0)))))
  (check-trap "FCU" cpu 3 4 nil))

;;; FCD: the call that uses LCX's context completes, then traps from the called function
(let ((cpu (sys-cpu '((b.call :disp24 8)) :init (lambda (cpu) (setf (tricore-lcx cpu) #x200)))))
  (check-trap "FCD" cpu 3 1 #x1010)
  (check-eq "FCDSF" (logand (tricore-syscon cpu) 1) 1))

;;; Call depth, and what RET gives back
(let ((cpu (sys-cpu '((b.call :disp24 fn) (sys.nop) fn (rlc.mov :d 8 :const16 7) (sys.ret))
                    :steps 3 :init (with-psw #x00000B80 (setf (aref (tricore-d cpu) 8) 5)))))
  (check-eq "RET PC" (tricore-pc cpu) #x1004)
  (check-eq "RET D8" (aref (tricore-d cpu) 8) 5)
  (check-eq "RET PSW" (tricore-psw cpu) #xB80)
  (check-eq "RET FCX" (tricore-fcx cpu) #x200)
  (check-eq "the call's CDC" (tricore-psw (sys-cpu '((b.call :disp24 4)))) #xB81))

;;; NEST: RFE from a function that was called
(check-trap "NEST" (sys-cpu '((b.call :disp24 2) (sys.rfe)) :steps 2) 3 7 #x1004)

;;; An interrupt of priority 10 over 5, held in WAIT until it comes, and RFE
(let ((cpu (sys-cpu '((sys.wait) (sys.nop)) :steps 3 :init (lambda (cpu) (setf (tricore-icr cpu) #x8005)))))
  (check-eq "WAIT" (tricore-pc cpu) #x1004)
  (tc-raise-irq cpu 5) (tc162-step cpu)
  (check-eq "WAIT, not over CCPN" (tricore-pc cpu) #x1004)
  (tc-raise-irq cpu 10) (tc162-step cpu)
  (check-eq "interrupt vector" (tricore-pc cpu) (+ #x4000 (* 32 10)))
  (check-eq "interrupt A11" (aref (tricore-a cpu) 11) #x1004)
  (check-eq "interrupt ICR" (tricore-icr cpu) #x000A)
  (check-eq "interrupt PCXI" (tricore-pcxi cpu) #x01700200)
  (tc-write-code #x4140 (tc-assemble '((sys.rfe)) #x4140))
  (tc162-step cpu)
  (check-eq "RFE PC" (tricore-pc cpu) #x1004)
  (check-eq "RFE ICR" (tricore-icr cpu) #x8005))

;;; The range MPU: code range 0 is 1000h..2FFFh and data range 0, read only, 6000h..60FFh, in set 0
(flet ((mpu (cpu)
         (setf (tricore-syscon cpu) 2
               (aref (tricore-cprs cpu) 0) #x1000 (aref (tricore-cprs cpu) 1) #x3000
               (aref (tricore-dprs cpu) 0) #x6000 (aref (tricore-dprs cpu) 1) #x6100
               (aref (tricore-cpxe cpu) 0) 1 (aref (tricore-dpre cpu) 0) 1)))
  (let ((cpu (sys-cpu '((bo.ld-w-shortoff :s1d 0 :s2 10 :off10 #xFC)) :init #'mpu)))
    (check-eq "MPU: a read in range" (tricore-pc cpu) #x1004))
  (check-trap "MPR" (sys-cpu '((bo.ld-w-shortoff :s1d 0 :s2 10 :off10 #x100)) :init #'mpu) 1 2 #x1000)
  (check-trap "MPW" (sys-cpu '((bo.st-w-shortoff :s1d 0 :s2 10 :off10 0)) :init #'mpu) 1 3 #x1000)
  (check-trap "MPX" (sys-cpu '((b.j :disp24 #x1800)) :steps 2 :init #'mpu) 1 4 #x4000))

;;; ENDINIT protects BTV; DEBUG does nothing while DBGSR.DE is 0
(let ((cpu (sys-cpu '((rlc.mtcr :s1 0 :const16 #xFE24) (sys.debug)) :steps 2
                    :init (lambda (cpu) (setf (tricore-endinit cpu) 1)))))
  (check-eq "ENDINIT" (tricore-btv cpu) #x2000)
  (check-eq "DEBUG" (tricore-pc cpu) #x1008))

(format t "tricore_traps: OK~%")
