;;;; misc.lisp - unit tests for the IA-32 misc forms (src/isa/x86/ia32/misc.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.i386)

(defvar *checks* 0)
(defvar *failed* 0)

(defun check (what got want)
  (setq *checks* (+ *checks* 1))
  (unless (equal got want)
    (setq *failed* (+ *failed* 1))
    (format t "FAIL ~A: got ~S, want ~S~%" what got want)))

(defun run-form (cpu name &rest args)
  (let ((f (i386-form name)))
    (apply (x86f-fn f) cpu args)))

;; All 44 newly implemented IA-32 misc forms have non-unread definitions
(let ((misc-forms '(arpl.r/m16.r16 clrssbsy.m64 rm rm~2 rm~3 rm~4 rm~5 eretu incsspd.r32
                    invpcid.r32.m128 lock lsl.r32.r32/m16 monitor mwait pconfig ptwrite.r32/m32
                    rdpid.r32 rdpmc rdrand.r16 rdrand.r32 rdseed.r16 rdseed.r32 rdtscp
                    saveprevssp setssbsy sysenter sysexit m~4 m~5 wbnoinvd wrmsrns
                    xabort.imm8 xend xgetbv xresldtrk xrstor.mem xrstors.mem xsave.mem
                    xsavec.mem xsaveopt.mem xsaves.mem xsetbv xsusldtrk xtest)))
  (check "misc forms all read"
         (count-if (lambda (n)
                     (let ((f (i386-form n)))
                       (or (null f) (x86f-unread f))))
                   misc-forms)
         0))

;; ARPL r/m16, r16: RPL adjust when dest.RPL < src.RPL, else clear ZF
(let ((cpu (make-i386)))
  (i386-set-reg cpu 0 32 #x12340011) ; AX = #x0011 (RPL 1)
  (i386-set-reg cpu 1 32 #x00000023) ; CX = #x0023 (RPL 3)
  (run-form cpu 'arpl.r/m16.r16 0 1)
  (check "arpl adjust ax" (i386-reg cpu 0 32) #x12340013)
  (check "arpl adjust zf" (i386-flag cpu 'zf) 1)
  (i386-set-reg cpu 1 32 #x00000022) ; CX = #x0022 (RPL 2 < 3)
  (run-form cpu 'arpl.r/m16.r16 0 1)
  (check "arpl keep ax" (i386-reg cpu 0 32) #x12340013)
  (check "arpl keep zf" (i386-flag cpu 'zf) 0))

;; LSL r32, r32/m16: flat mode limit #xFFFFFFFF for non-null selector, unchanged + ZF=0 for null
(let ((cpu (make-i386)))
  (i386-set-reg cpu 0 32 #xDEADBEEF)
  (i386-set-reg cpu 1 32 #x0018)
  (run-form cpu 'lsl.r32.r32/m16 0 1)
  (check "lsl valid eax" (i386-reg cpu 0 32) #xFFFFFFFF)
  (check "lsl valid zf" (i386-flag cpu 'zf) 1)
  (i386-set-reg cpu 0 32 #xCAFEBABE)
  (i386-set-reg cpu 1 32 #x0003) ; null selector with RPL 3
  (run-form cpu 'lsl.r32.r32/m16 0 1)
  (check "lsl null eax" (i386-reg cpu 0 32) #xCAFEBABE)
  (check "lsl null zf" (i386-flag cpu 'zf) 0))

;; VERR / VERW (m~4 / m~5)
(let ((cpu (make-i386)))
  (i386-set-reg cpu 0 32 #x0008)
  (run-form cpu 'm~4 0)
  (check "verr valid zf" (i386-flag cpu 'zf) 1)
  (run-form cpu 'm~5 0)
  (check "verw valid zf" (i386-flag cpu 'zf) 1)
  (i386-set-reg cpu 0 32 #x0002)
  (run-form cpu 'm~4 0)
  (check "verr null zf" (i386-flag cpu 'zf) 0)
  (run-form cpu 'm~5 0)
  (check "verw null zf" (i386-flag cpu 'zf) 0))

;; RDPMC: default hook returns 0 in EAX:EDX
(let ((cpu (make-i386)))
  (i386-set-reg cpu 0 32 #x11111111)
  (i386-set-reg cpu 2 32 #x22222222)
  (run-form cpu 'rdpmc)
  (check "rdpmc eax" (i386-reg cpu 0 32) 0)
  (check "rdpmc edx" (i386-reg cpu 2 32) 0))

;; SYSENTER / SYSEXIT: #GP when SYSENTER_CS == 0; sets ESP/EIP when configured
(let ((cpu (make-i386)))
  (run-form cpu 'sysenter)
  (check "sysenter null cs fault" (i386-fault cpu) 14)
  (setf (i386-fault cpu) 0
        (i386-sysenter-cs cpu) #x0008
        (i386-sysenter-esp cpu) #x80001000
        (i386-sysenter-eip cpu) #xC0002000)
  (run-form cpu 'sysenter)
  (check "sysenter fault" (i386-fault cpu) 0)
  (check "sysenter esp" (i386-reg cpu 4 32) #x80001000)
  (check "sysenter eip" (i386-neip cpu) #xC0002000)
  (i386-set-reg cpu 1 32 #x0012FF00)
  (i386-set-reg cpu 2 32 #x00401000)
  (run-form cpu 'sysexit)
  (check "sysexit fault" (i386-fault cpu) 0)
  (check "sysexit esp" (i386-reg cpu 4 32) #x0012FF00)
  (check "sysexit eip" (i386-neip cpu) #x00401000))

;; LOCK prefix: no register or flag change
(let ((cpu (make-i386)))
  (i386-set-reg cpu 0 32 #xAABBCCDD)
  (run-form cpu 'lock)
  (check "lock eax" (i386-reg cpu 0 32) #xAABBCCDD)
  (check "lock fault" (i386-fault cpu) 0))

;; CVTPI2PS (rm~2), CVTPS2PI (rm~3), CVTTPS2PI (rm~5)
(let ((cpu (make-i386)))
  ;; upper 64 bits of XMM0 preserved by CVTPI2PS
  (setf (aref (i386-xmm cpu) 0) (ash #x1122334455667788 64))
  ;; MM1 = (3, -5) = #xFFFFFFFB_00000003
  (x86-set-mmreg cpu 1 (logior 3 (ash #xFFFFFFFB 32)))
  (run-form cpu 'rm~2 0 1)
  (let ((x0 (aref (i386-xmm cpu) 0)))
    (check "cvtpi2ps lo" (logand x0 #xFFFFFFFF) #x40400000)         ; 3.0f
    (check "cvtpi2ps hi" (ldb (byte 32 32) x0) #xC0A00000)          ; -5.0f
    (check "cvtpi2ps upper" (ldb (byte 64 64) x0) #x1122334455667788))
  ;; XMM2 = (2.75f = #x40300000, -3.75f = #xC0700000)
  (setf (aref (i386-xmm cpu) 2) (logior #x40300000 (ash #xC0700000 32)))
  (run-form cpu 'rm~3 3 2)
  (check "cvtps2pi lo" (logand (x86-mmreg cpu 3) #xFFFFFFFF) 3)
  (check "cvtps2pi hi" (ldb (byte 32 32) (x86-mmreg cpu 3)) #xFFFFFFFC) ; -4
  (run-form cpu 'rm~5 4 2)
  (check "cvttps2pi lo" (logand (x86-mmreg cpu 4) #xFFFFFFFF) 2)
  (check "cvttps2pi hi" (ldb (byte 32 32) (x86-mmreg cpu 4)) #xFFFFFFFD)) ; -3

(format t "~D of ~D checks failed~%" *failed* *checks*)
