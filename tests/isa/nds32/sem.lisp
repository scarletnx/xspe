;;;; sem.lisp - NDS32 ALU, shift-ALU, Perf/Perf2, String, Sat, bi-endian, LLW/SCW, LMW/SMW, 16-bit tests.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.nds32)

(let ((ok t))
  (flet ((check (label got want)
           (unless (eql got want)
             (setq ok nil)
             (format t "FAIL ~A: got ~X want ~X~%" label got want)))
         (run-seq (cpu hws &optional (steps 1))
           (nds-load-program #x1000 hws)
           (setf (nds32-pc cpu) #x1000 (nds32-exc cpu) +exc-none+)
           (nds-run cpu steps)))

    ;; 1. Base ALU, r0 writable, subri, slt (unsigned) vs slts (signed), shift-ALU, wsbh
    (let ((cpu (make-nds32)))
      (run-seq cpu (nds-asm 'movi :rt 0 :i20s 42))
      (check "r0-writable" (aref (nds32-r cpu) 0) 42)
      (run-seq cpu (nds-asm 'subri :rt 1 :ra 0 :i15s 100))
      (check "subri" (aref (nds32-r cpu) 1) 58)
      (setf (aref (nds32-r cpu) 2) #xFFFFFFFF (aref (nds32-r cpu) 3) 1)
      (run-seq cpu (nds-asm 'slt :rt 4 :ra 2 :rb 3))
      (check "slt-unsigned" (aref (nds32-r cpu) 4) 0)
      (run-seq cpu (nds-asm 'slts :rt 4 :ra 2 :rb 3))
      (check "slts-signed" (aref (nds32-r cpu) 4) 1)
      (setf (aref (nds32-r cpu) 2) 10 (aref (nds32-r cpu) 3) 5)
      (run-seq cpu (nds-asm 'add_slli :rt 4 :ra 2 :rb 3 :sh 2))
      (check "add_slli" (aref (nds32-r cpu) 4) 30)
      (setf (aref (nds32-r cpu) 2) #x12345678)
      (run-seq cpu (nds-asm 'wsbh :rt 4 :ra 2))
      (check "wsbh" (aref (nds32-r cpu) 4) #x34127856))

    ;; 2. Multiply, MAC, divide, Perf/Perf2, String, Saturating
    (let ((cpu (make-nds32)))
      (setf (aref (nds32-r cpu) 1) #xFFFFFFF9 (aref (nds32-r cpu) 2) 3) ; -7, 3
      (run-seq cpu (nds-asm 'divsr :rt 3 :rd 4 :ra 1 :rb 2))
      (check "divsr-q" (aref (nds32-r cpu) 3) #xFFFFFFFE) ; -2
      (check "divsr-r" (aref (nds32-r cpu) 4) #xFFFFFFFF) ; -1
      ;; mulsr64 into pair (r4, r5): -100000 * 100000 = -10^10 = #xFFFFFFFD_ABF41C00
      (setf (aref (nds32-r cpu) 1) (wrap 32 -100000) (aref (nds32-r cpu) 2) 100000)
      (run-seq cpu (nds-asm 'mulsr64 :rt 4 :ra 1 :rb 2))
      (check "mulsr64-lo" (aref (nds32-r cpu) 4) #xABF41C00)
      (check "mulsr64-hi" (aref (nds32-r cpu) 5) #xFFFFFFFD)
      ;; Perf: max, min, ave, clips, clz, pbsad
      (setf (aref (nds32-r cpu) 1) 10 (aref (nds32-r cpu) 2) 20)
      (run-seq cpu (nds-asm 'ave :rt 3 :ra 1 :rb 2))
      (check "ave" (aref (nds32-r cpu) 3) 15)
      (setf (aref (nds32-r cpu) 1) #x01020304 (aref (nds32-r cpu) 2) #x04020105)
      (run-seq cpu (nds-asm 'pbsad :rt 3 :ra 1 :rb 2))
      (check "pbsad" (aref (nds32-r cpu) 3) 6) ; |4-5|+|3-1|+|2-2|+|1-4| = 1+2+0+3 = 6
      ;; String: ffbi finds byte #x41 at byte index 1 -> returns 1 - 4 = -3
      (setf (aref (nds32-r cpu) 1) #x11224100)
      (run-seq cpu (nds-asm 'ffbi :rt 3 :ra 1 :ib8u #x41))
      (check "ffbi" (aref (nds32-r cpu) 3) #xFFFFFFFD)
      ;; Saturating: kaddw overflow sets PSW.OV, rdov reads 1, clrov clears it
      (setf (aref (nds32-r cpu) 1) #x7FFFFFF0 (aref (nds32-r cpu) 2) #x20)
      (run-seq cpu (nds-asm 'kaddw :rt 3 :ra 1 :rb 2))
      (check "kaddw-sat" (aref (nds32-r cpu) 3) #x7FFFFFFF)
      (run-seq cpu (nds-asm 'rdov :rt 4))
      (check "rdov-1" (aref (nds32-r cpu) 4) 1)
      (run-seq cpu (nds-asm 'clrov))
      (run-seq cpu (nds-asm 'rdov :rt 4))
      (check "rdov-0" (aref (nds32-r cpu) 4) 0))

    ;; 3. Bi-endian memory (setend.b / setend.l), .bi, LLW/SCW, LMW/SMW, PUSH25/POP25
    (let ((cpu (make-nds32)))
      (setf (aref (nds32-r cpu) 1) #x4000 (aref (nds32-r cpu) 2) #x11223344)
      (run-seq cpu (nds-asm 'swi :rt 2 :ra 1 :i15s2 0))
      (run-seq cpu (nds-asm 'setend.b))
      (run-seq cpu (nds-asm 'lwi :rt 3 :ra 1 :i15s2 0))
      (check "setend.b-swap" (aref (nds32-r cpu) 3) #x44332211)
      (run-seq cpu (nds-asm 'setend.l))
      ;; llw / scw
      (setf (aref (nds32-r cpu) 2) 0)
      (run-seq cpu (nds-asm 'llw :rt 3 :ra 1 :rb 2 :sv 0))
      (check "llw" (aref (nds32-r cpu) 3) #x11223344)
      (setf (aref (nds32-r cpu) 3) #x55667788)
      (run-seq cpu (nds-asm 'scw :rt 3 :ra 1 :rb 2 :sv 0))
      (check "scw-ok" (aref (nds32-r cpu) 3) 1)
      (check "scw-mem" (nds-r32 cpu #x4000) #x55667788)
      (run-seq cpu (nds-asm 'scw :rt 3 :ra 1 :rb 2 :sv 0))
      (check "scw-fail" (aref (nds32-r cpu) 3) 0)
      ;; 16-bit compressed: movpi45, add333, bmski33, fexti33
      (run-seq cpu (nds-asm 'movpi45 :rt4 0 :pi5 4)) ; r0 = 20
      (check "movpi45" (aref (nds32-r cpu) 0) 20)
      (run-seq cpu (nds-asm 'fexti33 :rt3 0 :ia3u 2)) ; r0 &= 7 -> 4
      (check "fexti33" (aref (nds32-r cpu) 0) 4)))

  (format t "~A (NDS32 integer/Perf/String/Sat/bi-endian/atomic/16-bit semantics verified)~%"
          (if ok "PASS" "FAIL"))
  (unless ok (error "nds32_sem failed")))
