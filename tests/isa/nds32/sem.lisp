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
      (check "fexti33" (aref (nds32-r cpu) 0) 4))

    ;; 4. From [GDB-NDS32] interp.c, by hand
    (let* ((cpu (make-nds32)) (r (nds32-r cpu)))
      ;; bmski33 keeps the one bit: 0Dh & (1 << 2)
      (setf (aref r 0) #xD)
      (run-seq cpu (nds-asm 'bmski33 :rt3 0 :ia3u 2))
      (check "bmski33" (aref r 0) 4)
      ;; the link is written whether the branch is taken or not
      (setf (aref r 1) 0 (aref r 5) 1 (aref r 30) 1)
      (run-seq cpu (nds-asm 'jralnez :rt 5 :rb 1))
      (check "jralnez link" (aref r 5) #x1004)
      (check "jralnez pc" (nds32-pc cpu) #x1004)
      (run-seq cpu (nds-asm 'bltzal :rt 1 :i16s1 8))
      (check "bltzal link" (aref r 30) #x1004)
      (check "bltzal pc" (nds32-pc cpu) #x1004)
      (run-seq cpu (nds-asm 'bgezal :rt 1 :i16s1 8))
      (check "bgezal pc" (nds32-pc cpu) #x1010)
      ;; the string instructions number bytes as memory does: 41h is byte 1 of
      ;; 11224100h little-endian, byte 2 big-endian; of 11 22 41 00 and 11 33 41 01
      ;; the first mismatch is byte 1 and the last byte 3 big-endian, 0 and 2 little
      (setf (aref r 1) #x11224100 (aref r 2) #x11334101)
      (run-seq cpu (nds-asm 'ffmism :rt 3 :ra 1 :rb 2))
      (check "ffmism le" (aref r 3) (wrap 32 -4))
      (run-seq cpu (nds-asm 'flmism :rt 3 :ra 1 :rb 2))
      (check "flmism le" (aref r 3) (wrap 32 -2))
      (run-seq cpu (nds-asm 'setend.b))
      (run-seq cpu (nds-asm 'ffbi :rt 3 :ra 1 :ib8u #x41))
      (check "ffbi be" (aref r 3) (wrap 32 -2))
      (run-seq cpu (nds-asm 'ffmism :rt 3 :ra 1 :rb 2))
      (check "ffmism be" (aref r 3) (wrap 32 -3))
      (run-seq cpu (nds-asm 'flmism :rt 3 :ra 1 :rb 2))
      (check "flmism be" (aref r 3) (wrap 32 -1))
      (run-seq cpu (nds-asm 'ffzmism :rt 3 :ra 1 :rb 1))
      (check "ffzmism be" (aref r 3) (wrap 32 -1))
      ;; a pair's even register is the high word: 10000h x 10000h = 1_00000000h
      (setf (aref r 1) #x10000)
      (run-seq cpu (nds-asm 'mulr64 :rt 4 :ra 1 :rb 1))
      (check "mulr64 be" (aref r 4) 1)
      (run-seq cpu (nds-asm 'setend.l))
      (run-seq cpu (nds-asm 'mulr64 :rt 4 :ra 1 :rb 1))
      (check "mulr64 le" (aref r 5) 1)
      ;; mult32 leaves d1.hi
      (nds-usr-write cpu 3 #x55)
      (setf (aref r 1) 6 (aref r 2) 7)
      (run-seq cpu (nds-asm 'mult32 :dt 1 :ra 1 :rb 2))
      (check "mult32 lo" (nds-usr-read cpu 2) 42)
      (check "mult32 hi" (nds-usr-read cpu 3) #x55)
      ;; divr with rd = rt keeps the quotient
      (setf (aref r 1) 17 (aref r 2) 5)
      (run-seq cpu (nds-asm 'divr :rt 3 :rd 3 :ra 1 :rb 2))
      (check "divr rt=rd" (aref r 3) 3)
      ;; bse: N = 4, M + 1 = 8 of 12345678h is 23h, N goes to 12; past the word
      ;; (N = 24, 12 bits) 78h is the top of the field, 4 more bits wait (M = 3, the
      ;; field's own M in 20:16), underflow and refill set
      (setf (aref r 1) #xFFFFFFFF (aref r 2) #x12345678 (aref r 3) #x704)
      (run-seq cpu (nds-asm 'bse :rt 1 :ra 2 :rb 3))
      (check "bse" (aref r 1) #x23)
      (check "bse rb" (aref r 3) #x70C)
      (setf (aref r 3) #xB18)
      (run-seq cpu (nds-asm 'bse :rt 1 :ra 2 :rb 3))
      (check "bse underflow" (aref r 1) #x780)
      (check "bse underflow rb" (aref r 3) #xC00B0300)
      (setf (aref r 2) #x90000000)
      (run-seq cpu (nds-asm 'bse :rt 1 :ra 2 :rb 3))
      (check "bse rest" (aref r 1) #x789)
      (check "bse rest rb" (aref r 3) #x000B0B04)
      (setf (aref r 1) 0 (aref r 2) #xAB (aref r 3) #x704)
      (run-seq cpu (nds-asm 'bsp :rt 1 :ra 2 :rb 3))
      (check "bsp" (aref r 1) #x0AB00000)
      ;; smwzb stops after a zero byte, ra moves by the whole list; lmwa checks the address
      (setf (aref r 1) #x44434241 (aref r 2) #x00FF0045 (aref r 3) #x11111111 (aref r 4) #x3000)
      (nds-w32 cpu #x3004 #xEEEEEEEE)
      (nds-w32 cpu #x3008 #xEEEEEEEE)
      (run-seq cpu (nds-asm 'smwzb :rt 1 :ra 4 :re 3 :enb4 0 :abm 1))
      (check "smwzb first" (nds-r32 cpu #x3000) #x44434241)
      (check "smwzb zero" (nds-r32 cpu #x3004) #xEEEE0045)
      (check "smwzb after" (nds-r32 cpu #x3008) #xEEEEEEEE)
      (check "smwzb ra" (aref r 4) #x300C)
      (setf (aref r 4) #x3000 (aref r 5) 0 (aref r 6) 0 (aref r 7) 7)
      (run-seq cpu (nds-asm 'lmwzb :rt 5 :ra 4 :re 7 :enb4 0 :abm 0))
      (check "lmwzb zero word" (aref r 6) #xEEEE0045)
      (check "lmwzb after" (aref r 7) 7)
      (setf (aref r 4) #x3002)
      (run-seq cpu (nds-asm 'lmwa :rt 5 :ra 4 :re 6 :enb4 0 :abdim 0))
      (check "lmwa misaligned" (nds32-exc cpu) +exc-align+))

    ;; 5. [RVP-0911] KHMBB: -1 x -1 is 7FFFh with OV; KSLRAW.u: a count of -32 shifts 31,
    ;;    ((7FFFFFFFh >> 30) + 1) >> 1 = 1
    (let* ((cpu (make-nds32)) (r (nds32-r cpu)))
      (setf (aref r 1) #x8000)
      (run-seq cpu (nds-asm 'khmbb :rt 3 :ra 1 :rb 1))
      (check "khmbb" (aref r 3) #x7FFF)
      (run-seq cpu (nds-asm 'rdov :rt 4))
      (check "khmbb ov" (aref r 4) 1)
      (setf (aref r 1) #x7FFFFFFF (aref r 2) #x20)
      (run-seq cpu (nds-asm 'kslraw.u :rt 3 :ra 1 :rb 2))
      (check "kslraw.u -32" (aref r 3) 1)))

  (format t "~A (NDS32 integer/Perf/String/Sat/bi-endian/atomic/16-bit semantics verified)~%"
          (if ok "PASS" "FAIL"))
  (unless ok (error "nds32_sem failed")))
