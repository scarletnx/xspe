;;;; sem.lisp - MicroBlaze integer, IMM, memory, LL/SC, MSR/SPR, FSL and branch semantics.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.microblaze)

(let ((ok t) (checked 0))
  (flet ((check (label got want)
           (incf checked)
           (unless (eql got want)
             (setq ok nil)
             (format t "FAIL ~A: got #x~X want #x~X~%" label got want)))
         (run-prog (prog &key (org #x1000) (max 100) setup)
           (let ((cpu (make-microblaze)))
             (when setup (funcall setup cpu))
             (let ((end (mb-load-program prog org)))
               (mb-reset-pc cpu org)
               (mb-run cpu end max)
               cpu))))

    ;; 1. r0 hardwired zero, add/addc/addk/addkc carry propagation and MSR.C/CC mirror.
    (let ((c (run-prog '((addik 0 0 123)             ; r0 stays 0
                         (imm #xFFFF)
                         (addik 1 0 #xFFFF)          ; r1 = #xFFFFFFFF
                         (addi 2 1 1)                ; r2 = 0, C=1 (and CC=1)
                         (addik 3 0 10)              ; keep C=1
                         (addkc 4 3 0)               ; r4 = 11, keep C=1
                         (addc 5 0 0)))))            ; r5 = 1, C=0
      (check "r0-zero" (aref (mb-r c) 0) 0)
      (check "imm-ffffffff" (aref (mb-r c) 1) #xFFFFFFFF)
      (check "addi-wrap" (aref (mb-r c) 2) 0)
      (check "addkc" (aref (mb-r c) 4) 11)
      (check "addc-chain" (aref (mb-r c) 5) 1)
      (check "msr-c-clear" (logand (mb-msr c) #x80000004) 0))

    ;; 2. Reverse subtraction (rB - rA) with inverted borrow (C=1 means no borrow) + 64-bit chain.
    (let ((c (run-prog '((addik 1 0 3)               ; r1 = 3
                         (addik 2 0 10)              ; r2 = 10
                         (rsub 3 1 2)                ; r3 = 10 - 3 = 7, C=1
                         (rsub 4 2 1)                ; r4 = 3 - 10 = -7 (#xFFFFFFF9), C=0
                         (rsubc 5 0 2)               ; r5 = r2(10) - 0 - 1 (borrow) = 9, C=1
                         (rsubi 6 1 20)              ; r6 = 20 - 3 = 17, C=1
                         (rsubik 7 1 5)))))          ; r7 = 5 - 3 = 2
      (check "rsub-pos" (aref (mb-r c) 3) 7)
      (check "rsub-neg" (aref (mb-r c) 4) #xFFFFFFF9)
      (check "rsubc-borrow" (aref (mb-r c) 5) 9)
      (check "rsubi" (aref (mb-r c) 6) 17)
      (check "rsubik" (aref (mb-r c) 7) 2)
      (check "rsub-c-mirror" (logand (mb-msr c) #x80000004) #x80000004))

    ;; 3. IMM latch clears immediately after one non-IMM instruction.
    (let ((c (run-prog '((imm #x1234)
                         (addik 1 0 #x5678)          ; r1 = #x12345678
                         (addik 2 0 -1)))))          ; r2 = #xFFFFFFFF (sign-ext, not #x1234FFFF)
      (check "imm-used" (aref (mb-r c) 1) #x12345678)
      (check "imm-cleared" (aref (mb-r c) 2) #xFFFFFFFF))

    ;; 4. Signed CMP and unsigned CMPU (bit 31 holds true comparison even on overflow).
    (let ((c (run-prog '((imm #x8000)
                         (addik 1 0 0)               ; r1 = #x80000000 (INT32_MIN)
                         (imm #x7FFF)
                         (addik 2 0 #xFFFF)          ; r2 = #x7FFFFFFF (INT32_MAX)
                         (cmp 3 2 1)                 ; r1 <s r2 -> bit31 = 1
                         (cmpu 4 2 1)                ; r1 >u r2 -> bit31 = 0
                         (cmp 5 1 2)                 ; r2 >s r1 -> bit31 = 0
                         (cmpu 6 1 2)))))            ; r2 <u r1 -> bit31 = 1
      (check "cmp-lt-s" (ash (aref (mb-r c) 3) -31) 1)
      (check "cmpu-gt-u" (ash (aref (mb-r c) 4) -31) 0)
      (check "cmp-gt-s" (ash (aref (mb-r c) 5) -31) 0)
      (check "cmpu-lt-u" (ash (aref (mb-r c) 6) -31) 1))

    ;; 5. Logic, pattern compare (pcmpbf/pcmpeq/pcmpne), clz, sext, 1-bit shifts, swaps.
    (let ((c (run-prog '((imm #x1234)
                         (addik 1 0 #x5678)
                         (imm #xAA34)
                         (addik 2 0 #xBB78)
                         (andn 3 1 2)                ; #x12345678 & ~#xAA34BB78 = #x10004400
                         (pcmpbf 4 1 2)              ; byte 2 (#x34) matches first -> 2
                         (pcmpeq 5 1 1)              ; 1
                         (pcmpne 6 1 2)              ; 1
                         (clz 7 1)                   ; 3 leading zeros in #x12345678
                         (clz 8 0)                   ; 32
                         (addik 9 0 #x0081)
                         (sext8 10 9)                ; #xFFFFFF81
                         (addik 11 0 #x8001)
                         (sext16 12 11)              ; #xFFFF8001
                         (swapb 13 1)                ; #x78563412
                         (swaph 14 1)                ; #x56781234
                         (sra 15 10)                 ; #xFFFFFFC0, C=1
                         (src 16 0)                  ; #x80000000, C=0
                         (srl 17 16)))))             ; #x40000000, C=0
      (check "andn" (aref (mb-r c) 3) #x10004400)
      (check "pcmpbf" (aref (mb-r c) 4) 2)
      (check "pcmpeq" (aref (mb-r c) 5) 1)
      (check "pcmpne" (aref (mb-r c) 6) 1)
      (check "clz-nz" (aref (mb-r c) 7) 3)
      (check "clz-z" (aref (mb-r c) 8) 32)
      (check "sext8" (aref (mb-r c) 10) #xFFFFFF81)
      (check "sext16" (aref (mb-r c) 12) #xFFFF8001)
      (check "swapb" (aref (mb-r c) 13) #x78563412)
      (check "swaph" (aref (mb-r c) 14) #x56781234)
      (check "sra" (aref (mb-r c) 15) #xFFFFFFC0)
      (check "src" (aref (mb-r c) 16) #x80000000)
      (check "srl" (aref (mb-r c) 17) #x40000000))

    ;; 6. Barrel shifts and bitfield extract/insert (bsefi/bsifi).
    (let ((c (run-prog '((imm #x8765)
                         (addik 1 0 #x4321)
                         (addik 2 0 4)
                         (bsll 3 1 2)                ; #x76543210
                         (bsrl 4 1 2)                ; #x08765432
                         (bsra 5 1 2)                ; #xF8765432
                         (bslli 6 1 8)               ; #x65432100
                         (bsrli 7 1 16)              ; #x00008765
                         (bsrai 8 1 16)              ; #xFFFF8765
                         (bsefi 9 1 8 12)            ; bits [19:12] = #x54
                         (imm #xFFFF)
                         (addik 10 0 #xFFFF)
                         (addik 11 0 #x00AB)
                         (bsifi 10 11 11 4)))))      ; insert #xAB at bits [11:4] -> #xFFFFFABF
      (check "bsll" (aref (mb-r c) 3) #x76543210)
      (check "bsrl" (aref (mb-r c) 4) #x08765432)
      (check "bsra" (aref (mb-r c) 5) #xF8765432)
      (check "bslli" (aref (mb-r c) 6) #x65432100)
      (check "bsrli" (aref (mb-r c) 7) #x00008765)
      (check "bsrai" (aref (mb-r c) 8) #xFFFF8765)
      (check "bsefi" (aref (mb-r c) 9) #x54)
      (check "bsifi" (aref (mb-r c) 10) #xFFFFFABF))

    ;; 7. Multiply (mul/mulh/mulhu/mulhsu/muli) and Divide (idiv/idivu, rB / rA).
    (let ((c (run-prog '((addik 1 0 -3)              ; #xFFFFFFFD
                         (addik 2 0 10)
                         (mul 3 1 2)                 ; -30 (#xFFFFFFE2)
                         (mulh 4 1 2)                ; -1 (#xFFFFFFFF)
                         (mulhu 5 1 2)               ; 9 (since (2^32-3)*10 = 9*2^32 + ...)
                         (mulhsu 6 1 2)              ; -1 (#xFFFFFFFF)
                         (muli 7 2 -7)               ; -70 (#xFFFFFFBA)
                         (addik 8 0 -100)
                         (addik 9 0 7)
                         (idiv 10 9 8)               ; -100 / 7 = -14 (#xFFFFFFF2)
                         (addik 11 0 100)
                         (idivu 12 9 11)             ; 100 / 7 = 14
                         (idiv 13 0 11)))))          ; div-by-0 sets MSR.DZ=1, rd=0 (EE=0 no trap)
      (check "mul" (aref (mb-r c) 3) #xFFFFFFE2)
      (check "mulh" (aref (mb-r c) 4) #xFFFFFFFF)
      (check "mulhu" (aref (mb-r c) 5) 9)
      (check "mulhsu" (aref (mb-r c) 6) #xFFFFFFFF)
      (check "muli" (aref (mb-r c) 7) #xFFFFFFBA)
      (check "idiv" (aref (mb-r c) 10) #xFFFFFFF2)
      (check "idivu" (aref (mb-r c) 12) 14)
      (check "idiv-z-rd" (aref (mb-r c) 13) 0)
      (check "idiv-z-dz" (ldb (byte 1 6) (mb-msr c)) 1))

    ;; 8. Loads/stores (native BE, reversed LE, extended, LL/SC lwx/swx).
    (let ((c (run-prog '((addik 1 0 #x3000)
                         (imm #x1122)
                         (addik 2 0 #x3344)
                         (swi 2 1 0)                 ; BE store #x11223344
                         (lbui 3 1 0)                ; #x11
                         (lhui 4 1 2)                ; #x3344
                         (lwr 5 1 0)                 ; reversed LE load -> #x44332211
                         (addik 10 0 4)              ; offset 4 in r10
                         (swr 2 1 10)                ; reversed LE store at #x3004
                         (lwi 6 1 4)                 ; read back BE -> #x44332211
                         (lwx 7 1 0)                 ; reserve #x3000 -> r7=#x11223344, C=0
                         (addik 8 0 #x7777)
                         (swx 8 1 0)                 ; succeeds -> C=0, mem[#x3000]=#x7777
                         (lwi 9 1 0)                 ; #x7777
                         (swx 2 1 0)))))             ; fails (reservation consumed) -> C=1
      (check "be-lbu" (aref (mb-r c) 3) #x11)
      (check "be-lhu" (aref (mb-r c) 4) #x3344)
      (check "lwr" (aref (mb-r c) 5) #x44332211)
      (check "swr-lwi" (aref (mb-r c) 6) #x44332211)
      (check "lwx" (aref (mb-r c) 7) #x11223344)
      (check "swx-ok" (aref (mb-r c) 9) #x7777)
      (check "swx-fail-c" (ldb (byte 1 2) (mb-msr c)) 1))

    ;; 9. MSRSET/MSRCLR, MFS/MTS, FSL get/put, MBAR, WDC/WIC.
    (let ((c (run-prog '((msrset 1 #x0102)           ; old=0, sets EE(8) and IE(1)
                         (msrclr 2 #x0002)           ; old=#x102, clears IE(1) -> #x100
                         (addik 3 0 #x4242)
                         (mts 0 3 #x0003)            ; write EAR
                         (mfs 4 0 #x0003)            ; read EAR
                         (put 3 0 5)                 ; write FSL[5]
                         (get 5 0 5)                 ; read FSL[5]
                         (addik 6 0 5)
                         (getd 7 6 0)                ; dynamic read FSL[5]
                         (mbar 0)
                         (wdc)
                         (wic)))))
      (check "msrset-old" (aref (mb-r c) 1) 0)
      (check "msrclr-old" (aref (mb-r c) 2) #x0102)
      (check "msr-final" (mb-msr c) #x0100)
      (check "mfs-ear" (aref (mb-r c) 4) #x4242)
      (check "fsl-get" (aref (mb-r c) 5) #x4242)
      (check "fsl-getd" (aref (mb-r c) 7) #x4242))

    ;; 10. Non-delay branch vs delay-slot branch, brlid/rtsd, brki/rtbd.
    (let ((c (run-prog '((addik 1 0 0)
                         (beqi 1 skip-nondelay)      ; taken, NO delay slot
                         (addik 2 0 99)              ; MUST NOT RUN
                         skip-nondelay
                         (beqid 1 skip-delay)        ; taken, WITH delay slot
                         (addik 3 0 77)              ; MUST RUN
                         (addik 4 0 88)              ; MUST NOT RUN
                         skip-delay
                         (brki 14 brk-handler)       ; sets BIP=1, links r14, jumps (no delay)
                         (addik 5 0 11)              ; runs after rtbd (r14 + 4)
                         (bri done)
                         brk-handler
                         (mfs 6 0 #x0001)            ; capture MSR with BIP=1
                         (rtbd 14 4)                 ; clears BIP=0, returns to r14+4
                         (addik 7 0 22)              ; delay slot runs!
                         done
                         (nop)))))
      (check "nondelay-skipped" (aref (mb-r c) 2) 0)
      (check "delay-ran" (aref (mb-r c) 3) 77)
      (check "post-delay-skipped" (aref (mb-r c) 4) 0)
      (check "brki-bip-set" (ldb (byte 1 3) (aref (mb-r c) 6)) 1)
      (check "rtbd-bip-clear" (ldb (byte 1 3) (mb-msr c)) 0)
      (check "rtbd-delay-ran" (aref (mb-r c) 7) 22)
      (check "rtbd-returned" (aref (mb-r c) 5) 11))

    ;; 11. Illegal instruction raises :illegal.
    (let ((c (run-prog '(#xFC000000))))
      (check "illegal-exc" (mb-exc c) +exc-illegal+)))

  (format t "~A (~D checks)~%" (if ok "PASS" "FAIL") checked)
  (unless ok (error "microblaze_sem failed")))
