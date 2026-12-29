;;;; sem.lisp - LoongArch integer, bit-field, CRC, memory, atomic, CSR and flow tests.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.loongarch)

(let ((ok t))
  (flet ((check (label got want)
           (unless (eql got want)
             (setq ok nil)
             (format t "FAIL ~A: got ~X want ~X~%" label got want)))
         (run1 (cpu word)
           (setf (loongarch-npc cpu) (+ (loongarch-pc cpu) 4))
           (la-exec cpu word)
           (setf (loongarch-pc cpu) (loongarch-npc cpu))))

    ;; 1. Arithmetic, sign-extension on .w, alsl, upper immediates, pc-rel
    (let ((cpu (make-loongarch)))
      (setf (aref (loongarch-r cpu) 5) #x7FFFFFFF
            (aref (loongarch-r cpu) 6) 1)
      (run1 cpu (la-asm "add.w $r4, $r5, $r6"))
      (check "add.w-sext" (aref (loongarch-r cpu) 4) #xFFFFFFFF80000000)
      (run1 cpu (la-asm "add.d $r4, $r5, $r6"))
      (check "add.d" (aref (loongarch-r cpu) 4) #x0000000080000000)
      (run1 cpu (la-asm "sub.w $r4, $r0, $r6"))
      (check "sub.w-sext" (aref (loongarch-r cpu) 4) #xFFFFFFFFFFFFFFFF)
      (run1 cpu (la-asm "add.w $r0, $r5, $r6"))
      (check "r0-zero" (aref (loongarch-r cpu) 0) 0)
      (setf (aref (loongarch-r cpu) 5) 5
            (aref (loongarch-r cpu) 6) 100)
      (run1 cpu (la-asm "alsl.w $r4, $r5, $r6, 3"))
      (check "alsl.w" (aref (loongarch-r cpu) 4) 140)
      (setf (aref (loongarch-r cpu) 5) #x40000000
            (aref (loongarch-r cpu) 6) 0)
      (run1 cpu (la-asm "alsl.wu $r4, $r5, $r6, 1"))
      (check "alsl.wu-zext" (aref (loongarch-r cpu) 4) #x0000000080000000)
      ;; 64-bit constant build: lu12i.w + ori + lu32i.d + lu52i.d
      (run1 cpu (la-asm "lu12i.w $r7, 0x12345"))
      (run1 cpu (la-asm "ori $r7, $r7, 0x678"))
      (run1 cpu (la-asm "lu32i.d $r7, 0xABCDE"))
      (run1 cpu (la-asm "lu52i.d $r7, $r7, 0x321"))
      (check "const64" (aref (loongarch-r cpu) 7) #x321ABCDE12345678)
      ;; pcalau12i / pcaddu12i / pcaddi / pcaddu18i
      (setf (loongarch-pc cpu) #x1001234)
      (run1 cpu (la-asm "pcalau12i $r8, 2"))
      (check "pcalau12i" (aref (loongarch-r cpu) 8) #x1003000)
      (setf (loongarch-pc cpu) #x1001234)
      (run1 cpu (la-asm "pcaddu12i $r8, 2"))
      (check "pcaddu12i" (aref (loongarch-r cpu) 8) #x1003234)
      (setf (loongarch-pc cpu) #x1000)
      (run1 cpu (la-asm "pcaddi $r8, -4"))
      (check "pcaddi" (aref (loongarch-r cpu) 8) #xFF0)
      ;; logic: nor, orn, andn
      (setf (aref (loongarch-r cpu) 5) #xF0
            (aref (loongarch-r cpu) 6) #x3C)
      (run1 cpu (la-asm "andn $r4, $r5, $r6"))
      (check "andn" (aref (loongarch-r cpu) 4) #xC0)
      (run1 cpu (la-asm "nor $r4, $r5, $r6"))
      (check "nor" (aref (loongarch-r cpu) 4) #xFFFFFFFFFFFFFF03))

    ;; 2. Multiply, divide, div-by-0 and INT_MIN / -1
    (let ((cpu (make-loongarch)))
      (setf (aref (loongarch-r cpu) 5) #xFFFFFFFFFFFFFFF9 ; -7
            (aref (loongarch-r cpu) 6) 3)
      (run1 cpu (la-asm "div.w $r4, $r5, $r6"))
      (check "div.w" (aref (loongarch-r cpu) 4) #xFFFFFFFFFFFFFFFE) ; -2
      (run1 cpu (la-asm "mod.w $r4, $r5, $r6"))
      (check "mod.w" (aref (loongarch-r cpu) 4) #xFFFFFFFFFFFFFFFF) ; -1
      ;; INT_MIN / -1
      (setf (aref (loongarch-r cpu) 5) #xFFFFFFFF80000000
            (aref (loongarch-r cpu) 6) #xFFFFFFFFFFFFFFFF)
      (run1 cpu (la-asm "div.w $r4, $r5, $r6"))
      (check "div.w-ovf" (aref (loongarch-r cpu) 4) #xFFFFFFFF80000000)
      (run1 cpu (la-asm "mod.w $r4, $r5, $r6"))
      (check "mod.w-ovf" (aref (loongarch-r cpu) 4) 0)
      ;; div by 0 safe
      (run1 cpu (la-asm "div.d $r4, $r5, $r0"))
      (check "div.d-zero" (aref (loongarch-r cpu) 4) 0)
      ;; mulh.du: 0x8000000000000000 * 4 = 2 << 64
      (setf (aref (loongarch-r cpu) 5) #x8000000000000000
            (aref (loongarch-r cpu) 6) 4)
      (run1 cpu (la-asm "mulh.du $r4, $r5, $r6"))
      (check "mulh.du" (aref (loongarch-r cpu) 4) 2)
      (run1 cpu (la-asm "mulh.d $r4, $r5, $r6"))
      (check "mulh.d" (aref (loongarch-r cpu) 4) #xFFFFFFFFFFFFFFFE))

    ;; 3. Shifts, rotates, bit manipulation, bytepick, bstr*, mask*
    (let ((cpu (make-loongarch)))
      (setf (aref (loongarch-r cpu) 5) #x12345678)
      (run1 cpu (la-asm "rotri.w $r4, $r5, 8"))
      (check "rotri.w" (aref (loongarch-r cpu) 4) #x78123456)
      (run1 cpu (la-asm "revb.2h $r4, $r5"))
      (check "revb.2h" (aref (loongarch-r cpu) 4) #x34127856)
      (setf (aref (loongarch-r cpu) 5) #x0102030405060708)
      (run1 cpu (la-asm "revb.d $r4, $r5"))
      (check "revb.d" (aref (loongarch-r cpu) 4) #x0807060504030201)
      (run1 cpu (la-asm "revh.d $r4, $r5"))
      (check "revh.d" (aref (loongarch-r cpu) 4) #x0708050603040102)
      (setf (aref (loongarch-r cpu) 5) #x00000080)
      (run1 cpu (la-asm "clz.w $r4, $r5"))
      (check "clz.w" (aref (loongarch-r cpu) 4) 24)
      (run1 cpu (la-asm "ctz.w $r4, $r5"))
      (check "ctz.w" (aref (loongarch-r cpu) 4) 7)
      (setf (aref (loongarch-r cpu) 5) #x01)
      (run1 cpu (la-asm "bitrev.4b $r4, $r5"))
      (check "bitrev.4b" (aref (loongarch-r cpu) 4) #x80)
      (setf (aref (loongarch-r cpu) 5) #x11223344
            (aref (loongarch-r cpu) 6) #xAABBCCDD)
      (run1 cpu (la-asm "bytepick.w $r4, $r5, $r6, 2"))
      (check "bytepick.w" (aref (loongarch-r cpu) 4) #xFFFFFFFFCCDD1122)
      ;; bstrins.d / bstrpick.d
      (setf (aref (loongarch-r cpu) 4) #xFFFFFFFFFFFFFFFF
            (aref (loongarch-r cpu) 5) #x00000000000000A5)
      (run1 cpu (la-asm "bstrins.d $r4, $r5, 15, 8"))
      (check "bstrins.d" (aref (loongarch-r cpu) 4) #xFFFFFFFFFFFFA5FF)
      (run1 cpu (la-asm "bstrpick.d $r6, $r4, 15, 8"))
      (check "bstrpick.d" (aref (loongarch-r cpu) 6) #xA5)
      ;; maskeqz / masknez
      (setf (aref (loongarch-r cpu) 5) 42 (aref (loongarch-r cpu) 6) 0)
      (run1 cpu (la-asm "maskeqz $r4, $r5, $r6"))
      (check "maskeqz-0" (aref (loongarch-r cpu) 4) 0)
      (run1 cpu (la-asm "masknez $r4, $r5, $r6"))
      (check "masknez-0" (aref (loongarch-r cpu) 4) 42))

    ;; 4. CRC32 / CRC32C check against standard "123456789" test vector
    ;; IEEE CRC-32("123456789") = #xCBF43926 (seed=#xFFFFFFFF, final xor=#xFFFFFFFF)
    ;; Castagnoli CRC-32C("123456789") = #xE3069283
    (let ((cpu (make-loongarch)))
      (setf (aref (loongarch-r cpu) 5) #x3837363534333231 ; "12345678" LE
            (aref (loongarch-r cpu) 6) #xFFFFFFFF)
      (run1 cpu (la-asm "crc.w.d.w $r6, $r5, $r6"))
      (setf (aref (loongarch-r cpu) 5) #x39) ; "9"
      (run1 cpu (la-asm "crc.w.b.w $r6, $r5, $r6"))
      (check "crc32-123456789" (wrap 32 (logxor (aref (loongarch-r cpu) 6) #xFFFFFFFF)) #xCBF43926)
      (setf (aref (loongarch-r cpu) 5) #x3837363534333231
            (aref (loongarch-r cpu) 6) #xFFFFFFFF)
      (run1 cpu (la-asm "crcc.w.d.w $r6, $r5, $r6"))
      (setf (aref (loongarch-r cpu) 5) #x39)
      (run1 cpu (la-asm "crcc.w.b.w $r6, $r5, $r6"))
      (check "crc32c-123456789" (wrap 32 (logxor (aref (loongarch-r cpu) 6) #xFFFFFFFF)) #xE3069283))

    ;; 5. Memory, bounds-checked, LL/SC, SC.Q, AMCAS, AMOs
    (let ((cpu (make-loongarch)))
      (setf (aref (loongarch-r cpu) 5) #x4000
            (aref (loongarch-r cpu) 4) #xDEADBEEFCAFEBABE)
      (run1 cpu (la-asm "st.d $r4, $r5, 0"))
      (run1 cpu (la-asm "ld.w $r6, $r5, 0"))
      (check "ld.w-sext" (aref (loongarch-r cpu) 6) #xFFFFFFFFCAFEBABE)
      (run1 cpu (la-asm "ld.wu $r6, $r5, 0"))
      (check "ld.wu-zext" (aref (loongarch-r cpu) 6) #x00000000CAFEBABE)
      (setf (aref (loongarch-r cpu) 7) 4)
      (run1 cpu (la-asm "ldx.wu $r6, $r5, $r7"))
      (check "ldx.wu" (aref (loongarch-r cpu) 6) #x00000000DEADBEEF)
      ;; bounds-checked: ldle.w passes when rj <= rk, traps when rj > rk
      (setf (aref (loongarch-r cpu) 8) #x4000)
      (run1 cpu (la-asm "ldle.w $r6, $r5, $r8"))
      (check "ldle.w-ok" (loongarch-exc cpu) +exc-none+)
      (check "ldle.w-val" (aref (loongarch-r cpu) 6) #xFFFFFFFFCAFEBABE)
      (setf (aref (loongarch-r cpu) 8) #x3FFF)
      (run1 cpu (la-asm "ldle.w $r6, $r5, $r8"))
      (check "ldle.w-bce" (loongarch-exc cpu) +exc-bce+)
      (setf (loongarch-exc cpu) +exc-none+)
      ;; LL/SC
      (setf (aref (loongarch-r cpu) 5) #x4020)
      (la-store 32 #x4020 100)
      (run1 cpu (la-asm "ll.w $r4, $r5, 0"))
      (check "ll.w" (aref (loongarch-r cpu) 4) 100)
      (setf (aref (loongarch-r cpu) 4) 200)
      (run1 cpu (la-asm "sc.w $r4, $r5, 0"))
      (check "sc.w-ok" (aref (loongarch-r cpu) 4) 1)
      (check "sc.w-mem" (la-load 32 #x4020) 200)
      ;; second sc.w without ll fails (returns 0)
      (setf (aref (loongarch-r cpu) 4) 300)
      (run1 cpu (la-asm "sc.w $r4, $r5, 0"))
      (check "sc.w-fail" (aref (loongarch-r cpu) 4) 0)
      (check "sc.w-mem-unchanged" (la-load 32 #x4020) 200)
      ;; sc.q paired 128-bit store
      (run1 cpu (la-asm "ll.d $r4, $r5, 0"))
      (setf (aref (loongarch-r cpu) 4) #x1111222233334444
            (aref (loongarch-r cpu) 6) #x5555666677778888)
      (run1 cpu (la-asm "sc.q $r4, $r5, $r6"))
      (check "sc.q-ok" (aref (loongarch-r cpu) 4) 1)
      (check "sc.q-lo" (la-load 64 #x4020) #x1111222233334444)
      (check "sc.q-hi" (la-load 64 #x4028) #x5555666677778888)
      ;; amcas.w (hit and miss)
      (la-store 32 #x4040 50)
      (setf (aref (loongarch-r cpu) 5) #x4040
            (aref (loongarch-r cpu) 4) 50
            (aref (loongarch-r cpu) 6) 99)
      (run1 cpu (la-asm "amcas.w $r4, $r5, $r6"))
      (check "amcas-hit-old" (aref (loongarch-r cpu) 4) 50)
      (check "amcas-hit-mem" (la-load 32 #x4040) 99)
      (setf (aref (loongarch-r cpu) 4) 50
            (aref (loongarch-r cpu) 6) 123)
      (run1 cpu (la-asm "amcas.w $r4, $r5, $r6"))
      (check "amcas-miss-old" (aref (loongarch-r cpu) 4) 99)
      (check "amcas-miss-mem" (la-load 32 #x4040) 99)
      ;; amadd.w / ammax.w
      (setf (aref (loongarch-r cpu) 6) 11)
      (run1 cpu (la-asm "amadd.w $r4, $r5, $r6"))
      (check "amadd.w-old" (aref (loongarch-r cpu) 4) 99)
      (check "amadd.w-mem" (la-load 32 #x4040) 110))

    ;; 6. privileged instructions below PLV0, rdtime, cpucfg, operand checks, illegal
    (let ((cpu (make-loongarch)))
      (dolist (l '("csrrd $r4, 0x30" "csrwr $r4, 0x30" "iocsrrd.w $r6, $r5" "tlbsrch" "tlbfill" "ertn" "idle 0"))
        (setf (aref (loongarch-r cpu) 4) 77 (loongarch-exc cpu) +exc-none+)
        (run1 cpu (la-asm l))
        (check l (+ (* 1000 (loongarch-exc cpu)) (aref (loongarch-r cpu) 4)) (+ (* 1000 +exc-ipe+) 77)))
      (setf (loongarch-exc cpu) +exc-none+)
      ;; rdtime.d & cpucfg
      (setf (loongarch-timer cpu) #x1122334455667788)
      (setf (aref (loongarch-csr cpu) #x40) 7)
      (run1 cpu (la-asm "rdtime.d $r4, $r5"))
      (check "rdtime-cnt" (aref (loongarch-r cpu) 4) #x1122334455667788)
      (check "rdtime-tid" (aref (loongarch-r cpu) 5) 7)
      (run1 cpu (la-asm "cpucfg $r4, $r0"))
      (check "cpucfg-0" (aref (loongarch-r cpu) 4) #x0014C010)
      ;; an atomic whose rd is rj or rk is INE, a misaligned one ALE; neither changes anything
      (la-store 32 #x4060 9)
      (setf (aref (loongarch-r cpu) 5) #x4060 (aref (loongarch-r cpu) 6) 1)
      (run1 cpu (la-asm "amadd.w $r5, $r5, $r6"))
      (check "amadd-overlap" (loongarch-exc cpu) +exc-illegal+)
      (check "amadd-overlap-mem" (la-load 32 #x4060) 9)
      (setf (loongarch-exc cpu) +exc-none+ (aref (loongarch-r cpu) 5) #x4062)
      (run1 cpu (la-asm "amadd.w $r4, $r5, $r6"))
      (check "amadd-ale" (loongarch-exc cpu) +exc-ale+)
      (check "amadd-ale-mem" (la-load 32 #x4060) 9)
      (setf (loongarch-exc cpu) +exc-none+ (loongarch-ll-valid cpu) 0)
      (run1 cpu (la-asm "ll.w $r4, $r5, 0"))
      (check "ll-ale" (loongarch-exc cpu) +exc-ale+)
      (check "ll-ale-bit" (loongarch-ll-valid cpu) 0)
      (setf (loongarch-exc cpu) +exc-none+)
      ;; illegal opcode (#x00000000)
      (run1 cpu #x00000000)
      (check "illegal" (loongarch-exc cpu) +exc-illegal+)))

  (format t "~A (LoongArch integer/memory/atomic/system semantics verified)~%" (if ok "PASS" "FAIL"))
  (unless ok (error "loongarch_sem failed")))
