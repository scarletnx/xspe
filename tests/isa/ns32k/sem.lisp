;;;; sem.lisp - NS32000 concrete execution semantics tests across ns32032 and ns32532.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.ns32k)

;; 1. Arithmetic, flags, quick ops, sign/zero extend, shifts and rotates (both models)
(dolist (m (ns32k-models))
  (let ((cpu (setup '((movd (:imm #x10002000) :r0)
                      (movqd -5 :r1)
                      (addd :r1 :r0)
                      (subd (:imm #x10000000) :r0)
                      (movb (:imm #xFE) :r2)
                      (movxbd :r2 :r3)
                      (movzbd :r2 :r4)
                      (lshd (:imm 4) :r4)
                      (ashd (:imm #xFF) :r3)
                      (rotd (:imm 4) :r0)))))
    (steps m cpu 10)
    (want m "add-sub-rot"  (aref (ns32k-r cpu) 0) #x0001FFB0)
    (want m "movqd-neg5"   (aref (ns32k-r cpu) 1) #xFFFFFFFB)
    (want m "movxbd-ash-1" (aref (ns32k-r cpu) 3) #xFFFFFFFF)
    (want m "movzbd-lsh4"  (aref (ns32k-r cpu) 4) #x00000FE0)))

;; 2. Multiply, extended multiply (mei), flooring div/mod vs truncating quo/rem, dei
(dolist (m (ns32k-models))
  (let ((cpu (setup '((movd (:imm #xFFFFFFF9) :r0)  ; -7
                      (movd (:imm #xFFFFFFF9) :r1)  ; -7
                      (movd (:imm #xFFFFFFF9) :r2)  ; -7
                      (movd (:imm #xFFFFFFF9) :r3)  ; -7
                      (divd (:imm 3) :r0)           ; floor(-7/3) = -3
                      (modd (:imm 3) :r1)           ; -7 mod 3 = +2
                      (quod (:imm 3) :r2)           ; trunc(-7/3) = -2
                      (remd (:imm 3) :r3)           ; rem(-7,3) = -1
                      (movd (:imm #x10000003) :r4)
                      (meid (:imm #x00000010) :r4)  ; r4=low #x00000030, r5=high #x00000001
                      (deid (:imm #x00000010) :r4))))) ; r4=rem 0, r5=quot #x10000003
    (steps m cpu 11)
    (want m "divd-floor" (aref (ns32k-r cpu) 0) #xFFFFFFFD)
    (want m "modd-floor" (aref (ns32k-r cpu) 1) #x00000002)
    (want m "quod-trunc" (aref (ns32k-r cpu) 2) #xFFFFFFFE)
    (want m "remd-trunc" (aref (ns32k-r cpu) 3) #xFFFFFFFF)
    (want m "deid-rem"   (aref (ns32k-r cpu) 4) #x00000000)
    (want m "deid-quot"  (aref (ns32k-r cpu) 5) #x10000003)))

;; 3. Packed BCD addp/subp, bit ops, bitfields (ext/ins/exts/inss), ffs, check/index
(dolist (m (ns32k-models))
  (let ((cpu (setup '((movd (:imm #x00000048) :r0)
                      (addpb (:imm #x27) :r0)       ; 48 + 27 = 75 BCD
                      (subpb (:imm #x19) :r0)       ; 75 - 19 = 56 BCD
                      (movd (:imm #x00000018) :r1)
                      (movqd 0 :r2)
                      (ffsd :r1 :r2)                ; first set bit = 3
                      (sbitd (:imm 7) :r1)          ; sets bit 7 -> #x98, F=0
                      (tbitd (:imm 7) :r1)          ; tests bit 7 -> F=1
                      (sfsd :r3)                    ; r3 = 1
                      (movd (:imm #x12345678) :r4)
                      (movqd 4 :r5)
                      (extd :r5 :r4 :r6 12)         ; bits 15..4 = #x567
                      (inssd (:imm #xA) :r6 4 4))))) ; replace bits 7..4 with #xA -> #x5A7
    (steps m cpu 13)
    (want m "bcd-add-sub"  (logand (aref (ns32k-r cpu) 0) #xFF) #x00000056)
    (want m "ffs-pos"      (aref (ns32k-r cpu) 2) #x00000003)
    (want m "sbit-tbit-fs" (aref (ns32k-r cpu) 3) #x00000001)
    (want m "ext-inss"     (aref (ns32k-r cpu) 6) #x000005A7)))

;; 4. Addressing modes: scaled index, TOS push/pop/rmw, register-relative, enter/exit, acb, bsr/ret
(let ((cpu (setup '((addr (:abs #x600) :r0)
                    (movd (:imm #x11223344) (:rel :r0 0))
                    (movd (:imm #x55667788) (:rel :r0 4))
                    (movd (:imm #x99AABBCC) (:rel :r0 8))
                    (movqd 2 :r1)
                    (movd (:idx 4 (:rel :r0 0) :r1) :r2)  ; [r0 + r1*4] = #x99AABBCC
                    (movd (:imm #x0000002A) :tos)         ; push 42
                    (addd (:imm #x00000008) :tos)         ; rmw tos -> 50
                    (movd :tos :r3)                       ; pop 50
                    (movqd 5 :r4)
                    (movqd 0 :r5)
                    loop
                    (addd :r4 :r5)
                    (acbd -1 :r4 loop)                    ; sum 5+4+3+2+1 = 15
                    (bsr sub)
                    (br done)
                    sub
                    (enter #x03 8)                        ; save r0,r1 and reserve 8 bytes
                    (movqd 7 :r0)
                    (addd :r0 :r5)                        ; r5 = 22
                    (exit #xC0)                           ; restore r1,r0 (opt_u: bit7=r0, bit6=r1)
                    (ret 0)
                    done
                    (wait)))))
  (ns32532-run cpu 64)
  (want :ns32532 "scaled-index" (aref (ns32k-r cpu) 2) #x99AABBCC)
  (want :ns32532 "tos-push-rmw-pop" (aref (ns32k-r cpu) 3) #x00000032)
  (want :ns32532 "acb-bsr-enter-exit" (aref (ns32k-r cpu) 5) #x00000016)
  (want :ns32532 "r0-restored" (aref (ns32k-r cpu) 0) #x00000600))

;; 5. Block move (movmd) and string move/skip (movsb/skpsb)
(let ((cpu (setup '((movmd (:abs #x700) (:abs #x740) 3)
                    (movqd 4 :r0)
                    (addr (:abs #x700) :r1)
                    (addr (:abs #x780) :r2)
                    (movsb 0)
                    (wait)))))
  (ns32k-w32 cpu #x700 #x01020304)
  (ns32k-w32 cpu #x704 #x05060708)
  (ns32k-w32 cpu #x708 #x090A0B0C)
  (ns32032-run cpu 16)
  (want :ns32032 "movmd-word2" (ns32k-r32 cpu #x748) #x090A0B0C)
  (want :ns32032 "movsb-word0" (ns32k-r32 cpu #x780) #x01020304))

;; 6. Model difference: LPR/SPR PSR index is 11 (#xB) on NS32032, 13 (#xD) on NS32532
;; (both are loaded at one address of the machine's memory: each runs before the next is loaded)
(let ((c32 (ns32k-ran #'ns32032-run '((bispsrb (:imm #x61)) (sprw 11 :r0) (wait))))
      (c532 (ns32k-ran #'ns32532-run '((bispsrb (:imm #x61)) (sprw 13 :r0) (lprd 12 (:imm #x0000000F)) (sprd 12 :r1) (wait)))))
  (want :ns32032 "sprw-psr-11" (logand (aref (ns32k-r c32) 0) #xFFFF) #x00000061)
  (want :ns32532 "sprw-psr-13" (logand (aref (ns32k-r c532) 0) #xFFFF) #x00000061)
  (want :ns32532 "sprd-cfg-12" (aref (ns32k-r c532) 1) #x0000000F))

;; 7. IEEE 754 FPU (NS32081 base + NS32381 dotf/polyf/scalbf/logbf on NS32532)
(let ((cpu (setup '((movdf (:imm 3) :f0)         ; f0 = 3.0f
                    (movdf (:imm 4) :f1)         ; f1 = 4.0f
                    (mulf :f1 :f0)               ; f0 = 12.0f
                    (addf (:imm #x3FC00000) :f0) ; f0 = 13.5f
                    (roundfd :f0 :r0)            ; r0 = 14
                    (truncfd :f0 :r1)            ; r1 = 13
                    (movfl :f0 :f2)              ; f2 = 13.5d
                    (addl :f2 :f2)               ; f2 = 27.0d
                    (truncld :f2 :r2)            ; r2 = 27
                    (movdf (:imm 2) :f0)         ; f0 = 2.0f
                    (dotf (:imm #x40400000) (:imm #x40A00000)) ; f0 = 2 + 3*5 = 17.0f
                    (truncfd :f0 :r3)            ; r3 = 17
                    (polyf (:imm #x40000000) (:imm #x3F800000)) ; f0 = 17*2 + 1 = 35.0f
                    (truncfd :f0 :r4)            ; r4 = 35
                    (movdf (:imm 1) :f3)         ; f3 = 1.0f
                    (scalbf (:imm #x40800000) :f3) ; f3 = 1.0 * 2^4 = 16.0f
                    (logbf :f3 :f4)              ; f4 = 4.0f
                    (truncfd :f4 :r5)            ; r5 = 4
                    (wait)))))
  (ns32532-run cpu 32)
  (want :ns32532 "fpu-round" (aref (ns32k-r cpu) 0) 14)
  (want :ns32532 "fpu-trunc" (aref (ns32k-r cpu) 1) 13)
  (want :ns32532 "fpu-double" (aref (ns32k-r cpu) 2) 27)
  (want :ns32532 "fpu-dotf" (aref (ns32k-r cpu) 3) 17)
  (want :ns32532 "fpu-polyf" (aref (ns32k-r cpu) 4) 35)
  (want :ns32532 "fpu-scalb-logb" (aref (ns32k-r cpu) 5) 4))

(summary)
