;;;; sem.lisp - concrete semantics verification for H8/300, H8/300H, H8S and H8SX.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.h8300)

(defun test-common (m)
  ;; 8-bit arithmetic, carry, overflow, half-carry
  (let ((cpu (setup m '((mov.b.i8.rd8 8 #x7F)   ; R0L = 0x7F
                        (add.b.i8.rd8 8 #x01)   ; R0L = 0x80 (H=1, N=1, Z=0, V=1, C=0 -> CCR=0x2A)
                        (mov.b.i8.rd8 9 #x01)   ; R1L = 1
                        (sub.b.rs8.rd8 9 8)     ; R0L = 0x7F (H=1, N=0, Z=0, V=1, C=0 -> CCR=0x22)
                        (mov.b.i8.rd8 10 #x05)  ; R2L = 5
                        (mov.b.i8.rd8 11 #x05)  ; R3L = 5
                        (cmp.b.rs8.rd8 10 11)   ; Z=1
                        (add.b.i8.rd8 10 #xFB)  ; R2L = 0x00, C=1, Z=1, H=1
                        (addx.i8.rd8 11 #x00))))) ; R3L = 5 + 0 + C(1) = 6, Z cleared
    (steps m cpu 2)
    (want m "add.b 7F+1 -> R0L" (ldb (byte 8 0) (aref (h8-er cpu) 0)) #x80)
    (want m "add.b 7F+1 CCR (HNV)" (h8-ccr cpu) #x2A)
    (steps m cpu 2)
    (want m "sub.b 80-1 -> R0L" (ldb (byte 8 0) (aref (h8-er cpu) 0)) #x7F)
    (want m "sub.b 80-1 CCR (HV)" (h8-ccr cpu) #x22)
    (steps m cpu 5)
    (want m "addx 5+0+C(1) -> R3L" (ldb (byte 8 0) (aref (h8-er cpu) 3)) #x06))

  ;; 16-bit MOV, ADD, SUB, MULXU.B, DIVXU.B, shifts and bit ops
  (let ((cpu (setup m '((mov.w.i16.rd16 0 :w16 #x1234)
                        (mov.w.i16.rd16 1 :w16 #x000A)
                        (add.w.rs16.rd16 1 0)       ; R0 = 0x123E
                        (mov.w.i16.rd16 2 :w16 #x0007)
                        (mov.b.i8.rd8 11 #x09)      ; R3L = 9
                        (mulxu.b.rs8.rd16 11 2)     ; R2 = 7 * 9 = 63 (0x003F)
                        (mov.w.i16.rd16 4 :w16 #x0064) ; R4 = 100
                        (mov.b.i8.rd8 13 #x07)      ; R5L = 7
                        (divxu.b.rs8.rd16 13 4)     ; 100 / 7 -> quot=14 (0x0E), rem=2 (0x02) -> R4=0x020E
                        (bset.i3.rd8 3 8)           ; set bit 3 of R0L (0x3E -> 0x3E)
                        (bclr.i3.rd8 1 8)           ; clear bit 1 of R0L (0x3E -> 0x3C)
                        (btst.i3.rd8 2 8)))))       ; test bit 2 of R0L (1 -> Z=0)
    (steps m cpu 3)
    (want m "add.w 1234+000A -> R0" (ldb (byte 16 0) (aref (h8-er cpu) 0)) #x123E)
    (steps m cpu 3)
    (want m "mulxu.b 7*9 -> R2" (ldb (byte 16 0) (aref (h8-er cpu) 2)) 63)
    (steps m cpu 3)
    (want m "divxu.b 100/7 -> R4" (ldb (byte 16 0) (aref (h8-er cpu) 4)) #x020E)
    (steps m cpu 3)
    (want m "bset/bclr R0L" (ldb (byte 8 0) (aref (h8-er cpu) 0)) #x3C)
    (want m "btst bit2 Z=0" (ldb (byte 1 2) (h8-ccr cpu)) 0))

  ;; BSR / RTS and memory load/store
  (let ((cpu (setup m '((mov.w.i16.rd16 0 :w16 #x2000)
                        (mov.w.i16.rd16 1 :w16 #xCAFE)
                        (mov.w.rs16.ind 0 1)        ; @R0 = 0xCAFE
                        (mov.w.ind.rd16 0 2)        ; R2 = @R0
                        (bsr.r8 :rel8 fn)
                        (bra.r8 :rel8 done)
                        fn
                        (adds.k.rdp 1 0 2)          ; R2 += 2 -> 0xCB00
                        (rts)
                        done
                        (sleep)))))
    (funcall (mfn m "RUN") cpu 20)
    (want m "mov.w @R0 + bsr/rts -> R2" (ldb (byte 16 0) (aref (h8-er cpu) 2)) #xCB00)
    (want m "sleep stop=1" (h8-stop cpu) 1)))

(defun test-h8h (m)
  ;; 32-bit MOV.L, ADD.L, SUB.L, MULXS.W, DIVXS.W, TRAPA/RTE
  (mem-write 32 (* 4 8) #x2200 :be) ; TRAPA #0 vector -> #x2200
  (poke-bytes #x2200 (h8300-assemble m '((mov.l.i32.rd32 5 :w32 #x55AA1234) (rte)) #x2200))
  (let ((cpu (setup m '((mov.l.i32.rd32 0 :w32 #x00100000)
                        (add.l.i32.rd32 0 :w32 #x00023456)
                        (mov.l.i32.rd32 1 :w32 #x0000FFFB) ; -5 in R1
                        (mov.w.i16.rd16 2 :w16 #x0007)
                        (mulxs.w.rs16.rd32 2 1)     ; -5 * 7 = -35 (0xFFFFFFDD)
                        (trapa.i2 0)
                        (sleep)))))
    (funcall (mfn m "RUN") cpu 20)
    (want m "add.l 32-bit -> ER0" (aref (h8-er cpu) 0) #x00123456)
    (want m "mulxs.w -5*7 -> ER1" (aref (h8-er cpu) 1) #xFFFFFFDD)
    (want m "trapa #0 handler -> ER5" (aref (h8-er cpu) 5) #x55AA1234)))

(defun test-h8s (m)
  ;; H8S MAC, LDM.L/STM.L, TAS, EXR, @aa:16 bitop
  (mem-write 16 #x2400 3 :be) (mem-write 16 #x2402 10 :be)
  (mem-write 16 #x2410 4 :be) (mem-write 16 #x2412 20 :be)
  (mem-write 8 #x2420 #x05 :be)
  (let ((cpu (setup m '((clrmac)
                        (mov.l.i32.rd32 0 :w32 #x2400)
                        (mov.l.i32.rd32 1 :w32 #x2410)
                        (mac.pinc.pinc 0 1)         ; 3*4 = 12
                        (mac.pinc.pinc 0 1)         ; + 10*20 = 212
                        (stmac.mac.rd32 1 2)        ; ER2 = MACL = 212
                        (mov.l.i32.rd32 3 :w32 #x11111111)
                        (mov.l.i32.rd32 4 :w32 #x22222222)
                        (stm.l.2 3)                 ; push ER3, ER4
                        (mov.l.i32.rd32 3 :w32 0)
                        (mov.l.i32.rd32 4 :w32 0)
                        (ldm.l.2 4)                 ; pop ER4, ER3
                        (mov.l.i32.rd32 5 :w32 #x2420)
                        (tas.ind 5)                 ; 0x05 -> 0x85
                        (ldc.i8.exr #x83)
                        (stc.exr.rd8 14)            ; R6L = 0x83
                        (bitop.a16.rw :w16 #x2420 :w16 #x7010) ; bset #1, @0x2420 -> 0x87
                        (sleep)))))
    (funcall (mfn m "RUN") cpu 30)
    (want m "mac 3*4+10*20 -> ER2" (aref (h8-er cpu) 2) 212)
    (want m "stm/ldm ER3" (aref (h8-er cpu) 3) #x11111111)
    (want m "stm/ldm ER4" (aref (h8-er cpu) 4) #x22222222)
    ;; [H8S-SM] 1.4.3: bits 6 to 3 "are reserved, always read as 1"
    (want m "ldc/stc EXR -> R6L" (ldb (byte 8 0) (aref (h8-er cpu) 6)) #xFB)
    (want m "tas + bset @aa:16" (mem-read 8 #x2420 :be) #x87)))

(defun test-h8sx (m)
  ;; H8SX MULS.L, DIVS.L, MOVMD.W, MOVA, VBR/SBR
  (mem-write 16 #x2600 #x1122 :be) (mem-write 16 #x2602 #x3344 :be)
  (let ((cpu (setup m '((mov.l.i32.rd32 0 :w32 #x00000064)
                        (mov.l.i32.rd32 1 :w32 #xFFFFFFFB) ; -5
                        (muls.l.rs32.rd32 1 0)      ; ER0 = -500 (0xFFFFFE0C)
                        (divs.l.i4.rd32 4 0)        ; ER0 = -500 / 4 = -125 (0xFFFFFF83)
                        (mov.w.i16.rd16 4 :w16 2)
                        (mov.l.i32.rd32 5 :w32 #x2600)
                        (mov.l.i32.rd32 6 :w32 #x2620)
                        (movmd.w)                   ; copy 2 words 0x2600 -> 0x2620
                        (mov.w.i16.rd16 2 :w16 5)
                        (mova-l.l.xw16 2 :w16 #x1000) ; ER2 = 0x1000 + 5*4 = 0x1014
                        (mov.l.i32.rd32 3 :w32 #x00004000)
                        (ldc.rs32.vbrsbr 0 3)       ; VBR = 0x4000
                        (stc.vbrsbr.rd32 0 1)       ; ER1 = VBR
                        (sleep)))))
    (funcall (mfn m "RUN") cpu 25)
    (want m "muls.l/divs.l -> ER0" (aref (h8-er cpu) 0) #xFFFFFF83)
    (want m "movmd.w word 0" (mem-read 16 #x2620 :be) #x1122)
    (want m "movmd.w word 1" (mem-read 16 #x2622 :be) #x3344)
    (want m "mova/l.l -> ER2" (aref (h8-er cpu) 2) #x00001014)
    (want m "ldc/stc VBR -> ER1" (aref (h8-er cpu) 1) #x00004000)))

;;; ---- One instruction, by its words: (level what words before after)
;;; before and after: :erN and :ccr, :pc (after), (:mN address value) memory of N bits. The program is at H'800.
;;; The words are the codes of [H8SX-SM] 2.4 ([H8S-SM] 2.3 at level 3); the values are worked by hand from the
;;; operation of each instruction, or the manual's own examples where a comment quotes them.

(defparameter *cases*
  '(;; [H8SX-SM] 1.8.5, example 1: "MOV.W R0, @ER0+: When ER0 before execution is H'12345678, H'567A is written
    ;; at H'12345678"
    (4 "mov.w R0,@ER0+" (#x0153 #x6D80) (:er0 #x12345678) (:er0 #x1234567A (:m16 #x12345678 #x567A) :pc #x804))
    ;; example 2: "MOV.B @ER0+, @ER0+: When ER0 before execution is H'00001000, H'00001000 is read and the contents
    ;; are written at H'00001001. ER0 after execution is H'00001002"
    (4 "mov.b @ER0+,@ER0+" (#x0178 #x8080) (:er0 #x1000 (:m16 #x1000 #x5A00)) (:er0 #x1002 (:m16 #x1000 #x5A5A)))
    ;; example 3: "XOR.B R0L, @ER0+", ER0 H'00001234: "the read data is EORed with H'35 and the result is written
    ;; at H'00001234"; H'0F xor H'35 = H'3A
    (4 "xor.b R0L,@ER0+" (#x0179 #x8058) (:er0 #x1234 (:m8 #x1234 #x0F)) (:er0 #x1235 (:m8 #x1234 #x3A)))
    ;; [H8S-SM] 2.2.50 (2), notes: "the value saved on the stack is the ER7 value after effective address calculation"
    (1 "mov.w R1,@-ER1" (#x6D91) (:er1 #x4002) (:er1 #x4000 (:m16 #x4000 #x4000)))
    ;; #xx:4 is unsigned: 2 * 15 = 30
    (4 "muls.w #15,R0" (#x01C6 #x50F0) (:er0 2) (:er0 30 :ccr 0))
    (4 "mulu/u.l ER1,ER0 high" (#x01CB #x5210) (:er0 #xFFFFFFFF :er1 #xFFFFFFFF) (:er0 #xFFFFFFFE))
    ;; [H8S-SM] 2.2.27, notes: "The N flag may therefore be set to 1 when the quotient is zero"; Z: the divisor is 0
    (2 "divxs.b -1/2: 0 rest -1, N" (#x01D0 #x5190) (:er0 #xFFFF :er1 2) (:er0 #xFF00 :ccr #x08))
    (4 "divs.w -1/2: 0, N" (#x01D2 #x5110) (:er0 #xFFFF :er1 2) (:er0 0 :ccr #x08))
    (4 "divs.w 1/0: Z" (#x01D2 #x5110) (:er0 1 :er1 0) (:ccr #x04))
    ;; a shift count in a register has 5 bits: 33 is 1
    (4 "shll.l R1L=33,ER0" (#x7898 #x1030) (:er0 #x80000001 :er1 33) (:er0 2 :ccr 1))
    ;; H'AD = 1010 1101, mask 0011 1000: 101, right-aligned
    (4 "bfld #38,@ER1,R2L" (#x7C10 #xFA38) (:er1 #x4000 :ccr #x2F (:m8 #x4000 #xAD)) (:er2 5 :ccr #x2F))
    ;; 010 into the bits 5 to 3 of H'FF: 1101 0111
    (4 "bfst R2L,#38,@aa:16" (#x6A18 #x4000 #xFA38) (:er2 2 (:m8 #x4000 #xFF)) ((:m8 #x4000 #xD7) :pc #x806))
    ;; the displacement of the source, the word of the destination, its displacement
    (4 "add.l @(d:16,ER1),@(d:32,ER2)" (#x0104 #x6F1C #x0010 #xCA10 #x0000 #x0020)
     (:er1 #x4000 :er2 #x5000 (:m32 #x4010 1) (:m32 #x5020 #x7FFFFFFF)) ((:m32 #x5020 #x80000000) :ccr #x2A :pc #x80C))
    ;; the displacement comes before the immediate here, after it in MOV #xx:16
    (4 "add.w #1234,@(d:16,ER1)" (#x015E #xC110 #x0010 #x1234)
     (:er1 #x4000 (:m16 #x4010 #x1111)) ((:m16 #x4010 #x2345) :ccr 0 :pc #x808))
    (4 "mov.l #8000:16,@aa:16" (#x7A7C #x8000 #x4000 #x4010) ((:m32 #x4010 -1)) ((:m32 #x4010 #x8000) :ccr 0 :pc #x808))
    ;; index registers: R1L zero-extended, ER2 whole
    (4 "mov.b @(d:16,R1L.B),@(d:32,ER2.L)" (#x0178 #xD1FA #x4000 #x0000 #x4100)
     (:er1 #xFFFFFF05 :er2 #x100 (:m8 #x4005 #x80)) ((:m8 #x4200 #x80) :ccr 8 :pc #x80A))
    ;; the index scaled by the operand size: H'4000 + 3 * 4
    (4 "mov.l @(d:16,R1.W),ER0" (#x0102 #x6F10 #x4000) (:er1 #x00090003 (:m32 #x400C 7)) (:er0 7 :pc #x806))
    (4 "bra/bc #1,@aa:16,d:16" (#x6A10 #x4010 #x5810 #x0020) ((:m8 #x4010 #xFD)) (:pc #x828))
    (4 "bra/bc not taken" (#x6A10 #x4010 #x5810 #x0020) ((:m8 #x4010 #x02)) (:pc #x808))
    (4 "bsr/bs #1,@ER1,d:16" (#x7C10 #x5C90 #x0020) (:er1 #x4000 :er7 #x8000 (:m8 #x4000 2))
     (:pc #x826 :er7 #x7FFC (:m32 #x7FFC #x806)))
    (4 "bset/eq #5,@ER1, Z=1" (#x7D10 #x7057) (:er1 #x4000 :ccr 4 (:m8 #x4000 0)) ((:m8 #x4000 #x20) :ccr 4))
    (4 "bset/eq #5,@ER1, Z=0" (#x7D10 #x7057) (:er1 #x4000 (:m8 #x4000 0)) ((:m8 #x4000 0)))
    ;; SBR is H'FFFFFF00 after a reset
    (4 "bistz #5,@aa:8, Z=0" (#x7F10 #x67D7) ((:m8 #xFFFFFF10 0)) ((:m8 #xFFFFFF10 #x20)))
    ;; Z keeps its value for a zero result
    (4 "addx.l @ER1-,@ER2-" (#x0106 #x6D1D #xA210) (:er1 #x4000 :er2 #x5000 :ccr 5 (:m32 #x4000 -1) (:m32 #x5000 0))
     (:er1 #x3FFC :er2 #x4FFC (:m32 #x5000 0) :ccr #x25))
    (4 "subx.w #0,@ER1" (#x7D91 #x7930 #x0000) (:er1 #x4000 :ccr 5 (:m16 #x4000 0)) ((:m16 #x4000 #xFFFF) :ccr #x29))
    (4 "shlr.l #16,@-ER1" (#x0107 #x6D18 #x11F8) (:er1 #x4004 (:m32 #x4000 #x8000FFFF))
     (:er1 #x4000 (:m32 #x4000 #x8000) :ccr 1))
    (4 "exts.l #2,@ER1" (#x0104 #x6918 #x17E0) (:er1 #x4000 (:m32 #x4000 #x12345680)) ((:m32 #x4000 #xFFFFFF80) :ccr 8))
    ;; H'102 * 4 + H'10
    (4 "mova/l.l @(d:16,@ER1+.W),ER3" (#x015F #x81D3 #x0010) (:er1 #x4000 (:m16 #x4000 #x102)) (:er1 #x4002 :er3 #x418))
    (4 "cmp.w #5,@aa:16" (#x6B18 #x4000 #x1F50) ((:m16 #x4000 5)) (:ccr 4 (:m16 #x4000 5) :pc #x806))
    ;; ER7 is read back but not restored
    (3 "ldm.l @SP+,(ER6-ER7)" (#x0110 #x6D77) (:er7 #x8000 (:m32 #x8000 #x11111111) (:m32 #x8004 #x22222222))
     (:er6 #x22222222 :er7 #x8008))
    (3 "stm.l (ER6-ER7),@-SP" (#x0110 #x6DF6) (:er6 #x66666666 :er7 #x8000)
     (:er7 #x7FF8 (:m32 #x7FFC #x66666666) (:m32 #x7FF8 #x7FF8)))
    ;; MAC with one register twice: "the execution addresses are ERn and ERn + 2 ... the value of ERn is ERn + 4";
    ;; 3 * -5
    (3 "mac @ER1+,@ER1+" (#x0160 #x6D11) (:er1 #x2400 (:m16 #x2400 3) (:m16 #x2402 #xFFFB))
     (:er1 #x2404 :macl #xFFFFFFF1 :mach #xFFFFFFFF))
    ;; extended memory indirect: H'80 + 1 is the vector, at H'204
    (4 "jmp @@vec:7" (#x5981) ((:m32 #x204 #x2468)) (:pc #x2468))
    ;; [H8SX-SM] 1.5.5, 1.5.6: the low 12 bits of VBR and 8 of SBR read as 0
    (4 "ldc.l ER1,VBR" (#x0361) (:er1 #x12345FFF) (:vbr #x12345000))
    (4 "ldc.l ER1,SBR" (#x0371) (:er1 #x12345FFF) (:sbr #x12345F00))
    ;; no ERn- on @(d:2,ERn) with d = 0, and no second operand form of nibble 5
    (4 "illegal second address" (#x0178 #x8050) () (:stop 2))))

(defun case-place (cpu key)
  (ecase key
    (:ccr (h8-ccr cpu)) (:pc (h8-pc cpu)) (:stop (h8-stop cpu)) (:mach (h8-mach cpu)) (:macl (h8-macl cpu))
    (:vbr (h8-vbr cpu)) (:sbr (h8-sbr cpu))
    ((:er0 :er1 :er2 :er3 :er4 :er5 :er6 :er7) (aref (h8-er cpu) (position key '(:er0 :er1 :er2 :er3 :er4 :er5 :er6 :er7))))))

(defun peek (key a) (ecase key (:m8 (mem-read 8 a :be)) (:m16 (mem-read 16 a :be)) (:m32 (mem-read 32 a :be))))
(defun poke (key a v)
  (ecase key
    (:m8 (mem-write 8 a (ldb (byte 8 0) v) :be))
    (:m16 (mem-write 16 a (ldb (byte 16 0) v) :be))
    (:m32 (mem-write 32 a (ldb (byte 32 0) v) :be))))

(defun test-cases (m)
  (loop for (lev what words before after) in *cases*
        when (>= (level m) lev)
          do (let ((cpu (make-h8-cpu)))
               (loop for w in words for a from #x800 by 2 do (mem-write 16 a w :be))
               (funcall (mfn m "START") cpu #x800 0)
               (loop while before
                     do (let ((k (pop before)))
                          (cond ((consp k) (poke (first k) (second k) (third k)))
                                ((eq k :ccr) (setf (h8-ccr cpu) (pop before)))
                                (t (setf (aref (h8-er cpu) (position k '(:er0 :er1 :er2 :er3 :er4 :er5 :er6 :er7)))
                                         (pop before))))))
               (steps m cpu)
               (loop while after
                     do (let ((k (pop after)))
                          (if (consp k)
                              (want m (format nil "~A: @~X" what (second k)) (peek (first k) (second k)) (third k))
                              (want m (format nil "~A: ~(~A~)" what k) (case-place cpu k) (pop after))))))))

(defun test-delay-slot (m)
  ;; [H8SX-SM] 2.2.24: BRA/S "branches unconditionally to a specified address after the next instruction (delay slot)"
  (let ((cpu (setup m '((bra-s.r8 2) (add.b.i8.rd8 8 1) (add.b.i8.rd8 8 2) (nop)))))
    (steps m cpu 2)
    (want m "bra/s: the slot runs" (aref (h8-er cpu) 0) 1)
    (want m "bra/s: the target" (h8-pc cpu) #x1006))
  ;; 3.3.3: an instruction of several words there is an illegal slot instruction
  (let ((cpu (setup m '((bra-s.r8 2) (mov.w.i16.rd16 0 :w16 1) (nop)))))
    (steps m cpu 2)
    (want m "bra/s: two words in the slot" (h8-stop cpu) 2)))

(defun test-exr (m)
  ;; interrupt control mode 2: [H8S-SM] figure 3.3 (d), [H8SX-SM] figure 1.7
  (mem-write 32 (* 4 8) #x2200 :be) (mem-write 32 (* 4 5) #x2300 :be) (mem-write 32 (* 4 64) #x2380 :be)
  (mem-write 16 #x2200 #x5670 :be)
  (let ((cpu (setup m '((trapa.i2 0) (nop)))))
    (setf (h8-exr-valid cpu) 1 (h8-exr cpu) #x83 (h8-ccr cpu) 5)
    (steps m cpu)
    (want m "trapa: SP" (aref (h8-er cpu) 7) #x7FFA)
    (want m "trapa: EXR on the stack" (mem-read 8 #x7FFA :be) #xFB)
    (want m "trapa: CCR on the stack" (mem-read 8 (if (= (level m) 4) #x7FFB #x7FFC) :be) 5)
    (want m "trapa: PC on the stack" (logand (mem-read 32 #x7FFC :be) #xFFFFFF) #x1002)
    (want m "trapa: T cleared, I2-I0 kept" (h8-exr cpu) 3)
    (steps m cpu)
    ;; "Trace exception-handling is not executed at the end of the RTE instruction"
    (want m "rte: PC, no trace" (h8-pc cpu) #x1002)
    (want m "rte: EXR" (h8-exr cpu) #x83)
    (want m "rte: CCR" (h8-ccr cpu) 5)
    (want m "rte: SP" (aref (h8-er cpu) 7) #x8000)
    (steps m cpu)
    (want m "trace after the nop" (h8-pc cpu) #x2300))
  (let ((cpu (setup m '((nop) (nop)))))
    (setf (h8-exr-valid cpu) 1 (h8-exr cpu) 3 (h8-irq cpu) 3 (h8-ivec cpu) 64)
    (steps m cpu)
    (want m "interrupt level 3 masked by 3" (h8-pc cpu) #x1002)
    (setf (h8-irq cpu) 4)
    (steps m cpu)
    (want m "interrupt level 4 taken" (h8-pc cpu) #x2380)))

(defun test-mac-flags (m)
  ;; [H8S-SM] 2.2.38, 2.2.64: saturation at H'7FFFFFFF, V-MULT in bit 0 of MACH; STMAC copies N, Z, V of the multiplier
  (mem-write 32 #x2400 #x40004000 :be)
  (let ((cpu (setup m '((ldmac.rs32.mac 1 1) (mac.pinc.pinc 0 0) (stmac.mac.rd32 1 2) (clrmac) (stmac.mac.rd32 1 3)))))
    (setf (aref (h8-er cpu) 0) #x2400 (aref (h8-er cpu) 1) #x7FFFFFF0 (h8-macs cpu) 1)
    (steps m cpu 3)
    (want m "mac saturates: MACL" (aref (h8-er cpu) 2) #x7FFFFFFF)
    (want m "mac saturates: MACH bit 0" (logand (h8-mach cpu) 1) 1)
    (want m "stmac: V" (h8-ccr cpu) 2)
    (steps m cpu 2)
    (want m "clrmac clears V-MULT" (logand (h8-ccr cpu) 2) 0)))

(dolist (m (h8300-models))
  (test-common m)
  (test-cases m)
  (when (>= (level m) 2) (test-h8h m))
  (when (>= (level m) 3) (test-h8s m) (test-exr m) (test-mac-flags m))
  (when (>= (level m) 4) (test-h8sx m) (test-delay-slot m)))

(summary)
