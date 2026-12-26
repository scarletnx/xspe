;;;; scudsp.lisp - unit tests for Saturn SCU DSP (05FE0080h..8Ch, 48-bit MAC/ALU, loops, branches, DMA, ENDI IRQ).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.saturn)

(declaim (type u32 *scudsp-fails*))
(defparameter *scudsp-fails* 0)

(defmacro check-dsp (label got want)
  (let ((g (gensym "G")) (w (gensym "W")))
    `(let ((,g ,got) (,w ,want))
       (declare (type u32 ,g ,w))
       (if (= ,g ,w)
           (say 0 "ok " ,label)
           (progn
             (setq *scudsp-fails* (+ *scudsp-fails* 1))
             (say 0 "FAIL " ,label " got " (hex ,g 8) " want " (hex ,w 8))))
       nil)))

(defun dsp-emit (w)
  (declare (type u32 w))
  (sat-write32 #x25FE0084 w)
  nil)

(defun test-scudsp-ports ()
  (saturn-reset)
  (setq *audio-on* 0)

  ;; 1. PDA/PDD read/write and 8-bit RA auto-increment across bank boundary (3Fh -> 40h)
  (sat-write32 #x25FE0088 #x3F)         ; PDA = bank 0 word 63
  (sat-write32 #x25FE008C #x11223344)   ; PDD -> bank 0[63], RA -> 40h
  (sat-write32 #x25FE008C #x55667788)   ; PDD -> bank 1[0],  RA -> 41h
  (sat-write32 #x25FE0088 #x3F)
  (check-dsp "dsp-pdd-b0-63" (sat-read32 #x25FE008C) #x11223344)
  (check-dsp "dsp-pdd-b1-0"  (sat-read32 #x25FE008C) #x55667788)
  ;; Write-only PPD/PDA return 0 on read
  (check-dsp "dsp-ppd-wo"    (sat-read32 #x25FE0084) 0)
  (check-dsp "dsp-pda-wo"    (sat-read32 #x25FE0088) 0)

  ;; 2. Running DSP blocks PDD reads (FFFFFFFFh) & writes; EP pauses and PR resumes
  (sat-write32 #x25FE0080 #x00008000)   ; LE=1, PC=0, EX=0
  (dsp-emit #x00000000)                 ; 0: NOP
  (dsp-emit #x00000000)                 ; 1: NOP
  (dsp-emit #xF0000000)                 ; 2: END
  (sat-write32 #x25FE0080 #x00018000)   ; EX=1, LE=1, PC=0
  (check-dsp "dsp-pdd-busy"  (sat-read32 #x25FE008C) #xFFFFFFFF)
  (check-dsp "dsp-ppaf-ex1"  (logand (sat-read32 #x25FE0080) #x00010000) #x00010000)
  (sat-write32 #x25FE0080 #x02010000)   ; EP=1 (pause)
  (check-dsp "dsp-ppaf-ep0"  (logand (sat-read32 #x25FE0080) #x00010000) 0)
  (sat-write32 #x25FE0080 #x04010000)   ; PR=1 (resume)
  (check-dsp "dsp-ppaf-pr1"  (logand (sat-read32 #x25FE0080) #x00010000) #x00010000)
  (scudsp-run 16)
  ;; END at addr 2 -> EX=0, PC reads back (2 + 2) = 4
  (check-dsp "dsp-end-ex0"   (logand (sat-read32 #x25FE0080) #x00010000) 0)
  (check-dsp "dsp-end-pc4"   (logand (sat-read32 #x25FE0080) #xFF) 4)

  ;; 3. Single-step (ES=1) executes 1 instruction per write
  (sat-write32 #x25FE0080 #x00008000)   ; LE=1, PC=0, EX=0
  (dsp-emit #x8000002A)                 ; 0: MVI #x2A, MC0
  (dsp-emit #xF0000000)                 ; 1: END
  (sat-write32 #x25FE0080 #x00008000)   ; LE=1, PC=0 (flushes prefetch to NOP)
  (sat-write32 #x25FE0080 #x00020000)   ; ES=1: exec NOP, fetch PRG[0], PC -> 1
  (check-dsp "dsp-es-pc1"    (logand (sat-read32 #x25FE0080) #xFF) 1)
  (sat-write32 #x25FE0080 #x00020000)   ; ES=1: exec MVI #x2A,MC0, fetch PRG[1], PC -> 2
  (sat-write32 #x25FE0088 #x00)
  (check-dsp "dsp-es-val"    (sat-read32 #x25FE008C) #x2A)
  nil)

(defun test-scudsp-mac-lps-irq ()
  (saturn-reset)
  (setq *audio-on* 0)
  ;; Unmask SCU DSP End IRQ (bit 5 -> 0 in IMS)
  (sat-write32 #x25FE00A0 (logandc2 #x0000BFFF +scu-irq-dsp+))

  ;; Load Q16.16 vectors into M0 ([2.0, -3.0, 4.0]) and M1 ([5.0, 6.0, -0.5])
  ;; Dot product: 2*5 + (-3)*6 + 4*(-0.5) = 10 - 18 - 2 = -10.0 -> ALH = FFF60000h
  (sat-write32 #x25FE0088 #x00)         ; M0[0..2]
  (sat-write32 #x25FE008C #x00020000)   ; +2.0
  (sat-write32 #x25FE008C #xFFFD0000)   ; -3.0
  (sat-write32 #x25FE008C #x00040000)   ; +4.0
  (sat-write32 #x25FE0088 #x40)         ; M1[0..2]
  (sat-write32 #x25FE008C #x00050000)   ; +5.0
  (sat-write32 #x25FE008C #x00060000)   ; +6.0
  (sat-write32 #x25FE008C #xFFFF8000)   ; -0.5

  ;; Program:
  ;;  0: MVI 1, LOP                         (A8000001h: LOP=1 -> LPS repeats 2x)
  ;;  1: CLR A | MOV MC0,X | MOV MC1,Y      (024B4000h: xOp=4 xSrc=4, yOp=5 ySrc=5)
  ;;  2: MOV MUL,P | MOV MC0,X | MOV MC1,Y  (03494000h: xOp=6 xSrc=4, yOp=4 ySrc=5)
  ;;  3: LPS                                (E8000000h)
  ;;  4: AD2 | MOV MUL,P | MOV ALU,A | MOV MC0,X | MOV MC1,Y
  ;;     (1B4D4000h: alu=6, xOp=6 xSrc=4, yOp=6 ySrc=5)
  ;;  5: AD2 | MOV ALH,MC2                  (1800320Ah: alu=6, d1Op=3 d1Dst=2 d1Src=A)
  ;;  6: ENDI                               (F8000000h)
  (sat-write32 #x25FE0080 #x00008000)
  (dsp-emit #xA8000001)
  (dsp-emit #x024B4000)
  (dsp-emit #x03494000)
  (dsp-emit #xE8000000)
  (dsp-emit #x1B4D4000)
  (dsp-emit #x1800320A)
  (dsp-emit #xF8000000)
  (sat-write32 #x25FE0080 #x00018000)   ; start at PC=0
  (scudsp-run 32)

  ;; Verify dot product in M2[0] (RA = 80h)
  (sat-write32 #x25FE0088 #x80)
  (check-dsp "dsp-dot-alh" (sat-read32 #x25FE008C) #xFFF60000)
  ;; Verify SCU DSP End IRQ (IST bit 5, SH-2 IRL=10, vec=45h)
  (check-dsp "dsp-irq-ist" (logand (sat-read32 #x25FE00A4) +scu-irq-dsp+) +scu-irq-dsp+)
  (check-dsp "dsp-irq-lvl" (sh-irq *msh2*) 10)
  (check-dsp "dsp-irq-vec" (sh-ivec *msh2*) #x45)
  ;; PPAF read sees E=1, S=1, Z=0, EX=0, PC=8 (6+2), and clears E on read
  (let ((ppaf1 (sat-read32 #x25FE0080))
        (ppaf2 (sat-read32 #x25FE0080)))
    (declare (type u32 ppaf1 ppaf2))
    (check-dsp "dsp-endi-e1"  (logand ppaf1 #x00040000) #x00040000)
    (check-dsp "dsp-endi-s1"  (logand ppaf1 #x00400000) #x00400000)
    (check-dsp "dsp-endi-pc8" (logand ppaf1 #xFF) 8)
    (check-dsp "dsp-e-clr"    (logand ppaf2 #x00040000) 0))
  nil)

(defun test-scudsp-alu-conflicts ()
  (saturn-reset)
  (setq *audio-on* 0)

  ;; Seed M0[0]=7FFFFFFFh, M0[1]=00000001h, M1[0]=80000001h, M1[1]=01234567h
  (sat-write32 #x25FE0088 #x00)
  (sat-write32 #x25FE008C #x7FFFFFFF)
  (sat-write32 #x25FE008C #x00000001)
  (sat-write32 #x25FE0088 #x40)
  (sat-write32 #x25FE008C #x80000001)
  (sat-write32 #x25FE008C #x01234567)

  ;; Test ADD (signed overflow sets sticky V=1), SUB (borrow sets C=1), SR (arith + C=bit0),
  ;; RL8 (rotl 8 + C=bit24), and same-bank conflict suppression (X reads M0 while D1 writes MC0)
  ;;  0: MOV MC0,A | MOV MC0,P (wait: put 7FFFFFFFh in A via Y=MC0, 1 in P via X=MC0? Use MVI!)
  ;;  0: MOV MC0,A                  (00060000h: yOp=3 ySrc=4 -> AC=7FFFFFFFh, CT0->1)
  ;;  1: MOV MC0,P                  (01C00000h: xOp=3 xSrc=4 -> P=1, CT0->2)
  ;;  2: ADD | MOV ALL,MC2          (10003209h: alu=4 -> 80000000h, S=1 V=1 C=0, M2[0]=80000000h)
  ;;  3: MOV MC1,A                  (00074000h: yOp=3 ySrc=5 -> AC=80000001h, CT1->1)
  ;;  4: SR  | MOV ALL,MC2          (20003209h: alu=8 -> C0000000h, C=1, M2[1]=C0000000h)
  ;;  5: MOV MC1,A                  (00074000h: yOp=3 ySrc=5 -> AC=01234567h, CT1->2)
  ;;  6: RL8 | MOV ALL,MC2          (3C003209h: alu=F -> 23456701h, C=1 (bit24 of 01234567h), M2[2])
  ;;  7: MOV 0,CT0                  (00001C00h: d1Op=1 d1Dst=C imm=0 -> CT0=0)
  ;;  8: MOV M0,X | MOV #55,MC0     (02001055h: X reads bank 0 -> D1 write to MC0 SUPPRESSED!)
  ;;  9: SUB | MOV M0,A | MOV #2,P  (prepare SUB: 0 - 1 -> borrow C=1)
  ;;     Split into 9: CLR A | MOV #1,PL (00021501h), 10: SUB | MOV ALL,MC2 (14003209h)
  ;; 11: END                        (F0000000h)
  (sat-write32 #x25FE0080 #x00008000)
  (dsp-emit #x00070000)                 ; 0: yOp=3(MOV [s],A) ySrc=4(MC0) -> bits 19:14 = 011_100 = 0x1C << 14 = 0x70000
  (dsp-emit #x01C00000)                 ; 1: xOp=3(MOV [s],P) xSrc=4(MC0) -> bits 25:20 = 011_100 = 0x1C << 20 = 0x1C00000
  (dsp-emit #x10003209)                 ; 2: ADD | MOV ALL,MC2
  (dsp-emit #x00074000)                 ; 3: MOV MC1,A
  (dsp-emit #x20003209)                 ; 4: SR | MOV ALL,MC2
  (dsp-emit #x00074000)                 ; 5: MOV MC1,A
  (dsp-emit #x3C003209)                 ; 6: RL8 | MOV ALL,MC2
  (dsp-emit #x00001C00)                 ; 7: MOV 0,CT0
  (dsp-emit #x02001055)                 ; 8: MOV M0,X | MOV #55h,MC0 (suppressed!)
  (dsp-emit #x00021501)                 ; 9: CLR A | MOV #1,PL
  (dsp-emit #x14003209)                 ; 10: SUB | MOV ALL,MC2 (0 - 1 = FFFFFFFFh, C=1)
  (dsp-emit #xF0000000)                 ; 11: END
  (sat-write32 #x25FE0080 #x00018000)
  (scudsp-run 32)

  (sat-write32 #x25FE0088 #x80)         ; M2[0..3]
  (check-dsp "dsp-alu-add"    (sat-read32 #x25FE008C) #x80000000)
  (check-dsp "dsp-alu-sr"     (sat-read32 #x25FE008C) #xC0000000)
  (check-dsp "dsp-alu-rl8"    (sat-read32 #x25FE008C) #x23456701)
  (check-dsp "dsp-alu-sub"    (sat-read32 #x25FE008C) #xFFFFFFFF)
  ;; M0[0] must remain 7FFFFFFFh (same-bank D1 write suppressed) and CT0 stayed 0
  (sat-write32 #x25FE0088 #x00)
  (check-dsp "dsp-conflict-m0" (sat-read32 #x25FE008C) #x7FFFFFFF)
  (check-dsp "dsp-conflict-ct" (aref *dsp-ct* 0) 0)
  ;; Sticky V (from ADD at step 2) and C=1 (from SUB borrow at step 10) visible in PPAF
  (let ((ppaf (sat-read32 #x25FE0080)))
    (declare (type u32 ppaf))
    (check-dsp "dsp-sticky-v"  (logand ppaf #x00080000) #x00080000)
    (check-dsp "dsp-sub-c1"    (logand ppaf #x00100000) #x00100000)
    (check-dsp "dsp-v-clr"     (logand (sat-read32 #x25FE0080) #x00080000) 0))
  nil)

(defun test-scudsp-branch-btm-dma ()
  (saturn-reset)
  (setq *audio-on* 0)

  ;; 1. Test MVI ...,PC (saves TOP=delay slot), BTM loop (LOP+1 = 4 iterations),
  ;;    JMP with delay slot, and D0-bus DMA (WRAM-H <-> Data RAM, B-Bus stride, invalid bus)
  (dotimes (i 4)
    (sat-write32 (+ #x06040000 (ash i 2)) (wrap 32 (+ #x10 i))))
  (dotimes (i 4)
    (sat-write32 (+ #x06040100 (ash i 2)) 0))

  ;; Program:
  ;;  0: MVI 01810000h, RA0     (99810000h: dst=6, SImm25 = 06040000h >> 2 = 01810000h?
  ;;     Note bit 24 of 01810000h is 1 (negative in 25-bit signed, still masks to 01810000h!)
  ;;  1: MVI 01810040h, WA0     (9D810040h: dst=7, 06040100h >> 2 = 01810040h)
  ;;  2: DMA D0, M0, #4 (add=2 -> +4B, H=0, fmt=0, DIR=0, DRW=0, len=4 -> C0010004h)
  ;;  3: MOV 0, CT0             (00001C00h)
  ;;  4: MVI 3, LOP             (A8000003h: 4 iterations via BTM)
  ;;  5: MVI #6, PC             (B0000006h: TOP <- 6 (delay slot!), PC <- 6)
  ;;     Wait: use MOV #6,TOP directly (00001B06h) so step 6 is loop body!
  ;;  5: MOV #6, TOP            (00001B06h: TOP = 6)
  ;;  6: MOV MC0, A             (00070000h: AC = M0[CT0++])
  ;;  7: MOV #1, PL             (00001501h: P = 1)
  ;;  8: BTM                    (E0000000h: branch to TOP=6 if LOP!=0, 1 delay slot!)
  ;;  9: ADD | MOV ALL, MC2     (10003209h: delay slot! M2[CT2++] = M0[i] + 1)
  ;; 10: MOV 0, CT2             (00001E00h: rewind CT2 to M2[0] before DMA out)
  ;; 11: DMA M2, D0, #4 (add=2 -> +4B, H=0, fmt=0, DIR=1, DRW=2, len=4 -> C0011204h)
  ;; 12: MOV 0, CT2             (00001E00h)
  ;; 13: MVI 01700000h, WA0     (9D700000h: 05C00000h VDP1 VRAM B-Bus >> 2 = 01700000h)
  ;; 14: DMAH M2, D0, #2 (add=1 -> +2B/halfword, H=1, fmt=0, DIR=1, DRW=2, len=2 -> C000D202h)
  ;; 15: MVI #17, PC            (B0000011h: TOP <- 16 (delay slot), PC <- 17)
  ;; 16: MVI #77h, MC3          (8C000077h: delay slot executes! M3[0] = 77h)
  ;; 17: JMP #19                (D0000013h: skips 18? No, 18 is delay slot, 19 is target!)
  ;; 18: MVI #88h, MC3          (8C000088h: JMP delay slot executes! M3[1] = 88h)
  ;; 19: END                    (F0000000h)
  (sat-write32 #x25FE0080 #x00008000)
  (dsp-emit #x99810000)                 ; 0: MVI 01810000h, RA0 (06040000h)
  (dsp-emit #x9D810040)                 ; 1: MVI 01810040h, WA0 (06040100h)
  (dsp-emit #xC0010004)                 ; 2: DMA D0->M0, 4 longwords, add_mode=2 (+4B)
  (dsp-emit #x00001C00)                 ; 3: MOV 0, CT0
  (dsp-emit #xA8000003)                 ; 4: MVI 3, LOP (4 iterations)
  (dsp-emit #x00001B06)                 ; 5: MOV 6, TOP
  (dsp-emit #x00070000)                 ; 6: MOV MC0, A
  (dsp-emit #x00001501)                 ; 7: MOV 1, PL
  (dsp-emit #xE0000000)                 ; 8: BTM
  (dsp-emit #x10003209)                 ; 9: ADD | MOV ALL, MC2 (BTM delay slot!)
  (dsp-emit #x00001E00)                 ; 10: MOV 0, CT2
  (dsp-emit #xC0011204)                 ; 11: DMA M2->D0, 4 longwords, add_mode=2 (+4B), H=0
  (dsp-emit #x00001E00)                 ; 12: MOV 0, CT2
  (dsp-emit #x9D700000)                 ; 13: MVI 01700000h, WA0 (05C00000h VDP1 VRAM B-Bus)
  (dsp-emit #xC000D202)                 ; 14: DMAH M2->D0, 2 longwords, add_mode=1 (+2B/hw), H=1
  (dsp-emit #xB0000011)                 ; 15: MVI 17, PC (TOP <- 16, PC <- 17)
  (dsp-emit #x8C000077)                 ; 16: MVI 77h, MC3 (MVI PC delay slot!)
  (dsp-emit #xD0000013)                 ; 17: JMP 19
  (dsp-emit #x8C000088)                 ; 18: MVI 88h, MC3 (JMP delay slot!)
  (dsp-emit #xF0000000)                 ; 19: END
  (sat-write32 #x25FE0080 #x00018000)
  (scudsp-run 64)

  ;; Verify WRAM-H output (each element incremented by 1 through BTM loop)
  (check-dsp "dsp-dma-w0"    (sat-read32 #x06040100) #x11)
  (check-dsp "dsp-dma-w1"    (sat-read32 #x06040104) #x12)
  (check-dsp "dsp-dma-w2"    (sat-read32 #x06040108) #x13)
  (check-dsp "dsp-dma-w3"    (sat-read32 #x0604010C) #x14)
  ;; Verify B-Bus contiguous 16-bit write to VDP1 VRAM (05C00000h..07h) & DMAH kept WA0
  (check-dsp "dsp-bbus-w0"   (sat-read32 #x25C00000) #x11)
  (check-dsp "dsp-bbus-w1"   (sat-read32 #x25C00004) #x12)
  (check-dsp "dsp-dmah-wa0"  *dsp-wa0* #x01700000)
  ;; Verify BTM wrapped LOP to 0xFFF, MVI PC saved TOP=16, and both delay slots ran
  (check-dsp "dsp-btm-lop"   *dsp-lop* #x0FFF)
  (check-dsp "dsp-mvipc-top" *dsp-top* 16)
  (sat-write32 #x25FE0088 #xC0)
  (check-dsp "dsp-mvi-dslot" (sat-read32 #x25FE008C) #x77)
  (check-dsp "dsp-jmp-dslot" (sat-read32 #x25FE008C) #x88)
  nil)

(define-entry main "main" ()
  (test-scudsp-ports)
  (test-scudsp-mac-lps-irq)
  (test-scudsp-alu-conflicts)
  (test-scudsp-branch-btm-dma)
  (if (= *scudsp-fails* 0)
      (say 0 "PASS saturn_scudsp")
      (say 0 "FAIL saturn_scudsp count=" (udec *scudsp-fails*)))
  (if (= *scudsp-fails* 0) 0 1))
