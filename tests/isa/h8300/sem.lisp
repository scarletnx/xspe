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
    (want m "ldc/stc EXR -> R6L" (ldb (byte 8 0) (aref (h8-er cpu) 6)) #x83)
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

(dolist (m (h8300-models))
  (test-common m)
  (when (>= (level m) 2) (test-h8h m))
  (when (>= (level m) 3) (test-h8s m))
  (when (>= (level m) 4) (test-h8sx m)))

(summary)
