;;;; sem.lisp - Z80 instruction set tests: ALU, DAA, CB, DD/FD IX/IY, ED block ops, EX/EXX, interrupts.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.z80)

(defparameter *fails* 0)

(defun check (what got expected)
  (if (eql got expected)
      (format t "~A: ok~%" what)
      (progn (setq *fails* (+ *fails* 1))
             (format t "~A: BAD, got ~X expected ~X~%" what got expected))))

(defun load-bytes (addr bytes)
  (let ((a addr))
    (dolist (b bytes)
      (mem-write 8 a b)
      (setq a (+ a 1)))))

(let ((cpu (make-z80)))
  ;; 1. Basic loads, 8-bit ALU, flags, DJNZ loop (sum 1..5 = 15)
  (z80-reset cpu)
  (load-bytes 0 '(#x3E #x00          ; LD A, 0
                  #x06 #x05          ; LD B, 5
                  #x80               ; ADD A, B
                  #x10 #xFD          ; DJNZ -3
                  #x76))             ; HALT
  (z80-run cpu 30)
  (check "DJNZ sum 1..5" (z80-a cpu) 15)
  (check "DJNZ B=0" (z80-b cpu) 0)
  (check "HALT reached" (z80-halt cpu) 1)

  ;; 2. DAA (BCD addition: 0x19 + 0x28 = 0x47)
  (z80-reset cpu)
  (load-bytes 0 '(#x3E #x19 #xC6 #x28 #x27))
  (z80-run cpu 3)
  (check "DAA 19+28=47" (z80-a cpu) #x47)

  ;; 3. EX AF,AF' and EXX
  (z80-reset cpu)
  (load-bytes 0 '(#x3E #x12 #x08 #x3E #x34 #x08   ; LD A,12; EX AF; LD A,34; EX AF
                  #x01 #xAA #xBB #xD9 #x01 #xCC #xDD #xD9)) ; LD BC,BBAA; EXX; LD BC,DDCC; EXX
  (z80-run cpu 8)
  (check "EX AF restores A" (z80-a cpu) #x12)
  (check "EX AF saved A'" (z80-a2 cpu) #x34)
  (check "EXX restores BC" (logior (ash (z80-b cpu) 8) (z80-c cpu)) #xBBAA)
  (check "EXX saved B'C'" (logior (ash (z80-b2 cpu) 8) (z80-c2 cpu)) #xDDCC)

  ;; 4. IX indexed load/store + DD CB bit/set/shift
  (z80-reset cpu)
  (load-bytes 0 '(#xDD #x21 #x00 #x10       ; LD IX, 1000h
                  #xDD #x36 #x02 #x05       ; LD (IX+2), 05h
                  #xDD #xCB #x02 #xE6       ; SET 4, (IX+2) -> 15h
                  #xDD #xCB #x02 #x20       ; SLA (IX+2), B -> 2Ah in mem and B
                  #xDD #x7E #x02))          ; LD A, (IX+2)
  (z80-run cpu 5)
  (check "DD CB SET+SLA mem" (mem-read 8 #x1002) #x2A)
  (check "DD CB SLA copy to B" (z80-b cpu) #x2A)
  (check "LD A,(IX+2)" (z80-a cpu) #x2A)

  ;; 5. ED LDIR block copy + SBC HL, DE
  (z80-reset cpu)
  (load-bytes #x2000 '(#x11 #x22 #x33 #x44))
  (load-bytes 0 '(#x21 #x00 #x20            ; LD HL, 2000h
                  #x11 #x10 #x20            ; LD DE, 2010h
                  #x01 #x04 #x00            ; LD BC, 4
                  #xED #xB0                 ; LDIR (4 iterations)
                  #xB7                      ; OR A (clear carry)
                  #xED #x52))               ; SBC HL, DE (2004 - 2014 = FFF0, C=1)
  (z80-run cpu 9)
  (check "LDIR byte 0" (mem-read 8 #x2010) #x11)
  (check "LDIR byte 3" (mem-read 8 #x2013) #x44)
  (check "LDIR BC=0" (logior (ash (z80-b cpu) 8) (z80-c cpu)) 0)
  (check "SBC HL,DE result" (logior (ash (z80-h cpu) 8) (z80-l cpu)) #xFFF0)
  (check "SBC HL,DE carry" (logand (z80-f cpu) 1) 1)

  ;; 6. EI delay and IM 1 interrupt
  (z80-reset cpu)
  (setf (z80-sp cpu) #x2000 (z80-irq cpu) 1)
  (load-bytes 0 '(#xED #x56                 ; IM 1
                  #xFB                      ; EI
                  #x3E #x77                 ; LD A, 77h (must run before IRQ!)
                  #x00))                    ; NOP
  (load-bytes #x38 '(#x3C #xC9))            ; INC A; RET
  (z80-run cpu 3)                           ; IM 1, EI, LD A,77h -> IRQ now enabled
  (check "EI delay ran LD A,77 before IRQ" (z80-a cpu) #x77)
  (z80-step cpu)                            ; serves IRQ -> PC = 0038h
  (check "IM 1 jumped to 0038h" (z80-pc cpu) #x38)
  (setf (z80-irq cpu) 0)
  (z80-run cpu 2)                           ; INC A; RET
  (check "IM 1 handler incremented A" (z80-a cpu) #x78)
  (check "IM 1 RET restored PC" (z80-pc cpu) 5)

  ;; 7. NMI rising edge
  (z80-reset cpu)
  (setf (z80-sp cpu) #x2000)
  (load-bytes 0 '(#x00))
  (load-bytes #x66 '(#x3E #x99 #xED #x45))   ; LD A, 99h; RETN
  (setf (z80-nmi cpu) 1)
  (z80-step cpu)
  (check "NMI jumped to 0066h" (z80-pc cpu) #x66)
  (check "NMI sets WZ=0066h" (z80-wz cpu) #x66)
  (z80-run cpu 2)
  (check "NMI handler ran" (z80-a cpu) #x99)
  (check "NMI RETN restored PC" (z80-pc cpu) 0)
  (check "NMI RETN sets WZ=PC" (z80-wz cpu) 0)

  ;; 8. WZ (MEMPTR) register tracking across loads, 16-bit ALU, branches, I/O, EX (SP)
  (z80-reset cpu)
  (mem-write 8 #x28FF #x42)
  (load-bytes 0 '(#x3A #xFF #x28            ; LD A, (28FFh) -> WZ = 2900h (16-bit inc)
                  #x32 #xFF #x12            ; LD (12FFh), A -> WZ = 4200h (A<<8 | ((nn+1)&FF))
                  #x01 #xFF #x12            ; LD BC, 12FFh
                  #x02                      ; LD (BC), A -> WZ = 4200h
                  #x0A                      ; LD A, (BC) -> WZ = 1300h
                  #x21 #xFF #x28            ; LD HL, 28FFh
                  #x09                      ; ADD HL, BC -> WZ = 2900h (HL_before + 1)
                  #xC2 #x34 #x28            ; JP NZ, 2834h (not taken when Z=1? set Z first!)
                  #x00))
  (z80-step cpu) (check "WZ LD A,(nn) wrap" (z80-wz cpu) #x2900)
  (z80-step cpu) (check "WZ LD (nn),A high=A" (z80-wz cpu) #x4200)
  (z80-step cpu) (z80-step cpu) (check "WZ LD (BC),A high=A" (z80-wz cpu) #x4200)
  (z80-step cpu) (check "WZ LD A,(BC) wrap" (z80-wz cpu) #x1300)
  (z80-step cpu) (z80-step cpu) (check "WZ ADD HL,BC" (z80-wz cpu) #x2900)
  ;; JP cc, nn and CALL cc, nn update WZ even when condition is NOT taken
  (z80-reset cpu)
  (load-bytes 0 '(#xAF                      ; XOR A (Z=1)
                  #xC2 #x34 #x28            ; JP NZ, 2834h (not taken)
                  #xC4 #x78 #x56            ; CALL NZ, 5678h (not taken)
                  #x20 #x05                 ; JR NZ, +5 (not taken -> WZ unchanged!)
                  #xC0))                    ; RET NZ (not taken -> WZ unchanged!)
  (z80-run cpu 2) (check "WZ JP cc not taken" (z80-wz cpu) #x2834)
  (z80-step cpu)  (check "WZ CALL cc not taken" (z80-wz cpu) #x5678)
  (z80-step cpu)  (check "WZ JR cc not taken unchanged" (z80-wz cpu) #x5678)
  (z80-step cpu)  (check "WZ RET cc not taken unchanged" (z80-wz cpu) #x5678)
  ;; EX (SP), HL, RST, IN A,(n), OUT (n),A, RLD
  (z80-reset cpu)
  (setf (z80-sp cpu) #x2100)
  (mem-write 8 #x2100 #xCD) (mem-write 8 #x2101 #xAB)
  (load-bytes 0 '(#xE3                      ; EX (SP), HL -> WZ = ABCDh
                  #x3E #x28                 ; LD A, 28h
                  #xD3 #xFF                 ; OUT (FFh), A -> WZ = 2800h (no carry to high byte)
                  #xDB #xFF                 ; IN A, (FFh) -> WZ = 2900h (16-bit inc of 28FFh)
                  #x21 #x00 #x30            ; LD HL, 3000h
                  #xED #x6F                 ; RLD -> WZ = 3001h
                  #xD7))                    ; RST 10h -> WZ = 0010h
  (z80-step cpu) (check "WZ EX (SP),HL" (z80-wz cpu) #xABCD)
  (z80-run cpu 2) (check "WZ OUT (n),A wrap" (z80-wz cpu) #x2800)
  (z80-step cpu) (check "WZ IN A,(n) wrap" (z80-wz cpu) #x2900)
  (z80-run cpu 2) (check "WZ RLD" (z80-wz cpu) #x3001)
  (z80-step cpu) (check "WZ RST 10h" (z80-wz cpu) #x0010)

  ;; 9. BIT n,(HL) uses WZ high byte for F bits 5/3; BIT n,(IX+d) uses EA high byte
  (z80-reset cpu)
  (mem-write 8 #x3000 #x00)
  (load-bytes 0 '(#x21 #x00 #x30            ; LD HL, 3000h ((HL) = 00h)
                  #x3A #x00 #x28            ; LD A, (2800h) -> WZ = 2801h (high = 28h)
                  #xCB #x46                 ; BIT 0, (HL) -> X/Y from WZ>>8 = 28h
                  #x3A #x00 #x08            ; LD A, (0800h) -> WZ = 0801h (high = 08h)
                  #xCB #x46                 ; BIT 0, (HL) -> X/Y from WZ>>8 = 08h
                  #xDD #x21 #xFE #x27       ; LD IX, 27FEh
                  #xDD #xCB #x02 #x46))     ; BIT 0, (IX+2) -> EA=2800h, WZ=2800h, X/Y=28h
  (z80-run cpu 3)
  (check "BIT 0,(HL) XY from WZ=2801" (logand (z80-f cpu) #x28) #x28)
  (z80-run cpu 2)
  (check "BIT 0,(HL) XY from WZ=0801" (logand (z80-f cpu) #x28) #x08)
  (z80-run cpu 2)
  (check "BIT 0,(IX+2) sets WZ=EA" (z80-wz cpu) #x2800)
  (check "BIT 0,(IX+2) XY from EA" (logand (z80-f cpu) #x28) #x28)

  ;; 10. SCF/CCF Q flag latch: (A | (F & ~Q)) & 0x28
  (z80-reset cpu)
  (load-bytes 0 '(#x3E #x00                 ; LD A, 0
                  #xFE #x28                 ; CP 28h -> F has XY=28h, Q=F
                  #x37                      ; SCF (Q!=0 -> XY = A & 28h = 0)
                  #xFE #x28                 ; CP 28h -> F has XY=28h, Q=F
                  #x00                      ; NOP -> Q = 0
                  #x37                      ; SCF (Q=0 -> XY = (A|F)&28h = 28h)
                  #xFE #x28                 ; CP 28h -> F has XY=28h, Q=F
                  #x3F                      ; CCF (Q!=0 -> XY = 0)
                  #xFE #x28                 ; CP 28h -> F has XY=28h, Q=F
                  #x00                      ; NOP -> Q = 0
                  #x3F))                    ; CCF (Q=0 -> XY = 28h)
  (z80-run cpu 3) (check "SCF Q!=0 clears XY" (logand (z80-f cpu) #x28) #x00)
  (z80-run cpu 3) (check "SCF Q=0 keeps F XY" (logand (z80-f cpu) #x28) #x28)
  (z80-run cpu 2) (check "CCF Q!=0 clears XY" (logand (z80-f cpu) #x28) #x00)
  (z80-run cpu 3) (check "CCF Q=0 keeps F XY" (logand (z80-f cpu) #x28) #x28)
  ;; POP AF does not latch Q
  (z80-reset cpu)
  (setf (z80-sp cpu) #x2200)
  (mem-write 8 #x2200 #x28) (mem-write 8 #x2201 #x00) ; AF = 0028h
  (load-bytes 0 '(#xF1 #x37))               ; POP AF; SCF -> Q=0 so XY=28h
  (z80-run cpu 2)
  (check "POP AF leaves Q=0 for SCF" (logand (z80-f cpu) #x28) #x28)

  ;; 11. Block instruction undocumented flags and WZ (LDI/LDIR, CPI/CPD/CPIR, INI/INIR, OUTI)
  (z80-reset cpu)
  (mem-write 8 #x2000 #x05)
  (setf (z80-wz cpu) #x1234)
  (load-bytes 0 '(#x3E #x05                 ; LD A, 05h
                  #x21 #x00 #x20            ; LD HL, 2000h
                  #x11 #x10 #x20            ; LD DE, 2010h
                  #x01 #x02 #x00            ; LD BC, 2
                  #xED #xA0))               ; LDI: n = 5+5 = 0Ah -> X=1 (bit3), Y=1 (bit1) -> 28h
  (z80-run cpu 5)
  (check "LDI XY from A+v" (logand (z80-f cpu) #x28) #x28)
  (check "LDI WZ unchanged" (z80-wz cpu) #x1234)
  ;; LDIR repeating step sets WZ = PC+1 and XY = PC>>8
  (z80-reset cpu)
  (mem-write 8 #x2000 #x00) (mem-write 8 #x2001 #x00)
  (load-bytes #x2800 '(#xED #xB0))          ; LDIR at 2800h
  (setf (z80-pc cpu) #x2800 (z80-h cpu) #x20 (z80-l cpu) 0
        (z80-d cpu) #x20 (z80-e cpu) #x10 (z80-b cpu) 0 (z80-c cpu) 2 (z80-a cpu) 0)
  (z80-step cpu)                            ; iteration 1 (repeats)
  (check "LDIR repeat WZ=PC+1" (z80-wz cpu) #x2801)
  (check "LDIR repeat XY=PC>>8" (logand (z80-f cpu) #x28) #x28)
  ;; CPI / CPD / CPIR WZ and XY
  (z80-reset cpu)
  (mem-write 8 #x2000 #x15) (mem-write 8 #x2001 #x20)
  (setf (z80-wz cpu) #x4000)
  (load-bytes #x2800 '(#xED #xA1            ; CPI: A=20h, (HL)=15h -> res=0Bh, H=1, n=0Ah -> XY=28h, WZ=4001h
                       #xED #xA9            ; CPD -> WZ=4000h
                       #xED #xB1))          ; CPIR at 2804h: iter1 mismatch -> WZ=2805h; iter2 match -> WZ=2806h
  (setf (z80-pc cpu) #x2800 (z80-a cpu) #x20 (z80-h cpu) #x20 (z80-l cpu) 0
        (z80-b cpu) 0 (z80-c cpu) 4)
  (z80-step cpu)
  (check "CPI XY from res-H" (logand (z80-f cpu) #x28) #x28)
  (check "CPI WZ+1" (z80-wz cpu) #x4001)
  (z80-step cpu)
  (check "CPD WZ-1" (z80-wz cpu) #x4000)
  (z80-step cpu)                            ; CPIR iter 1 (mismatch -> repeats)
  (check "CPIR repeat WZ=PC+1" (z80-wz cpu) #x2805)
  (z80-step cpu)                            ; CPIR iter 2 (match -> stops, WZ+1)
  (check "CPIR match WZ+1" (z80-wz cpu) #x2806)
  ;; INI / OUTI / INIR undocumented flags & WZ
  (z80-reset cpu)
  (mem-write 8 #x20F0 #x20)
  (load-bytes #x2800 '(#xED #xA2            ; INI (io returns FFh)
                       #xED #xA3            ; OUTI
                       #xED #xB2))          ; INIR at 2804h
  (setf (z80-pc cpu) #x2800 (z80-b cpu) #x05 (z80-c cpu) #x10
        (z80-h cpu) #x20 (z80-l cpu) #xF0)
  (z80-step cpu)                            ; INI: BC_before=0510 -> WZ=0511; k=FF+11=110 -> H=1,C=1,N=1,PV=0
  (check "INI WZ=BC_before+1" (z80-wz cpu) #x0511)
  (check "INI flags C/H/N/PV" (logand (z80-f cpu) #x17) #x13)
  (setf (z80-b cpu) #x05 (z80-c cpu) #x10 (z80-h cpu) #x20 (z80-l cpu) #xF0)
  (mem-write 8 #x20F0 #x20)
  (z80-step cpu)                            ; OUTI: BC_after=0410 -> WZ=0411; v=20, nhl=20F1 -> k=111 -> H=1,C=1,N=0,PV=1
  (check "OUTI WZ=BC_after+1" (z80-wz cpu) #x0411)
  (check "OUTI flags C/H/N/PV" (logand (z80-f cpu) #x17) #x15)
  (setf (z80-b cpu) #x11 (z80-c cpu) #x10 (z80-h cpu) #x20 (z80-l cpu) #x00)
  (z80-step cpu)                            ; INIR repeat: B_after=10h, k=110 (CF=1,NF=1), (B&0F)==0 -> HF=1, WZ=2805, XY=28
  (check "INIR repeat WZ=PC+1" (z80-wz cpu) #x2805)
  (check "INIR repeat XY=PC>>8" (logand (z80-f cpu) #x28) #x28)
  (check "INIR repeat HF=1" (logand (z80-f cpu) #x10) #x10))

(format t "z80_sem: ~D failures~%" *fails*)
(when (/= *fails* 0) (error "z80_sem: ~D failures" *fails*))
