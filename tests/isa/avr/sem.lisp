;;;; sem.lisp - AVR semantics tests across all 93 avrxmegau instructions (incl. FIPS 46-3 DES).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.avr)

(defun check (label got want)
  (unless (= got want)
    (error "FAIL ~A: got #x~X (~D), want #x~X (~D)" label got got want want)))

(defun run-one (cpu prog &key (pc #x100) (steps 1))
  (avr-load-program prog pc)
  (setf (avr-pc cpu) pc (avr-exc cpu) 0)
  (dotimes (i steps) (avr-step cpu)))

;;; ---- 1. Arithmetic, logic, shifts, flags and SBC chained-Z ----------------
(let ((cpu (make-avr)))
  ;; ADD: 0x7F + 0x01 = 0x80 -> H=1, S=0 (N=1 xor V=1), V=1, N=1, Z=0, C=0 -> SREG = #x2C
  (setf (aref (avr-r cpu) 1) #x7F (aref (avr-r cpu) 2) #x01 (avr-sreg cpu) 0)
  (run-one cpu '((add 1 2)))
  (check "add res" (aref (avr-r cpu) 1) #x80)
  (check "add sreg" (avr-sreg cpu) #x2C)

  ;; ADC: 0xFF + 0x00 + C=1 = 0x00 -> H=1, S=0, V=0, N=0, Z=1, C=1 -> SREG = #x23
  (setf (aref (avr-r cpu) 1) #xFF (aref (avr-r cpu) 2) #x00 (avr-sreg cpu) #x01)
  (run-one cpu '((adc 1 2)))
  (check "adc res" (aref (avr-r cpu) 1) #x00)
  (check "adc sreg" (avr-sreg cpu) #x23)

  ;; SUB: 0x05 - 0x08 = 0xFD -> H=1, S=1, V=0, N=1, Z=0, C=1 -> SREG = #x35
  (setf (aref (avr-r cpu) 3) #x05 (aref (avr-r cpu) 4) #x08 (avr-sreg cpu) 0)
  (run-one cpu '((sub 3 4)))
  (check "sub res" (aref (avr-r cpu) 3) #xFD)
  (check "sub sreg" (avr-sreg cpu) #x35)

  ;; SBC chained-Z: Z=1 and res=0 keeps Z=1; Z=0 and res=0 keeps Z=0
  (setf (aref (avr-r cpu) 3) #x10 (aref (avr-r cpu) 4) #x10 (avr-sreg cpu) #x02)
  (run-one cpu '((sbc 3 4)))
  (check "sbc z-keep-1" (bit-at (avr-sreg cpu) 1) 1)
  (setf (aref (avr-r cpu) 3) #x10 (aref (avr-r cpu) 4) #x10 (avr-sreg cpu) #x00)
  (run-one cpu '((sbc 3 4)))
  (check "sbc z-keep-0" (bit-at (avr-sreg cpu) 1) 0)

  ;; CP / CPC / CPI / SUBI / SBCI
  (setf (aref (avr-r cpu) 16) #x40 (aref (avr-r cpu) 17) #x40 (avr-sreg cpu) 0)
  (run-one cpu '((cp 16 17)))
  (check "cp z" (bit-at (avr-sreg cpu) 1) 1)
  (run-one cpu '((cpc 16 17)))
  (check "cpc z" (bit-at (avr-sreg cpu) 1) 1)
  (run-one cpu '((cpi 16 #x41)))
  (check "cpi c" (bit-at (avr-sreg cpu) 0) 1)
  (run-one cpu '((subi 16 #x10)))
  (check "subi res" (aref (avr-r cpu) 16) #x30)
  (setf (avr-sreg cpu) #x03) ; C=1, Z=1
  (run-one cpu '((sbci 16 #x2F)))
  (check "sbci res" (aref (avr-r cpu) 16) #x00)
  (check "sbci z-keep" (bit-at (avr-sreg cpu) 1) 1)

  ;; ADIW / SBIW
  (setf (aref (avr-r cpu) 24) #xFE (aref (avr-r cpu) 25) #xFF)
  (run-one cpu '((adiw 24 5)))
  (check "adiw lo" (aref (avr-r cpu) 24) #x03)
  (check "adiw hi" (aref (avr-r cpu) 25) #x00)
  (check "adiw c" (bit-at (avr-sreg cpu) 0) 1)
  (run-one cpu '((sbiw 24 5)))
  (check "sbiw lo" (aref (avr-r cpu) 24) #xFE)
  (check "sbiw hi" (aref (avr-r cpu) 25) #xFF)
  (check "sbiw c" (bit-at (avr-sreg cpu) 0) 1)

  ;; AND / ANDI / OR / ORI / EOR / COM / NEG / INC / DEC
  (setf (aref (avr-r cpu) 16) #xF0 (aref (avr-r cpu) 17) #x3C)
  (run-one cpu '((and 16 17)))
  (check "and" (aref (avr-r cpu) 16) #x30)
  (run-one cpu '((andi 16 #x0F)))
  (check "andi" (aref (avr-r cpu) 16) #x00)
  (check "andi z" (bit-at (avr-sreg cpu) 1) 1)
  (run-one cpu '((ori 16 #xA5)))
  (check "ori" (aref (avr-r cpu) 16) #xA5)
  (run-one cpu '((or 16 17)))
  (check "or" (aref (avr-r cpu) 16) #xBD)
  (run-one cpu '((eor 16 17)))
  (check "eor" (aref (avr-r cpu) 16) #x81)
  (run-one cpu '((com 16)))
  (check "com" (aref (avr-r cpu) 16) #x7E)
  (check "com c" (bit-at (avr-sreg cpu) 0) 1)
  (setf (aref (avr-r cpu) 16) #x80)
  (run-one cpu '((neg 16)))
  (check "neg 80" (aref (avr-r cpu) 16) #x80)
  (check "neg v" (bit-at (avr-sreg cpu) 3) 1)
  (setf (aref (avr-r cpu) 16) #x7F (avr-sreg cpu) 0)
  (run-one cpu '((inc 16)))
  (check "inc 7f" (aref (avr-r cpu) 16) #x80)
  (check "inc v" (bit-at (avr-sreg cpu) 3) 1)
  (check "inc c-unchanged" (bit-at (avr-sreg cpu) 0) 0)
  (run-one cpu '((dec 16)))
  (check "dec 80" (aref (avr-r cpu) 16) #x7F)
  (check "dec v" (bit-at (avr-sreg cpu) 3) 1)

  ;; LSR / ROR / ASR / SWAP
  (setf (aref (avr-r cpu) 18) #x85 (avr-sreg cpu) 0)
  (run-one cpu '((lsr 18)))
  (check "lsr" (aref (avr-r cpu) 18) #x42)
  (check "lsr c" (bit-at (avr-sreg cpu) 0) 1)
  (run-one cpu '((ror 18)))
  (check "ror" (aref (avr-r cpu) 18) #xA1)
  (check "ror c" (bit-at (avr-sreg cpu) 0) 0)
  (run-one cpu '((asr 18)))
  (check "asr" (aref (avr-r cpu) 18) #xD0)
  (check "asr c" (bit-at (avr-sreg cpu) 0) 1)
  (run-one cpu '((swap 18)))
  (check "swap" (aref (avr-r cpu) 18) #x0D)

  ;; MUL / MULS / MULSU / FMUL / FMULS / FMULSU
  (setf (aref (avr-r cpu) 16) #xFF (aref (avr-r cpu) 17) #x02)
  (run-one cpu '((mul 16 17)))
  (check "mul" (avr-pair-read cpu 0) #x01FE)
  (run-one cpu '((muls 16 17))) ; -1 * 2 = -2 = #xFFFE
  (check "muls" (avr-pair-read cpu 0) #xFFFE)
  (check "muls c" (bit-at (avr-sreg cpu) 0) 1)
  (setf (aref (avr-r cpu) 16) #xFE (aref (avr-r cpu) 17) #x03) ; -2 * 3 = -6 = #xFFFA
  (run-one cpu '((mulsu 16 17)))
  (check "mulsu" (avr-pair-read cpu 0) #xFFFA)
  (setf (aref (avr-r cpu) 16) #x80 (aref (avr-r cpu) 17) #x02) ; raw = #x0100, <<1 = #x0200
  (run-one cpu '((fmul 16 17)))
  (check "fmul" (avr-pair-read cpu 0) #x0200)
  (setf (aref (avr-r cpu) 16) #xC0 (aref (avr-r cpu) 17) #xC0) ; -64 * -64 = 4096, <<1 = 8192 = #x2000
  (run-one cpu '((fmuls 16 17)))
  (check "fmuls" (avr-pair-read cpu 0) #x2000)
  (setf (aref (avr-r cpu) 16) #xFE (aref (avr-r cpu) 17) #x04) ; -2 * 4 = -8, <<1 = -16 = #xFFF0, C=1
  (run-one cpu '((fmulsu 16 17)))
  (check "fmulsu" (avr-pair-read cpu 0) #xFFF0)
  (check "fmulsu c" (bit-at (avr-sreg cpu) 0) 1)

  ;; BSET / BCLR / BST / BLD / SBI / CBI
  (setf (avr-sreg cpu) 0)
  (run-one cpu '((bset 7) (bset 0) (bclr 0)) :steps 3)
  (check "bset/bclr" (avr-sreg cpu) #x80)
  (setf (aref (avr-r cpu) 5) #x10 (aref (avr-r cpu) 6) #x00)
  (run-one cpu '((bst 5 4) (bld 6 2)) :steps 2)
  (check "bst/bld" (aref (avr-r cpu) 6) #x04)
  (run-one cpu '((sbi #x12 5) (cbi #x12 5)) :steps 1)
  (check "sbi" (avr-io-read cpu #x12) #x20)
  (avr-step cpu)
  (check "cbi" (avr-io-read cpu #x12) #x00))

;;; ---- 2. Moves, memory, stack, flash LPM/ELPM/SPM and XMEGA RMW ------------
(let ((cpu (make-avr)))
  (setf (avr-sp cpu) #x08FF)
  (run-one cpu '((ldi 16 #xAB) (mov 4 16) (ldi 17 #xCD) (movw 6 16)
                 (out #x10 4) (in 5 #x10) (push 4) (pop 8))
           :steps 8)
  (check "mov" (aref (avr-r cpu) 4) #xAB)
  (check "movw lo" (aref (avr-r cpu) 6) #xAB)
  (check "movw hi" (aref (avr-r cpu) 7) #xCD)
  (check "in/out" (aref (avr-r cpu) 5) #xAB)
  (check "push/pop" (aref (avr-r cpu) 8) #xAB)
  (check "sp restored" (avr-sp cpu) #x08FF)

  ;; LDS / STS (2-word)
  (setf (aref (avr-r cpu) 19) #x5E)
  (run-one cpu '((sts #x0250 19) (lds 20 #x0250)) :steps 2)
  (check "lds/sts" (aref (avr-r cpu) 20) #x5E)

  ;; X / Y / Z indirect, post-inc, pre-dec, displacement
  (avr-pair-write cpu 26 #x0300) ; X
  (avr-pair-write cpu 28 #x0310) ; Y
  (avr-pair-write cpu 30 #x0320) ; Z
  (setf (aref (avr-r cpu) 2) #x11 (aref (avr-r cpu) 3) #x22 (aref (avr-r cpu) 4) #x33)
  (run-one cpu '((st-x 2) (ld-x 10) (st-x+ 3) (ld--x 11) (ld-x+ 12) (st--x 4)
                 (std 1 5 2) (ldd 13 1 5) (std 0 7 3) (ldd 14 0 7)
                 (st-y+ 2) (ld--y 15) (ld-y+ 16) (st--y 3)
                 (st-z+ 4) (ld--z 17) (ld-z+ 18) (st--z 2))
           :steps 18)
  (check "ld-x" (aref (avr-r cpu) 10) #x11)
  (check "st-x+/ld--x" (aref (avr-r cpu) 11) #x22)
  (check "ld-x+" (aref (avr-r cpu) 12) #x22)
  (check "st--x" (avr-data-read cpu #x0300) #x33)
  (check "ldd y+5" (aref (avr-r cpu) 13) #x11)
  (check "ldd z+7" (aref (avr-r cpu) 14) #x22)
  (check "y+/-/y" (aref (avr-r cpu) 15) #x11)
  (check "z+/-/z" (aref (avr-r cpu) 17) #x33)

  ;; LPM / LPM-Z / ELPM / ELPM-Z / SPM / SPM-Z+
  (avr-flash-write8 #x0400 #x77)
  (avr-flash-write8 #x0401 #x88)
  (avr-flash-write8 #x10400 #x99)
  (avr-flash-write8 #x10401 #xAA)
  (avr-pair-write cpu 30 #x0400)
  (run-one cpu '((lpm) (lpm-z 21 1) (lpm-z 22 0)) :steps 3)
  (check "lpm" (aref (avr-r cpu) 0) #x77)
  (check "lpm-z+" (aref (avr-r cpu) 21) #x77)
  (check "lpm-z" (aref (avr-r cpu) 22) #x88)
  (setf (avr-rampz cpu) 1)
  (avr-pair-write cpu 30 #x0400)
  (run-one cpu '((elpm) (elpm-z 23 1) (elpm-z 24 0)) :steps 3)
  (check "elpm" (aref (avr-r cpu) 0) #x99)
  (check "elpm-z+" (aref (avr-r cpu) 23) #x99)
  (check "elpm-z" (aref (avr-r cpu) 24) #xAA)
  (run-one cpu '((spm)))
  (check "spm exc" (avr-exc cpu) +exc-spm+)
  (avr-pair-write cpu 30 #x0400)
  (run-one cpu '((spm-z+)))
  (check "spm-z+ exc" (avr-exc cpu) +exc-spm+)
  (check "spm-z+ z" (avr-pair-read cpu 30) #x0402)

  ;; XMEGA atomic RMW: XCH, LAS, LAC, LAT
  (setf (avr-rampz cpu) 0)
  (avr-pair-write cpu 30 #x0350)
  (avr-data-write cpu #x0350 #x55)
  (setf (aref (avr-r cpu) 20) #xAA (aref (avr-r cpu) 21) #x0F
        (aref (avr-r cpu) 22) #xF0 (aref (avr-r cpu) 23) #xFF)
  (run-one cpu '((xch 20) (las 21) (lac 22) (lat 23)) :steps 4)
  (check "xch old" (aref (avr-r cpu) 20) #x55)
  (check "las old" (aref (avr-r cpu) 21) #xAA)
  (check "lac old" (aref (avr-r cpu) 22) #xAF)
  (check "lat old" (aref (avr-r cpu) 23) #x0F)
  (check "lat mem" (avr-data-read cpu #x0350) #xF0))

;;; ---- 3. Control flow, 22-bit CALL/RET/EIJMP/EICALL, skips over 2-word -----
(let ((cpu (make-avr)))
  (setf (avr-sp cpu) #x08FF)
  ;; RJMP / BRBS / BRBC / RCALL / RET / RETI
  (avr-load-program '((ldi 16 1) (cpi 16 1) (brbs 1 ok) (ldi 16 99)
                      ok (brbc 0 done) (ldi 16 88)
                      done (rcall sub) (rjmp fin)
                      sub (ldi 17 #x42) (reti)
                      fin (nop))
                    #x200)
  (setf (avr-pc cpu) #x200 (avr-exc cpu) 0)
  (avr-run cpu #x20A 50)
  (check "branch/rcall/reti r16" (aref (avr-r cpu) 16) 1)
  (check "branch/rcall/reti r17" (aref (avr-r cpu) 17) #x42)
  (check "reti sets I" (bit-at (avr-sreg cpu) 7) 1)
  (check "rcall/reti sp" (avr-sp cpu) #x08FF)

  ;; 22-bit CALL / JMP / IJMP / ICALL / EIJMP / EICALL / RET
  (avr-load-program '((ldi 18 #x77) (ret)) #x12345)
  (avr-load-program '((call #x12345) (jmp #x220)) #x210)
  (avr-load-program '((nop)) #x220)
  (setf (avr-pc cpu) #x210 (avr-exc cpu) 0)
  (avr-run cpu #x220 20)
  (check "22-bit call/ret/jmp" (aref (avr-r cpu) 18) #x77)

  (avr-load-program '((ldi 19 #x33) (ret)) #x0300)
  (avr-pair-write cpu 30 #x0300)
  (run-one cpu '((icall) (ijmp)) :pc #x230 :steps 2)
  (check "icall" (aref (avr-r cpu) 19) #x33)
  (avr-step cpu) ; ret
  (avr-pair-write cpu 30 #x0305)
  (avr-step cpu) ; ijmp
  (check "ijmp pc" (avr-pc cpu) #x0305)

  (avr-load-program '((ldi 20 #x66) (ret)) #x20400)
  (setf (avr-eind cpu) 2)
  (avr-pair-write cpu 30 #x0400)
  (run-one cpu '((eicall) (eijmp)) :pc #x240 :steps 3)
  (check "eicall" (aref (avr-r cpu) 20) #x66)
  (avr-pair-write cpu 30 #x0410)
  (avr-step cpu) ; eijmp
  (check "eijmp pc" (avr-pc cpu) #x20410)

  ;; Skips over BOTH 1-word and 2-word instructions (CPSE, SBRC, SBRS, SBIC, SBIS)
  (setf (aref (avr-r cpu) 2) #x05 (aref (avr-r cpu) 3) #x05)
  (avr-io-write cpu #x11 #x08)
  (let ((end (avr-load-program
              '((cpse 2 3) (jmp #x9999)     ; skip 2-word JMP!
                (sbrc 2 1) (jmp #x9999)     ; bit 1 is 0 -> skip 2-word JMP!
                (sbrs 2 2) (lds 25 #x0250)  ; bit 2 is 1 -> skip 2-word LDS!
                (sbic #x11 0) (ldi 25 #xEE) ; bit 0 is 0 -> skip 1-word LDI!
                (sbis #x11 3) (ldi 25 #xDD) ; bit 3 is 1 -> skip 1-word LDI!
                (ldi 25 #x55))
              #x260)))
    (setf (avr-pc cpu) #x260 (avr-exc cpu) 0)
    (avr-run cpu end 50)
    (check "skips r25" (aref (avr-r cpu) 25) #x55))

  ;; WDR, SLEEP, BREAK, illegal
  (run-one cpu '((wdr)))
  (check "wdr" (avr-wdr-count cpu) 1)
  (run-one cpu '((sleep)))
  (check "sleep exc" (avr-exc cpu) +exc-sleep+)
  (run-one cpu '((break)))
  (check "break exc" (avr-exc cpu) +exc-break+)
  (run-one cpu '(#x95B8))
  (check "illegal exc" (avr-exc cpu) +exc-illegal+))

;;; ---- 4. Genuine FIPS 46-3 DES test vector (encrypt + decrypt round-trip) --
(let ((cpu (make-avr)))
  ;; NIST standard DES vector: key = 133457799BBCDFF1, pt = 0123456789ABCDEF -> ct = 85E813540F0AB405
  (avr-des-write64 cpu 0 #x0123456789ABCDEF)
  (avr-des-write64 cpu 8 #x133457799BBCDFF1)
  (setf (avr-sreg cpu) 0) ; H = 0 -> encrypt
  (let ((end (avr-load-program (loop for k from 0 below 16 collect (list 'des k)) #x400)))
    (setf (avr-pc cpu) #x400 (avr-exc cpu) 0)
    (avr-run cpu end 32)
    (check "des encrypt" (avr-des-read64 cpu 0) #x85E813540F0AB405)
    ;; Now reload key, set H = 1 (decrypt), run DES 0..15 -> recover plaintext
    (avr-des-write64 cpu 8 #x133457799BBCDFF1)
    (setf (avr-sreg cpu) #x20 (avr-pc cpu) #x400 (avr-exc cpu) 0)
    (avr-run cpu end 32)
    (check "des decrypt" (avr-des-read64 cpu 0) #x0123456789ABCDEF)))

(format t "avr_sem OK~%")
