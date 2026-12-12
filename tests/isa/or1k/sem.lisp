;;;; sem.lisp - OpenRISC 1000 ORBIS32 semantics tests (ALU, flags, MAC, SPR, LL/SC, delay slot).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.or1k)

(defun check (label got want)
  (unless (= got want)
    (error "FAIL ~A: got #x~X (~D), want #x~X (~D)" label got got want want)))

(defun run-seq (cpu prog &key (org #x1000) (max 100))
  (let ((end (or1k-load-program prog org)))
    (or1k-reset-pc cpu org)
    (or1k-run cpu end max)))

;;; ---- 1. Arithmetic, CY/OV, range exception, r0 hardwired 0 ----------------
(let ((cpu (make-or1k)))
  (run-seq cpu '((l.addi 1 0 100) (l.addi 2 0 50)
                 (l.add 3 1 2) (l.sub 4 2 1)
                 (l.addi 0 0 999) ; r0 stays 0!
                 (l.movhi 5 #x7FFF) (l.ori 5 5 #xFFFF) ; #x7FFFFFFF
                 (l.addi 6 5 1)                         ; #x80000000 -> OV=1, CY=0
                 (l.addc 7 5 5)))                       ; #xFFFFFFFE -> CY=0, OV=1
  (check "add" (aref (or1k-r cpu) 3) 150)
  (check "sub" (aref (or1k-r cpu) 4) #xFFFFFFCE)
  (check "r0=0" (aref (or1k-r cpu) 0) 0)
  (check "add ov" (bit-at (or1k-sr cpu) 11) 1)

  ;; Carry chain with l.add + l.addc + l.addic
  (run-seq cpu '((l.addi 1 0 -1) (l.addi 2 0 1) (l.add 3 1 2)
                 (l.addic 4 0 10))) ; CY=1 -> 11
  (check "add cy" (aref (or1k-r cpu) 3) 0)
  (check "addic" (aref (or1k-r cpu) 4) 11)

  ;; Range exception when SR.OVE=1
  (setf (or1k-sr cpu) (logior (or1k-sr cpu) #x1000)) ; OVE=1
  (run-seq cpu '((l.movhi 1 #x7FFF) (l.ori 1 1 #xFFFF) (l.addi 2 1 1)))
  (check "range exc" (or1k-exc cpu) +exc-range+)
  (setf (or1k-sr cpu) #x8001)

  ;; Shifts, rotates, logic, bit-find, extensions, cmov
  (run-seq cpu '((l.movhi 1 #x8000) (l.ori 1 1 #x00F0)
                 (l.slli 2 1 4) (l.srli 3 1 4) (l.srai 4 1 4) (l.rori 5 1 4)
                 (l.addi 6 0 4) (l.sll 7 1 6) (l.srl 8 1 6) (l.sra 9 1 6) (l.ror 10 1 6)
                 (l.ff1 11 1) (l.fl1 12 1) (l.ff1 13 0) (l.fl1 14 0)
                 (l.ori 15 0 #xFF85)
                 (l.extbs 16 15) (l.extbz 17 15) (l.exths 18 15) (l.exthz 19 15)
                 (l.extws 20 15) (l.extwz 21 15)
                 (l.andi 22 15 #x00F0) (l.xori 23 22 -1)
                 (l.and 24 1 15) (l.or 25 22 6) (l.xor 26 25 25)
                 (l.sfeq 26 0) (l.cmov 27 1 15)
                 (l.sfne 26 0) (l.cmov 28 1 15)))
  (check "slli" (aref (or1k-r cpu) 2) #x00000F00)
  (check "srli" (aref (or1k-r cpu) 3) #x0800000F)
  (check "srai" (aref (or1k-r cpu) 4) #xF800000F)
  (check "rori" (aref (or1k-r cpu) 5) #x0800000F)
  (check "sll=slli" (aref (or1k-r cpu) 7) (aref (or1k-r cpu) 2))
  (check "sra=srai" (aref (or1k-r cpu) 9) (aref (or1k-r cpu) 4))
  (check "ff1" (aref (or1k-r cpu) 11) 5)
  (check "fl1" (aref (or1k-r cpu) 12) 32)
  (check "ff1 0" (aref (or1k-r cpu) 13) 0)
  (check "fl1 0" (aref (or1k-r cpu) 14) 0)
  (check "extbs" (aref (or1k-r cpu) 16) #xFFFFFF85)
  (check "extbz" (aref (or1k-r cpu) 17) #x00000085)
  (check "exths" (aref (or1k-r cpu) 18) #xFFFFFF85)
  (check "exthz" (aref (or1k-r cpu) 19) #x0000FF85)
  (check "cmov true" (aref (or1k-r cpu) 27) #x800000F0)
  (check "cmov false" (aref (or1k-r cpu) 28) #x0000FF85))

;;; ---- 2. Multiply, Divide, 64-bit MAC, Set-Flag ----------------------------
(let ((cpu (make-or1k)))
  (run-seq cpu '((l.addi 1 0 -7) (l.addi 2 0 6)
                 (l.mul 3 1 2) (l.muli 4 2 -3)
                 (l.movhi 5 #x8000) (l.addi 6 0 4) (l.mulu 7 5 6) ; overflow -> CY=1
                 (l.addi 8 0 -42) (l.div 9 8 2)
                 (l.addi 10 0 100) (l.divu 11 10 2)
                 ;; 64-bit muld / muldu / mac / maci / macu / msb / msbu / macrc
                 (l.muldu 5 6)        ; 0x80000000 * 4 = 0x2_00000000
                 (l.mfspr 12 0 #x2802) ; machi = 2
                 (l.macrc 13)          ; maclo = 0, clears MAC
                 (l.maci 2 10)         ; MAC = 60
                 (l.mac 2 6)           ; MAC = 60 + 24 = 84
                 (l.msb 2 6)           ; MAC = 84 - 24 = 60
                 (l.macu 6 6)          ; MAC = 60 + 16 = 76
                 (l.msbu 6 2)          ; MAC = 76 - 24 = 52
                 (l.macrc 14)))        ; r14 = 52
  (check "mul" (aref (or1k-r cpu) 3) (wrap 32 -42))
  (check "muli" (aref (or1k-r cpu) 4) (wrap 32 -18))
  (check "div" (aref (or1k-r cpu) 9) (wrap 32 -7))
  (check "divu" (aref (or1k-r cpu) 11) 16)
  (check "muldu hi" (aref (or1k-r cpu) 12) 2)
  (check "macrc" (aref (or1k-r cpu) 14) 52))

;;; ---- 3. Big-endian loads/stores, LL/SC (l.lwa/l.swa), ADRP, SPR -----------
(let ((cpu (make-or1k)))
  (run-seq cpu '((l.ori 1 0 #x4000)
                 (l.movhi 2 #x1234) (l.ori 2 2 #x5678)
                 (l.sw 0 1 2) (l.lwz 3 0 1) (l.lws 4 0 1)
                 (l.lbz 5 0 1) (l.lbz 6 3 1) (l.lhz 7 2 1)
                 (l.ori 8 0 #x00FE) (l.sb 8 1 8) (l.lbs 9 8 1)
                 (l.ori 10 0 #x8001) (l.sh 10 1 10) (l.lhs 11 10 1)
                 ;; LL/SC success then failure (reservation cleared)
                 (l.lwa 12 0 1) (l.ori 13 0 #x00AA) (l.swa 0 1 13)
                 (l.cmov 14 13 0)      ; SR.F=1 -> #xAA
                 (l.swa 0 1 2)         ; second SC fails -> SR.F=0
                 (l.cmov 15 13 0)      ; 0
                 (l.lwz 16 0 1)        ; still #xAA
                 ;; ADRP & SPR
                 (l.adrp 17 2)         ; (#x1000 & ~#x1FFF) + 2*8192 = #x4000
                 (l.mtspr 0 13 #x0030) ; EEAR = #xAA
                 (l.mfspr 18 0 #x0030)))
  (check "lwz" (aref (or1k-r cpu) 3) #x12345678)
  (check "be byte0" (aref (or1k-r cpu) 5) #x12)
  (check "be byte3" (aref (or1k-r cpu) 6) #x78)
  (check "be half" (aref (or1k-r cpu) 7) #x5678)
  (check "lbs" (aref (or1k-r cpu) 9) #xFFFFFFFE)
  (check "lhs" (aref (or1k-r cpu) 11) #xFFFF8001)
  (check "lwa/swa ok" (aref (or1k-r cpu) 14) #xAA)
  (check "swa fail" (aref (or1k-r cpu) 15) 0)
  (check "swa mem" (aref (or1k-r cpu) 16) #xAA)
  (check "adrp" (aref (or1k-r cpu) 17) #x4000)
  (check "mtspr/mfspr" (aref (or1k-r cpu) 18) #xAA))

;;; ---- 4. Delay slots, JAL/JR, BF/BNF, SYS/TRAP/RFE/SYNC/CUST ---------------
(let ((cpu (make-or1k)))
  (let ((end (or1k-load-program
              '((l.jal sub)
                (l.addi 3 0 10)        ; delay slot runs BEFORE sub!
                (l.j done)
                (l.addi 4 3 1)         ; delay slot of l.j: r4 = r3 + 1
                sub
                (l.addi 3 3 5)         ; r3 = 10 + 5 = 15
                (l.jr 9)
                (l.addi 3 3 2)         ; delay slot of l.jr: r3 = 17
                done
                (l.msync) (l.psync) (l.csync) (l.nop))
              #x2000)))
    (or1k-reset-pc cpu #x2000)
    (or1k-run cpu end 50)
    (check "delay slot r3" (aref (or1k-r cpu) 3) 17)
    (check "delay slot r4" (aref (or1k-r cpu) 4) 18))

  ;; l.sys -> epcr/esr saved -> l.rfe returns
  (or1k-load-program '((l.sys 7) (l.addi 5 0 42) (l.nop)) #x3000)
  (or1k-reset-pc cpu #x3000)
  (or1k-step cpu)
  (check "sys exc" (or1k-exc cpu) +exc-sys+)
  (check "sys imm" (or1k-trap-imm cpu) 7)
  (check "sys epcr" (or1k-epcr cpu) #x3004)
  (or1k-load-program '((l.rfe)) #x3100)
  (or1k-reset-pc cpu #x3100)
  (or1k-step cpu) ; l.rfe jumps to #x3004
  (check "rfe pc" (or1k-pc cpu) #x3004)
  (or1k-step cpu) ; executes l.addi 5 0 42
  (check "after rfe" (aref (or1k-r cpu) 5) 42)

  ;; l.trap, l.cust1, illegal
  (or1k-load-program '((l.trap 9)) #x3200)
  (or1k-reset-pc cpu #x3200)
  (or1k-step cpu)
  (check "trap exc" (or1k-exc cpu) +exc-trap+)
  (or1k-load-program '((l.cust1)) #x3210)
  (or1k-reset-pc cpu #x3210)
  (or1k-step cpu)
  (check "cust exc" (or1k-exc cpu) +exc-cust+)
  (or1k-load-program '(#xFFFFFFFF) #x3220)
  (or1k-reset-pc cpu #x3220)
  (or1k-step cpu)
  (check "illegal exc" (or1k-exc cpu) +exc-illegal+))

(format t "or1k_sem OK~%")
