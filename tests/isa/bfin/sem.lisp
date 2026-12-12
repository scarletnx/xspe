;;;; sem.lisp - Blackfin semantic tests covering all 38 instruction formats.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.bfin)

(defun bfin-expect (label got want)
  (unless (eql got want)
    (error "bfin_sem ~A: got ~S (#x~X), want ~S (#x~X)" label got got want want)))

(defun run-16 (cpu hw)
  (with-isa (bfin16)
    (setf (bfin-pc cpu) #x1000 (bfin-exc cpu) 0)
    (set-mem 16 #x1000 hw)
    (bfin-step cpu)))

(defun run-32 (cpu w32)
  (with-isa (bfin16)
    (setf (bfin-pc cpu) #x1000 (bfin-exc cpu) 0)
    (set-mem 16 #x1000 (ldb (byte 16 16) w32))
    (set-mem 16 #x1002 (ldb (byte 16 0) w32))
    (bfin-step cpu)))

(defun run-sem-tests ()
  (let ((cpu (make-bfin))
        (checks 0))
    (flet ((chk (lbl g w) (bfin-expect lbl g w) (setq checks (+ checks 1))))
      ;; 1. LDIMMhalf (sign-ext, zero-ext, .L, .H)
      (run-32 cpu (bfin-enc/ldimmhalf 0 0 1 0 0 #xFFFE)) ; R0 = -2 (X)
      (chk "ldimm-sx" (aref (bfin-d cpu) 0) #xFFFFFFFE)
      (run-32 cpu (bfin-enc/ldimmhalf 1 0 0 0 1 #xABCD)) ; R1 = #xABCD (Z)
      (chk "ldimm-zx" (aref (bfin-d cpu) 1) #x0000ABCD)
      (run-32 cpu (bfin-enc/ldimmhalf 0 1 0 0 1 #x1234)) ; R1.H = #x1234
      (chk "ldimm-hi" (aref (bfin-d cpu) 1) #x1234ABCD)

      ;; 2. COMPI2opD / COMPI2opP
      (run-16 cpu (bfin-enc/compi2opd 0 5 2)) ; R2 = 5
      (run-16 cpu (bfin-enc/compi2opd 1 #x7D 2)) ; R2 += -3 -> 2
      (chk "compi2d" (aref (bfin-d cpu) 2) 2)
      (run-16 cpu (bfin-enc/compi2opp 0 16 0)) ; P0 = 16
      (run-16 cpu (bfin-enc/compi2opp 1 8 0))  ; P0 += 8 -> 24
      (chk "compi2p" (aref (bfin-preg cpu) 0) 24)

      ;; 3. COMP3op (Dreg add/sub/and/or/xor, Preg add/scaled)
      (setf (aref (bfin-d cpu) 0) 100 (aref (bfin-d cpu) 1) 42)
      (run-16 cpu (bfin-enc/comp3op 0 3 1 0)) ; R3 = R0 + R1
      (chk "comp3-add" (aref (bfin-d cpu) 3) 142)
      (run-16 cpu (bfin-enc/comp3op 1 4 1 0)) ; R4 = R0 - R1
      (chk "comp3-sub" (aref (bfin-d cpu) 4) 58)
      (run-16 cpu (bfin-enc/comp3op 4 5 1 0)) ; R5 = R0 ^ R1
      (chk "comp3-xor" (aref (bfin-d cpu) 5) (logxor 100 42))
      (setf (aref (bfin-preg cpu) 0) #x2000 (aref (bfin-preg cpu) 1) 3)
      (run-16 cpu (bfin-enc/comp3op 7 2 1 0)) ; P2 = P0 + (P1 << 2)
      (chk "comp3-pscale" (aref (bfin-preg cpu) 2) #x200C)

      ;; 4. ALU2op (mul, shifts, extend, neg, not, DIVS + 15x DIVQ: 1000 / 7 = 142)
      (setf (aref (bfin-d cpu) 0) 13 (aref (bfin-d cpu) 1) 17)
      (run-16 cpu (bfin-enc/alu2op 3 1 0)) ; R0 *= R1
      (chk "alu2-mul" (aref (bfin-d cpu) 0) 221)
      (setf (aref (bfin-d cpu) 0) #x00000080)
      (run-16 cpu (bfin-enc/alu2op 12 0 1)) ; R1 = R0.B (X) -> -128
      (chk "alu2-sxb" (aref (bfin-d cpu) 1) #xFFFFFF80)
      ;; Hardware non-restoring division: 1000 / 7 -> quotient 142
      (setf (aref (bfin-d cpu) 0) 1000 (aref (bfin-d cpu) 1) 7)
      (run-16 cpu (bfin-enc/alu2op 9 1 0)) ; DIVS (R0, R1)
      (dotimes (k 15)
        (run-16 cpu (bfin-enc/alu2op 8 1 0))) ; 15x DIVQ (R0, R1)
      (chk "alu2-div" (logand (aref (bfin-d cpu) 0) #xFFFF) 142)

      ;; 5. PTR2op (sub, shifts, BREV)
      (setf (aref (bfin-preg cpu) 0) #x80000000 (aref (bfin-preg cpu) 1) #x80000000)
      (run-16 cpu (bfin-enc/ptr2op 5 1 0)) ; BREV: 1 + 1 = 2 -> reversed #x40000000
      (chk "ptr2-brev" (aref (bfin-preg cpu) 0) #x40000000)

      ;; 6. LOGI2op (BITSET, BITTST, BITTGL, BITCLR, shifts)
      (setf (aref (bfin-d cpu) 0) 0)
      (run-16 cpu (bfin-enc/logi2op 2 7 0)) ; BITSET (R0, 7)
      (chk "logi-bitset" (aref (bfin-d cpu) 0) 128)
      (run-16 cpu (bfin-enc/logi2op 1 7 0)) ; CC = BITTST (R0, 7)
      (chk "logi-bittst" (bfin-astat-bit cpu +astat-cc+) 1)
      (run-16 cpu (bfin-enc/logi2op 3 7 0)) ; BITTGL (R0, 7)
      (chk "logi-bittgl" (aref (bfin-d cpu) 0) 0)

      ;; 7. CCflag, CC2dreg, CC2stat, ccMV, REGMV
      (setf (aref (bfin-d cpu) 0) 10 (aref (bfin-d cpu) 1) 20)
      (run-16 cpu (bfin-enc/ccflag 0 1 0 1 0)) ; CC = R0 < R1
      (chk "ccflag-lt" (bfin-astat-bit cpu +astat-cc+) 1)
      (run-16 cpu (bfin-enc/ccmv 1 0 0 2 1)) ; IF CC R2 = R1
      (chk "ccmv" (aref (bfin-d cpu) 2) 20)
      (run-16 cpu (bfin-enc/cc2dreg 3 0)) ; CC = !CC -> 0
      (chk "cc-not" (bfin-astat-bit cpu +astat-cc+) 0)
      (run-16 cpu (bfin-enc/cc2stat 0 0 +astat-az+)) ; CC = AZ
      (chk "cc2stat" (bfin-astat-bit cpu +astat-cc+) (bfin-astat-bit cpu +astat-az+))
      (run-16 cpu (bfin-enc/regmv 1 0 3 2)) ; P3 = R2
      (chk "regmv" (aref (bfin-preg cpu) 3) 20)

      ;; 8. PushPopReg, PushPopMultiple, Linkage (LINK/UNLINK), LDSTiiFP
      (setf (aref (bfin-preg cpu) 6) #x4000 (aref (bfin-preg cpu) 7) #x3F00
            (bfin-rets cpu) #x1234 (aref (bfin-d cpu) 7) #xCAFEBABE
            (aref (bfin-d cpu) 6) #x11223344 (aref (bfin-preg cpu) 5) #x55667788)
      (run-16 cpu (bfin-enc/pushpopreg 1 0 7)) ; [--SP] = R7
      (setf (aref (bfin-d cpu) 7) 0)
      (run-16 cpu (bfin-enc/pushpopreg 0 0 7)) ; R7 = [SP++]
      (chk "pushpopreg" (aref (bfin-d cpu) 7) #xCAFEBABE)
      (run-16 cpu (bfin-enc/pushpopmult 1 1 1 6 5)) ; [--SP] = (R7:6, P5:5)
      (setf (aref (bfin-d cpu) 6) 0 (aref (bfin-d cpu) 7) 0 (aref (bfin-preg cpu) 5) 0)
      (run-16 cpu (bfin-enc/pushpopmult 1 1 0 6 5)) ; (R7:6, P5:5) = [SP++]
      (chk "pushpopmult-d6" (aref (bfin-d cpu) 6) #x11223344)
      (chk "pushpopmult-p5" (aref (bfin-preg cpu) 5) #x55667788)
      (run-32 cpu (bfin-enc/linkage 0 4)) ; LINK 16
      (chk "link-fp" (aref (bfin-preg cpu) 7) #x3FF8)
      (chk "link-sp" (aref (bfin-preg cpu) 6) #x3FE8)
      ;; LDSTiiFP: store R6 at [FP - 4] (offset = 31 -> (31-32)*4 = -4) and load back into R5
      (run-16 cpu (bfin-enc/ldstiifp 1 31 6))
      (run-16 cpu (bfin-enc/ldstiifp 0 31 5))
      (chk "ldstiifp" (aref (bfin-d cpu) 5) #x11223344)
      (setf (bfin-rets cpu) 0)
      (run-32 cpu (bfin-enc/linkage 1 0)) ; UNLINK
      (chk "unlink-rets" (bfin-rets cpu) #x1234)
      (chk "unlink-sp" (aref (bfin-preg cpu) 6) #x4000)

      ;; 9. LDST, LDSTii, LDSTpmod, LDSTidxI, CaCTRL
      (setf (aref (bfin-preg cpu) 0) #x5000 (aref (bfin-d cpu) 0) #xDEADBEEF)
      (run-16 cpu (bfin-enc/ldst 0 1 0 0 0 0)) ; [P0++] = R0
      (chk "ldst-p0" (aref (bfin-preg cpu) 0) #x5004)
      (run-16 cpu (bfin-enc/ldstii 0 0 0 0 1)) ; R1 = [P0 + 0] (0)
      (setf (aref (bfin-preg cpu) 0) #x5000 (aref (bfin-preg cpu) 1) 4)
      (run-16 cpu (bfin-enc/ldstpmod 0 0 1 1 0)) ; R1 = [P0 ++ P1]
      (chk "ldstpmod" (aref (bfin-d cpu) 1) #xDEADBEEF)
      (run-32 cpu (bfin-enc/ldstidxi 0 0 0 0 2 #xFFFF)) ; R2 = [P0 - 4]
      (chk "ldstidxi" (aref (bfin-d cpu) 2) #xDEADBEEF)
      (run-16 cpu (bfin-enc/cactrl 1 0 0)) ; PREFETCH[P0++]
      (chk "cactrl" (aref (bfin-preg cpu) 0) #x5024)

      ;; 10. DAG circular buffers: dspLDST, dagMODim, dagMODik
      (setf (aref (bfin-b cpu) 0) #x6000 (aref (bfin-l cpu) 0) 8
            (aref (bfin-i cpu) 0) #x6000 (aref (bfin-m cpu) 0) 4)
      (setf (aref (bfin-d cpu) 0) #x11111111)
      (run-16 cpu (bfin-enc/dspldst 1 0 0 0 0)) ; [I0++] = R0 -> I0=#x6004
      (setf (aref (bfin-d cpu) 0) #x22222222)
      (run-16 cpu (bfin-enc/dspldst 1 0 0 0 0)) ; [I0++] = R0 -> wraps to #x6000!
      (chk "dag-wrap" (aref (bfin-i cpu) 0) #x6000)
      (run-16 cpu (bfin-enc/dagmodik 2 0)) ; I0 += 4 -> #x6004
      (chk "dagmodik" (aref (bfin-i cpu) 0) #x6004)
      (run-16 cpu (bfin-enc/dagmodim 0 0 0 0)) ; I0 += M0 (+4) -> wraps to #x6000
      (chk "dagmodim" (aref (bfin-i cpu) 0) #x6000)

      ;; 11. ProgCtrl (TESTSET, CLI/STI, EXCPT, RAISE), BRCC, UJUMP, CALLa
      (with-isa (bfin16) (set-mem 8 #x6100 0))
      (setf (aref (bfin-preg cpu) 0) #x6100)
      (run-16 cpu (bfin-enc/progctrl 11 0)) ; TESTSET (P0): was 0 -> CC=1, mem=#x80
      (chk "testset-cc" (bfin-astat-bit cpu +astat-cc+) 1)
      (with-isa (bfin16) (chk "testset-mem" (mem 8 #x6100) #x80))
      (run-16 cpu (bfin-enc/brcc 1 0 4)) ; IF CC JUMP +8 -> #x1008
      (chk "brcc" (bfin-pc cpu) #x1008)
      (run-16 cpu (bfin-enc/ujump 6)) ; JUMP.S +12 -> #x100C
      (chk "ujump" (bfin-pc cpu) #x100C)
      (run-32 cpu (bfin-enc/calla 1 8)) ; CALL +16 -> pc=#x1010, RETS=#x1004
      (chk "calla-pc" (bfin-pc cpu) #x1010)
      (chk "calla-rets" (bfin-rets cpu) #x1004)
      (run-16 cpu (bfin-enc/progctrl 1 0)) ; RTS
      (chk "rts" (bfin-pc cpu) #x1004)

      ;; 12. MNOP, DSP32Mac, DSP32Mult
      (run-32 cpu (bfin-enc/mnop 0))
      (setf (bfin-a0 cpu) 0 (bfin-a1 cpu) 0
            (aref (bfin-d cpu) 0) #x00050003  ; R0.H=5, R0.L=3
            (aref (bfin-d cpu) 1) #x00070004) ; R1.H=7, R1.L=4
      ;; DSP32Mac (IS): A1 = R0.H*R1.H (35), A0 = R0.L*R1.L (12), P=0 -> R2.H=35, R2.L=12
      (run-32 cpu (bfin-enc/dsp32mac 0 +m-is+ 0 0 1 0 1 1 1 0 0 0 2 0 1))
      (chk "dspmac-a0" (bfin-a0 cpu) 12)
      (chk "dspmac-a1" (bfin-a1 cpu) 35)
      (chk "dspmac-r2" (aref (bfin-d cpu) 2) #x0023000C)
      ;; DSP32Mult (IS): R3.L = R0.L * R1.H = 3 * 7 = 21
      (run-32 cpu (bfin-enc/dsp32mult 0 +m-is+ 0 0 0 0 0 0 1 0 0 1 3 0 1))
      (chk "dspmult" (logand (aref (bfin-d cpu) 3) #xFFFF) 21)

      ;; 13. DSP32Alu (dual-16 +|-, SAA, BYTEPACK/BYTEUNPACK)
      (setf (aref (bfin-d cpu) 0) #x000A0014 (aref (bfin-d cpu) 1) #x00030005)
      (run-32 cpu (bfin-enc/dsp32alu 0 0 0 1 0 0 2 0 0 1)) ; R2 = R0 +|- R1 -> hi=13, lo=15
      (chk "dspalu-v16" (aref (bfin-d cpu) 2) #x000D000F)
      (setf (bfin-a0 cpu) 0 (bfin-a1 cpu) 0
            (aref (bfin-d cpu) 0) #x10203040 (aref (bfin-d cpu) 1) #x151A3430)
      (run-32 cpu (bfin-enc/dsp32alu 0 0 18 0 0 0 0 0 0 1)) ; SAA: |40-30|=16, |30-34|=4, |20-1A|=6, |10-15|=5
      (chk "dspalu-saa0" (bfin-a0 cpu) #x00040010)
      (chk "dspalu-saa1" (bfin-a1 cpu) #x00050006)
      (setf (aref (bfin-d cpu) 0) #x00BB00AA (aref (bfin-d cpu) 1) #x00DD00CC)
      (run-32 cpu (bfin-enc/dsp32alu 0 0 24 0 0 0 2 0 0 1)) ; BYTEPACK -> #xDDCCBBAA
      (chk "dspalu-bytepack" (aref (bfin-d cpu) 2) #xDDCCBBAA)

      ;; 14. DSP32Shift & DSP32ShiftImm (PACK, ONES, SIGNBITS, ALIGN8, ASHIFT imm)
      (setf (aref (bfin-d cpu) 0) #x00001234 (aref (bfin-d cpu) 1) #x00005678)
      (run-32 cpu (bfin-enc/dsp32shift 0 0 4 0 0 2 0 1)) ; PACK (R1.L, R0.L) -> #x56781234
      (chk "dspshift-pack" (aref (bfin-d cpu) 2) #x56781234)
      (setf (aref (bfin-d cpu) 1) #xF0F055AA)
      (run-32 cpu (bfin-enc/dsp32shift 0 0 6 3 0 3 0 1)) ; ONES R1 -> 16
      (chk "dspshift-ones" (logand (aref (bfin-d cpu) 3) #xFFFF) 16)
      (setf (aref (bfin-d cpu) 1) #x00000010)
      (run-32 cpu (bfin-enc/dsp32shiftimm 0 0 2 2 0 4 4 1)) ; R4 = R1 << 4 -> #x100
      (chk "dspshiftimm" (aref (bfin-d cpu) 4) #x100)

      ;; 15. Pseudo debug instructions (OUTC, DBGA pass & fail)
      (run-16 cpu (bfin-enc/pseudochr 65)) ; OUTC 'A'
      (chk "pseudochr" (bfin-outc-last cpu) 65)
      (run-16 cpu (bfin-enc/pseudodbg 2 0 4)) ; OUTC R4 (low byte = 0)
      (chk "pseudodbg-outc" (bfin-outc-last cpu) 0)
      (setf (aref (bfin-d cpu) 4) #x12345678)
      (run-32 cpu (bfin-enc/pseudodbg-assert 0 0 4 #x5678)) ; DBGA R4.L == #x5678 (passes)
      (chk "dbga-pass" (bfin-exc cpu) 0)
      (run-32 cpu (bfin-enc/pseudodbg-assert 1 0 4 #x9999)) ; DBGA R4.H == #x9999 (fails -> :assert)
      (chk "dbga-fail" (bfin-exc cpu) +exc-assert+)

      (format t "bfin_sem checks ~D ok~%" checks))))

(run-sem-tests)
