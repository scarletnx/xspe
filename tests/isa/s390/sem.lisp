;;;; sem.lisp - Concrete execution tests for S/360, S/370, S/370-XA, ESA/390 and z/Architecture.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.s390)

(defun check (label got want)
  (unless (equal got want)
    (error "FAIL ~A: got ~S want ~S" label got want)))

(defun run-s360 (cpu forms &key (org #x1000) (steps 100))
  (s390-write-code org (s390-assemble forms org))
  (s360-start cpu org)
  (s360-run cpu steps))

(defun run-s370 (cpu forms &key (org #x1000) (steps 100))
  (s390-write-code org (s390-assemble forms org))
  (s370-start cpu org)
  (s370-run cpu steps))

(defun run-s370xa (cpu forms &key (org #x1000) (steps 100))
  (s390-write-code org (s390-assemble forms org))
  (s370xa-start cpu org)
  (s370xa-run cpu steps))

(defun run-esa390 (cpu forms &key (org #x1000) (steps 100))
  (s390-write-code org (s390-assemble forms org))
  (esa390-start cpu org)
  (esa390-run cpu steps))

(defun run-zarch (cpu forms &key (org #x1000) (steps 100))
  (s390-write-code org (s390-assemble forms org))
  (zarch-start cpu org)
  (zarch-run cpu steps))

;; Flat guest memory is provided by core (no explicit init needed)

;; ---- 1. System/360: 24-bit addressing, 32-bit ALU, CC, MR/DR, SS, CVB/CVD, BALR, SVC ----
(let ((cpu (make-s390)))
  (setf (aref (s390-g cpu) 1) 100
        (aref (s390-g cpu) 2) 250
        (aref (s390-g cpu) 3) #xFF002000) ; high byte ignored in 24-bit S/360!
  (run-s360 cpu
    '((ar :r1 1 :r2 2)                   ; R1 = 350, CC = 2
      (la :r1 4 :x2 0 :b1 3 :d1 #x10)    ; R4 = #x002010 (24-bit masked!)
      (st :r1 1 :x2 0 :b1 4 :d1 0)       ; mem[0x2010] = 350
      (l  :r1 5 :x2 0 :b1 4 :d1 0)       ; R5 = 350
      (sr :r1 5 :r2 1)                   ; R5 = 0, CC = 0
      (svc :i2 42)))
  (check 's360-ar (aref (s390-g cpu) 1) 350)
  (check 's360-la24 (aref (s390-g cpu) 4) #x2010)
  (check 's360-sr (aref (s390-g cpu) 5) 0)
  (check 's360-cc (s390-cc cpu) 0)
  (check 's360-svc-exc (s390-exc cpu) +exc-svc+)
  (check 's360-svc-code (s390-svc-code cpu) 42))

;; S/360 MR / DR, MVC / CLC / XC, CVB / CVD
(let ((cpu (make-s390)))
  (setf (aref (s390-g cpu) 3) 123456
        (aref (s390-g cpu) 4) 1000
        (aref (s390-g cpu) 6) #x3000
        (aref (s390-g cpu) 7) #x3020)
  (s390-store 32 #x3000 #xAABBCCDD)
  (run-s360 cpu
    '((mr :r1 2 :r2 4)                   ; (R2,R3) = 123456 * 1000 = 123456000
      (dr :r1 2 :r2 4)                   ; R3 = 123456, R2 = 0
      (cvd :r1 3 :x2 0 :b1 6 :d1 8)      ; mem[0x3008] = packed BCD +123456
      (cvb :r1 5 :x2 0 :b1 6 :d1 8)      ; R5 = 123456
      (mvc :l 3 :b1 7 :d1 0 :b2 6 :d2 0) ; copy 4 bytes 0x3000 -> 0x3020
      (clc :l 3 :b1 7 :d1 0 :b2 6 :d2 0) ; CC = 0 (equal)
      (svc :i2 1)))
  (check 's360-dr-rem (aref (s390-g cpu) 2) 0)
  (check 's360-dr-q   (aref (s390-g cpu) 3) 123456)
  (check 's360-cvd    (s390-load 64 #x3008) #x000000000123456C)
  (check 's360-cvb    (aref (s390-g cpu) 5) 123456)
  (check 's360-mvc    (s390-load 32 #x3020) #xAABBCCDD)
  (check 's360-clc    (s390-cc cpu) 0))

;; S/360 fixed-point overflow sets CC=3 and traps when PM bit 3 is set
(let ((cpu (make-s390)))
  (setf (aref (s390-g cpu) 1) #x7FFFFFFF
        (aref (s390-g cpu) 2) 1
        (s390-pm cpu) 8)
  (run-s360 cpu '((ar :r1 1 :r2 2)))
  (check 's360-ovf-res (aref (s390-g cpu) 1) #x80000000)
  (check 's360-ovf-cc  (s390-cc cpu) 3)
  (check 's360-ovf-exc (s390-exc cpu) +exc-fixed-overflow+))

;; ---- 2. System/370: ICM, STCM, CLM, CS, MVCL, LCTL/STCTL ----
(let ((cpu (make-s390)))
  (setf (aref (s390-g cpu) 1) #x11223344
        (aref (s390-g cpu) 2) #x55667788
        (aref (s390-g cpu) 3) #x4000)
  (s390-store 32 #x4000 #x11223344)
  (s390-store 16 #x4010 #xBEEF)
  (run-s370 cpu
    '((cs :r1 1 :r2 2 :b1 3 :d1 0)       ; matches -> stores 0x55667788, CC=0
      (icm :r1 4 :m2 #b0011 :b1 3 :d1 #x10) ; R4 = 0x0000BEEF, CC=1 (MSB of BE is 1)
      (stcm :r1 4 :m2 #b0011 :b1 3 :d1 #x14)
      (clm :r1 4 :m2 #b0011 :b1 3 :d1 #x14) ; CC=0
      (svc :i2 2)))
  (check 's370-cs-mem (s390-load 32 #x4000) #x55667788)
  (check 's370-icm    (aref (s390-g cpu) 4) #x0000BEEF)
  (check 's370-stcm   (s390-load 16 #x4014) #xBEEF)
  (check 's370-clm    (s390-cc cpu) 0))

;; ---- 3. System/370-XA: 31-bit addressing, BASR, IPM ----
(let ((cpu (make-s390)))
  (setf (aref (s390-g cpu) 1) #x80005000)
  (run-s370xa cpu
    '((la :r1 2 :x2 0 :b1 1 :d1 0)       ; 31-bit mode masks bit 0 -> #x00005000
      (basr :r1 14 :r2 0)                ; R14 = #x80001006 (31-bit mode bit set!)
      (lr :r1 3 :r2 2)
      (ar :r1 3 :r2 2)                   ; R3 = #xA000, CC=2
      (ipm :r1 5)                        ; R5 bits 2..3 = CC (2 -> #x20000000)
      (svc :i2 3)))
  (check 's370xa-la31 (aref (s390-g cpu) 2) #x5000)
  (check 's370xa-ar   (aref (s390-g cpu) 3) #xA000)
  (check 's370xa-basr (aref (s390-g cpu) 14) #x80001006)
  (check 's370xa-ipm  (aref (s390-g cpu) 5) #x20000000))

;; ---- 4. ESA/390: AHI, LHI, BRC, EAR/SAR, IEEE 754 BFP ----
(let ((cpu (make-s390)))
  (run-esa390 cpu
    '((lhi :r1 1 :i2 10)
      (ahi :r1 1 :i2 -3)                 ; R1 = 7
      (lhi :r1 2 :i2 6)
      (sar :r1 3 :r2 1)                  ; AR3 = 7
      (ear :r1 4 :r2 3)                  ; R4 = 7
      (cdfbra :r1 0 :r2 1 :m3 0 :m4 0)   ; F0 = 7.0d0
      (cdfbra :r1 2 :r2 2 :m3 0 :m4 0)   ; F2 = 6.0d0
      (mdbr :r1 0 :r2 2)                 ; F0 = 42.0d0
      (adbr :r1 0 :r2 2)                 ; F0 = 48.0d0
      (cfdbra :r1 5 :r2 0 :m3 0 :m4 0)   ; R5 = 48
      (svc :i2 4)))
  (check 'esa390-ahi (aref (s390-g cpu) 1) 7)
  (check 'esa390-ar  (aref (s390-g cpu) 4) 7)
  (check 'esa390-bfp (aref (s390-g cpu) 5) 48))

;; ---- 5. z/Architecture: 64-bit GPRs, upper-32 preservation, RXY/RIL/RIE/RRF, RISBG, FLOGR, POPCNT, SAM ----
(let ((cpu (make-s390)))
  (setf (aref (s390-g cpu) 1) #x1234567800000010
        (aref (s390-g cpu) 2) #x0000000000000005)
  (run-zarch cpu
    '((ar   :r1 1 :r2 2)                         ; 32-bit add preserves upper 32 bits of R1!
      (agr  :r1 1 :r2 2)                         ; 64-bit add
      (lgfi :r1 3 :i2 #xFFFFFFFE)                ; R3 = -2 (64-bit)
      (agfi :r1 3 :i2 10)                        ; R3 = 8
      (ark  :r1 4 :r2 2 :r3 3)                   ; distinct 32-bit: R4 = 5 + 8 = 13
      (sllg :r1 5 :r2 4 :b1 0 :dl 32 :dh 0)      ; R5 = 13 << 32
      (flogr :r1 6 :r2 5)                        ; leftmost 1 of (13 << 32) is bit 28 (MSB-0)
      (popcnt :r1 8 :r2 5 :m3 8)                 ; popcount(13) = 3
      (risbgn :r1 9 :r2 1 :i3 32 :i4 #xBF :i2 32); extract upper 32 bits of R1 into low 32 of R9 (Z=1)
      (lrvgr :r1 10 :r2 1)                       ; 64-bit byte-reverse
      (sam31)
      (tam)                                      ; CC = 1 (31-bit)
      (sam64)
      (svc :i2 5)))
  (check 'zarch-ar-preserves-hi (aref (s390-g cpu) 1) #x123456780000001A)
  (check 'zarch-lgfi-agfi       (aref (s390-g cpu) 3) 8)
  (check 'zarch-ark             (aref (s390-g cpu) 4) 13)
  (check 'zarch-sllg            (aref (s390-g cpu) 5) (ash 13 32))
  (check 'zarch-flogr           (aref (s390-g cpu) 6) 28)
  (check 'zarch-popcnt          (aref (s390-g cpu) 8) 3)
  (check 'zarch-risbgn          (aref (s390-g cpu) 9) #x12345678)
  (check 'zarch-lrvgr           (aref (s390-g cpu) 10) #x1A00000078563412)
  (check 'zarch-tam-cc          (s390-cc cpu) 1)
  (check 'zarch-amode           (s390-amode cpu) 64))

;; z/Architecture compare-and-branch (CRJ/CIJ) & load-on-condition (LOCGR/LOCHI)
(let ((cpu (make-s390)))
  (run-zarch cpu
    '((lghi :r1 1 :i2 0)
      (lghi :r1 2 :i2 1)
      loop
      (agr  :r1 1 :r2 2)                         ; sum += i
      (aghi :r1 2 :i2 1)                         ; i += 1
      (cgij :r1 2 :i2 10 :m2 #b1100 :ri loop)    ; branch while i <= 10 (CC=0 or 1 -> mask 1100)
      (cghi :r1 1 :i2 55)                        ; CC = 0 (equal)
      (locghi :r1 3 :m2 #b1000 :i2 99)           ; load 99 if equal
      (svc :i2 6)))
  (check 'zarch-cgij-sum (aref (s390-g cpu) 1) 55)
  (check 'zarch-locghi   (aref (s390-g cpu) 3) 99))

(format t "PASS s390_sem~%")
