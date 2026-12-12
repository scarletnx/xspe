;;;; sem.lisp - Altera/Intel Nios II concrete execution tests (R1 classic & R2/CDX).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.nios2)

(defun check-eq (label got want)
  (unless (eql got want)
    (error "FAIL ~A: got #x~X (~D), want #x~X (~D)" label got got want want)))

(defun run-n2 (model forms &key (org #x1000) (max-steps 200))
  (let* ((rev (if (eq model 'r1) :r1 :r2))
         (cpu (make-nios2))
         (bytes (nios2-assemble rev forms org)))
    (nios2-write-code org bytes)
    (if (eq model 'r1) (r1-start cpu org) (r2-start cpu org))
    (let ((steps (if (eq model 'r1) (r1-run cpu max-steps) (r2-run cpu max-steps))))
      (values cpu steps))))

(defun test-r1-core ()
  ;; Test R1 32-bit ALU, r0 hardwired zero, mul/mulx/div, shifts/rotates, compares, mem, call/ret, ctl
  (multiple-value-bind (cpu steps)
      (run-n2 'r1
        '((addi   :b 0 :a 0 :imm16 1234)                   ; r0 stays 0!
          (addi   :b 2 :a 0 :imm16 100)                    ; r2 = 100
          (addi   :b 3 :a 0 :imm16 -30)                    ; r3 = -30
          (add    :c 4 :a 2 :b 3)                          ; r4 = 70
          (sub    :c 5 :a 2 :b 3)                          ; r5 = 130
          (mul    :c 6 :a 2 :b 3)                          ; r6 = -3000 (#xFFFFF448)
          ;; Extended multiply: 0x40000000 * 8 = 0x2_00000000 -> mulxuu = 2
          (orhi   :b 7 :a 0 :imm16 #x4000)
          (addi   :b 8 :a 0 :imm16 8)
          (mulxuu :c 9 :a 7 :b 8)                          ; r9 = 2
          ;; Signed / unsigned divide
          (addi   :b 10 :a 0 :imm16 -100)
          (addi   :b 11 :a 0 :imm16 7)
          (div    :c 12 :a 10 :b 11)                       ; r12 = -14 (#xFFFFFFF2)
          ;; Shifts, rotates, NOR, compares
          (ori    :b 13 :a 0 :imm16 #x1234)
          (roli   :c 14 :a 13 :imm5 4)                     ; r14 = #x00012340
          (addi   :b 15 :a 0 :imm16 4)
          (ror    :c 14 :a 14 :b 15)                       ; r14 = #x00001234
          (cmplt  :c 16 :a 3 :b 2)                         ; -30 < 100 -> 1
          (cmpltu :c 17 :a 3 :b 2)                         ; 0xFFFFFFE2 < 100 -> 0
          ;; Memory load/store (word, half signed/unsigned, byte signed/unsigned, IO)
          (ori    :b 18 :a 0 :imm16 #x4000)
          (orhi   :b 19 :a 0 :imm16 #xDEAD)
          (ori    :b 19 :a 19 :imm16 #xBEEF)
          (stw    :a 18 :b 19 :imm16 0)
          (ldwio  :a 18 :b 20 :imm16 0)                    ; r20 = #xDEADBEEF
          (ldh    :a 18 :b 21 :imm16 2)                    ; r21 = sext16(#xDEAD) = #xFFFFDEAD
          (ldhu   :a 18 :b 22 :imm16 2)                    ; r22 = #x0000DEAD
          ;; Control register read/write (CPUID=ctl5, scratch=ctl3)
          (rdctl  :c 23 :imm5 5)                           ; r23 = cpuid = 1
          (wrctl  :a 4 :imm5 3)                            ; ctl3 = 70
          (rdctl  :c 24 :imm5 3)                           ; r24 = 70
          ;; Call / ret subroutine + nextpc
          (call   :imm26 helper)
          (trap   :imm5 7)
          helper
          (addi   :b 25 :a 4 :imm16 5)                     ; r25 = 75
          (ret)))
    (declare (ignore steps))
    (check-eq "r1-exc" (nios2-exc cpu) +exc-trap+)
    (check-eq "r1-imm" (nios2-imm cpu) 7)
    (check-eq "r1-r0"  (aref (nios2-r cpu) 0) 0)
    (check-eq "r1-r4"  (aref (nios2-r cpu) 4) 70)
    (check-eq "r1-r5"  (aref (nios2-r cpu) 5) 130)
    (check-eq "r1-r6"  (aref (nios2-r cpu) 6) #xFFFFF448)
    (check-eq "r1-r9"  (aref (nios2-r cpu) 9) 2)
    (check-eq "r1-r12" (aref (nios2-r cpu) 12) #xFFFFFFF2)
    (check-eq "r1-r14" (aref (nios2-r cpu) 14) #x1234)
    (check-eq "r1-r16" (aref (nios2-r cpu) 16) 1)
    (check-eq "r1-r17" (aref (nios2-r cpu) 17) 0)
    (check-eq "r1-r20" (aref (nios2-r cpu) 20) #xDEADBEEF)
    (check-eq "r1-r21" (aref (nios2-r cpu) 21) #xFFFFDEAD)
    (check-eq "r1-r22" (aref (nios2-r cpu) 22) #x0000DEAD)
    (check-eq "r1-r23-cpuid" (aref (nios2-r cpu) 23) 1)
    (check-eq "r1-r24-ctl"   (aref (nios2-r cpu) 24) 70)
    (check-eq "r1-r25-call"  (aref (nios2-r cpu) 25) 75)))

(defun test-r2-cdx-and-bmu ()
  ;; Test R2 32-bit BMU (extract/insert/merge), andci/andchi, ldex/stex, ldwm/stwm, eni/wrpie,
  ;; AND 16-bit CDX instructions (movi.n, add.n, addi.n, slli.n, stw.n, ldw.n, push.n/pop.n, br.n, beqz.n)
  (multiple-value-bind (cpu steps)
      (run-n2 'r2
        '(;; Initialise SP = 0x6000
          (ori    :b 27 :a 0 :imm16 #x6000)
          ;; R2 BMU & ANDCI/ANDCHI
          (orhi   :b 2 :a 0 :imm16 #xABCD)
          (ori    :b 2 :a 2 :imm16 #x1234)                 ; r2 = #xABCD1234
          (extract :b 3 :a 2 :msb 19 :lsb 8)               ; r3 = #xD12
          (ori    :b 4 :a 0 :imm16 #x5A)
          (insert :b 5 :a 4 :msb 11 :lsb 4)                ; r5 = #x000005A0
          (ori    :b 6 :a 0 :imm16 #xFFFF)
          (merge  :b 6 :a 4 :msb 11 :lsb 4)                ; r6 = #xF5AF
          (andci  :b 7 :a 2 :imm16 #x00FF)                 ; r7 = #xABCD1200
          ;; R2 LL/SC (LDEX / STEX) at 0x4200
          (ori    :b 8 :a 0 :imm16 #x4200)
          (ori    :b 9 :a 0 :imm16 #x1111)
          (stw    :a 8 :b 9 :imm16 0)
          (ldex   :c 10 :a 8)                              ; r10 = #x1111, sets reservation
          (ori    :b 11 :a 0 :imm16 #x2222)
          (stex   :c 12 :b 11 :a 8)                        ; succeeds -> r12 = 1, mem[0x4200] = #x2222
          (stex   :c 13 :b 9 :a 8)                         ; fails (cleared) -> r13 = 0, mem stays #x2222
          (ldwio  :a 8 :b 14 :imm12 0)                     ; r14 = #x2222
          ;; R2 ENI / WRPIE
          (eni    :imm5 1)                                 ; status.PIE = 1
          (ori    :b 15 :a 0 :imm16 0)
          (wrpie  :c 15 :a 15)                             ; r15 = old status (1), status.PIE = 0
          ;; R2 CDX 16-bit instructions (reg3: 0->r16, 1->r17, 2->r2, 3->r3, 4->r4, 5->r5, 6->r6, 7->r7)
          (movi.n :a3 0 :imm7 42)                          ; r16 = 42
          (addi.n :a3 0 :b3 1 :imm3 3)                     ; r17 = r16 + (1<<3) = 42 + 8 = 50
          (call   :imm26 cdx-fn)
          (rdctl  :c 18 :imm5 5)                           ; r18 = cpuid = 2
          (trap.n :imm5 9)
          (mov.n  :a 0 :b 0)                               ; 2-byte align pad before CALL target
          cdx-fn
          ;; PUSH.N saves ra + r16..r17 (cs=1, regrange=1, fp=0, imm4=0)
          (push.n :cs 1 :fp 0 :regrange 1 :imm4 0)
          (movi.n :a3 0 :imm7 99)                          ; clobber r16 (restored by pop.n)
          (movi.n :a3 1 :imm7 10)                          ; r17 = 10
          (slli.n :a3 1 :b3 2 :shamt 1)                    ; r2 = r17 << 2 = 40
          (add.n  :a3 0 :b3 2 :c3 2)                       ; r2 = 99 + 40 = 139
          (mov.n  :a 2 :b 19)                              ; r19 = r2 = 139
          ;; POP.N restores r16, r17, ra and returns!
          (pop.n  :cs 1 :fp 0 :regrange 1 :imm4 0)))
    (declare (ignore steps))
    (check-eq "r2-exc" (nios2-exc cpu) +exc-trap+)
    (check-eq "r2-imm" (nios2-imm cpu) 9)
    (check-eq "r2-r3-extract" (aref (nios2-r cpu) 3) #xD12)
    (check-eq "r2-r5-insert"  (aref (nios2-r cpu) 5) #x05A0)
    (check-eq "r2-r6-merge"   (aref (nios2-r cpu) 6) #xF5AF)
    (check-eq "r2-r7-andci"   (aref (nios2-r cpu) 7) #xABCD1200)
    (check-eq "r2-r10-ldex"   (aref (nios2-r cpu) 10) #x1111)
    (check-eq "r2-r12-stex1"  (aref (nios2-r cpu) 12) 1)
    (check-eq "r2-r13-stex0"  (aref (nios2-r cpu) 13) 0)
    (check-eq "r2-r14-ldwio"  (aref (nios2-r cpu) 14) #x2222)
    (check-eq "r2-r15-wrpie"  (aref (nios2-r cpu) 15) 1)
    (check-eq "r2-status-pie" (aref (nios2-ctl cpu) +ctl-status+) 0)
    (check-eq "r2-r16-restored" (aref (nios2-r cpu) 16) 42)
    (check-eq "r2-r17-restored" (aref (nios2-r cpu) 17) 50)
    (check-eq "r2-sp-restored"  (aref (nios2-r cpu) 27) #x6000)
    (check-eq "r2-r18-cpuid"    (aref (nios2-r cpu) 18) 2)
    (check-eq "r2-r19-cdx"      (aref (nios2-r cpu) 19) 139)))

(test-r1-core)
(test-r2-cdx-and-bmu)
(format t "nios2_sem: R1 & R2/CDX OK~%")
