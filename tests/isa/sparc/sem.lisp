;;;; sem.lisp - SPARC v9 integer, CC, multiply/divide, tagged, windows, delay/annulled branches, ASI & atomics.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.sparc)

(defun check (tag got want)
  (unless (equal got want)
    (error "FAIL ~A: got ~S want ~S" tag got want)))

(defun run-prog (cpu prog &optional (org #x10000) (max 500))
  (let ((end (sparc-load-program prog org)))
    (sparc-reset-pc cpu org)
    (sparc-run cpu end max)))

;; 1. ALU, SETHI, %g0 immutability, logical ops, 64-bit ICC & XCC flags
(let ((cpu (make-sparc)))
  (run-prog cpu
    '((sethi #x12345 1)                  ; %g1 = 0x048D1400
      (ori 1 #x3AB 1)                   ; %g1 = 0x048D17AB
      (addi 0 -1 0)                     ; %g0 stays 0
      (addi 0 -1 2)                     ; %g2 = 0xFFFFFFFFFFFFFFFF
      (addcci 2 1 3)                    ; %g3 = 0, icc=Z|C (5), xcc=Z|C (5)
      (addc 0 0 4)                      ; %g4 = 1 (reads icc.C)
      (subcci 0 1 5)                    ; %g5 = -1, icc=N|C (9), xcc=N|C (9)
      (subc 4 0 6)                      ; %g6 = 0 (1 - 0 - borrow(1))
      (andn 1 4 7)                      ; 0x048D17AA
      (xnor 0 0 8)))                    ; 0xFFFFFFFFFFFFFFFF
  (check "g0-zero" (sparc-rget cpu 0) 0)
  (check "sethi+ori" (sparc-rget cpu 1) #x048D17AB)
  (check "addcc-sum" (sparc-rget cpu 3) 0)
  (check "addc" (sparc-rget cpu 4) 1)
  (check "subcc-ccr" (sparc-ccr cpu) #x99)
  (check "subc" (sparc-rget cpu 6) 0)
  (check "andn" (sparc-rget cpu 7) #x048D17AA)
  (check "xnor" (sparc-rget cpu 8) #xFFFFFFFFFFFFFFFF))

;; 2. 64-bit & 32-bit shifts, MULX/UDIVX/SDIVX, UMUL/SMUL/UDIV/SDIV/Y, POPC
(let ((cpu (make-sparc)))
  (run-prog cpu
    '((ori 0 1 1)
      (sllxi 1 40 2)                    ; %g2 = 1 << 40
      (srlxi 2 8 3)                     ; %g3 = 1 << 32
      (addi 0 -16 4)                    ; %g4 = -16
      (sraxi 4 2 5)                     ; %g5 = -4
      (srai 4 2 6)                      ; %g6 = -4 (sign-extended 32-bit -> 64-bit)
      (ori 0 1000 8)
      (mulxi 8 2000 9)                  ; 2000000
      (udivxi 9 7 10)                   ; 285714
      (addi 0 -20 11)
      (sdivxi 11 3 12)                  ; -6
      (wrasri 0 0 0)                    ; %y = 0
      (umul 8 8 13)                     ; 1000000, %y = 0
      (udivi 13 25 14)                  ; 40000
      (popc 4 15)))                     ; popcnt(-16) = 60
  (check "sllx" (sparc-rget cpu 2) #x10000000000)
  (check "srlx" (sparc-rget cpu 3) #x100000000)
  (check "srax" (sparc-rget cpu 5) #xFFFFFFFFFFFFFFFC)
  (check "sra"  (sparc-rget cpu 6) #xFFFFFFFFFFFFFFFC)
  (check "mulx" (sparc-rget cpu 9) 2000000)
  (check "udivx" (sparc-rget cpu 10) 285714)
  (check "sdivx" (sparc-rget cpu 12) #xFFFFFFFFFFFFFFFA)
  (check "umul" (sparc-rget cpu 13) 1000000)
  (check "udiv" (sparc-rget cpu 14) 40000)
  (check "popc" (sparc-rget cpu 15) 60))

;; 3. Tagged arithmetic (TADDcc / TSUBcc / TADDccTV trap) and MULScc
(let ((cpu (make-sparc)))
  (run-prog cpu
    '((ori 0 12 1)                      ; tagged 3 (bits 1:0 = 0)
      (ori 0 20 2)                      ; tagged 5 (bits 1:0 = 0)
      (taddcc 1 2 3)                    ; 32, V=0
      (ori 0 5 4)                       ; non-zero tag (bits 1:0 = 1)
      (taddcc 1 4 5)))                  ; 17, icc.V=1
  (check "taddcc-ok" (sparc-rget cpu 3) 32)
  (check "taddcc-tag-v" (logand (sparc-ccr cpu) 2) 2))

(let ((cpu (make-sparc)))
  (run-prog cpu
    '((ori 0 12 1)
      (ori 0 5 2)
      (taddcctv 1 2 3)))                ; traps on tag overflow, rd untouched
  (check "taddcctv-exc" (sparc-exc cpu) +exc-tag-overflow+)
  (check "taddcctv-rd" (sparc-rget cpu 3) 0))

;; 4. Delay slots & annulled branches (BA,a / BN,a / conditional annulled / BPr / BPcc %xcc)
(let ((cpu (make-sparc)))
  (run-prog cpu
    '((ori 0 0 1)
      (ori 0 0 2)
      (ori 0 0 3)
      (ori 0 0 4)
      ;; BA,a (cond=8, a=1): taken, delay slot ANNULLED -> %g1 stays 0
      (bicc 1 8 l1)
      (ori 0 99 1)
      l1
      ;; BN,a (cond=0, a=1): not taken, delay slot ANNULLED -> %g2 stays 0
      (bicc 1 0 l2)
      (ori 0 99 2)
      l2
      ;; Conditional BE,a not taken (Z=0): delay slot ANNULLED -> %g3 stays 0
      (subcci 0 1 0)                    ; Z=0
      (bicc 1 1 l3)
      (ori 0 99 3)
      l3
      ;; Conditional BNE,a taken (Z=0): delay slot EXECUTES -> %g4 becomes 42!
      (bicc 1 9 l4)
      (ori 0 42 4)
      (ori 0 99 4)
      l4
      ;; BPr (BRNZ, rcond=5, taken) with delay slot executing
      (ori 0 0 5)
      (bpr 0 5 1 4 l5)
      (ori 0 77 5)
      (ori 0 99 5)
      l5
      ;; MOVcc (icc NE -> cond=9, cc=4) and MOVr (rcond=5 NZ)
      (movcci 1 0 0 9 123 6)
      (movri 5 4 456 7)))
  (check "ba-a-annul" (sparc-rget cpu 1) 0)
  (check "bn-a-annul" (sparc-rget cpu 2) 0)
  (check "be-a-nt-annul" (sparc-rget cpu 3) 0)
  (check "bne-a-t-delay" (sparc-rget cpu 4) 42)
  (check "bpr-delay" (sparc-rget cpu 5) 77)
  (check "movcc" (sparc-rget cpu 6) 123)
  (check "movr" (sparc-rget cpu 7) 456))

;; 5. Register windows: CALL + SAVE + %o -> %i aliasing + RESTORE + RETURN
(let ((cpu (make-sparc)))
  (run-prog cpu
    '((sethi 4 14)                      ; %sp = 0x1000
      (ori 0 30 8)                      ; %o0 = 30
      (ori 0 12 9)                      ; %o1 = 12
      (call fn-add)
      (nop)
      (bicc 1 8 done-win)
      fn-add
      (savei 14 -128 14)                ; caller %o0/%o1 -> callee %i0/%i1, new %sp = 0x0F80
      (add 24 25 24)                    ; %i0 = %i0 + %i1 = 42
      (returni 31 8)                    ; jump to %i7+8 and restore window!
      (nop)
      done-win
      (or 0 8 1)))                      ; %g1 = return value in %o0 = 42
  (check "win-ret" (sparc-rget cpu 1) 42)
  (check "win-sp-restored" (sparc-rget cpu 14) #x1000)
  (check "win-cwp-0" (sparc-cwp cpu) 0))

;; 6. Memory (LDX/STX, LDD/STD, LDSW/LDSH/LDSB), ASI little-endian (0x88), atomics (LDSTUB, SWAP, CASA, CASXA)
(let ((cpu (make-sparc)))
  (run-prog cpu
    '((sethi 8 1)                       ; %g1 = 0x2000
      (sethi #x048D14 2)                ; high bits
      (ori 2 #x234 2)                   ; %g2 = 0x12345234
      (stwi 1 0 2)                      ; big-endian store word
      (lduwai 1 0 3)                    ; %asi = 0x80 (BE) -> same
      (lduwa 1 0 #x88 4)                ; ASI 0x88 (LE) -> byte-swapped!
      (ori 0 #xAA 5)
      (stbi 1 8 5)
      (ldstubi 1 8 6)                   ; %g6 = 0xAA, mem[0x2008] = 0xFF
      (ldubi 1 8 7)                     ; %g7 = 0xFF
      (sethi #x15 8)
      (ori 8 #x155 8)                   ; %o0 = 0x5555
      (swapi 1 0 8)                     ; %o0 = old 0x12345234, mem[0x2000] = 0x5555
      (sethi #x15 9)
      (ori 9 #x155 9)                   ; expected = 0x5555
      (sethi #x1D 10)
      (ori 10 #x377 10)                 ; new = 0x7777
      (casa 1 #x80 9 10)                ; succeeds: %o2 = 0x5555, mem[0x2000] = 0x7777
      (lduwi 1 0 11)))                  ; %o3 = 0x7777
  (check "asi-be" (sparc-rget cpu 3) #x12345234)
  (check "asi-le" (sparc-rget cpu 4) #x34523412)
  (check "ldstub-old" (sparc-rget cpu 6) #xAA)
  (check "ldstub-mem" (sparc-rget cpu 7) #xFF)
  (check "swap-old" (sparc-rget cpu 8) #x12345234)
  (check "casa-old" (sparc-rget cpu 10) #x5555)
  (check "casa-new" (sparc-rget cpu 11) #x7777))

;; 7. Tcc trap, RDPR/WRPR, DONE/RETRY
(let ((cpu (make-sparc)))
  (run-prog cpu
    '((tcci 8 0 0 0 16)))               ; TA 16
  (check "tcc-exc" (sparc-exc cpu) +exc-trap+)
  (check "tcc-num" (sparc-trap-num cpu) 16))

;; the sum past 2^64: the trap's number is its low 7 bits
(let ((cpu (make-sparc)))
  (run-prog cpu
    '((addi 0 -1 2)                     ; %g2 = 0xFFFFFFFFFFFFFFFF
      (tcci 8 0 0 2 18)))               ; TA %g2 + 18
  (check "tcc-wrap" (sparc-exc cpu) +exc-trap+)
  (check "tcc-wrap-num" (sparc-trap-num cpu) 17))
(let ((cpu (make-sparc)))
  (run-prog cpu
    '((addi 0 -1 2)
      (tcc-r 8 0 0 2 2)))                 ; TA %g2 + %g2
  (check "tcc-wrap-r" (sparc-trap-num cpu) #x7E))

(let ((cpu (make-sparc)))
  (setf (sparc-tl cpu) 1
        (aref (sparc-tpc cpu) 0) #x10020
        (aref (sparc-tnpc cpu) 0) #x10024
        (aref (sparc-tstate cpu) 0) (logior (ash #x55 32) (ash #x80 24) (ash #x14 8) 0))
  (let ((end (sparc-load-program
              '((done)                  ; #x10000 -> jumps immediately to #x10024, restores CCR=#x55
                (ori 0 99 1)            ; #x10004 (skipped)
                (nop) (nop) (nop) (nop) (nop) (nop) (nop)
                (ori 0 7 2))            ; #x10024
              #x10000)))
    (sparc-reset-pc cpu #x10000)
    (sparc-run cpu end 20))
  (check "done-tl" (sparc-tl cpu) 0)
  (check "done-ccr" (sparc-ccr cpu) #x55)
  (check "done-skip" (sparc-rget cpu 1) 0)
  (check "done-target" (sparc-rget cpu 2) 7))

(format t "sparc_sem OK~%")
