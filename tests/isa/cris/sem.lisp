;;;; sem.lisp - comprehensive Axis CRISv32 semantic verification across all instruction families.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.cris)

(defun cris-load-hws (hws origin)
  (let ((addr origin))
    (dolist (hw hws)
      (with-isa (cris) (set-mem 16 addr hw))
      (incf addr 2))
    addr))

(defun check-eq (label got want)
  (unless (= got want)
    (error "cris_sem ~A: got #x~X want #x~X" label got want)))

(defun run-seq (cpu forms &optional (org #x1000))
  (let ((end (cris-load-hws (cris-assemble forms org) org)))
    (setf (cris-pc cpu) org (cris-exc cpu) 0 (cris-delay-active cpu) 0)
    (cris-run cpu end 200)
    end))

;; 1. ALU, extended arithmetic (X flag + addc), sub-register writes, shifts, swap, lz, bound, dstep
(let ((cpu (make-cris)))
  (run-seq cpu '((moveq -5 1) (moveq 12 2) (add-r 2 1 2) (abs 1 3) (neg 2 3 4)))
  (check-eq "moveq" (aref (cris-r cpu) 1) (wrap 32 -5))
  (check-eq "add-r" (aref (cris-r cpu) 2) 7)
  (check-eq "abs" (aref (cris-r cpu) 3) 5)
  (check-eq "neg" (aref (cris-r cpu) 4) (wrap 32 -5))

  ;; Sub-register byte write preserves upper 24 bits
  (setf (aref (cris-r cpu) 1) #x12345601 (aref (cris-r cpu) 2) #x000000FF)
  (run-seq cpu '((add-r 0 2 1))) ; byte add: 0x01 + 0xFF = 0x00, C=1, Z=1
  (check-eq "add.b-preserve" (aref (cris-r cpu) 1) #x12345600)
  (check-eq "add.b-c" (logand (cris-ccs cpu) 1) 1)

  ;; Extended arithmetic (ax + add) and v32 addc
  (setf (aref (cris-r cpu) 1) #xFFFFFFFF (aref (cris-r cpu) 2) 1
        (aref (cris-r cpu) 3) 10 (aref (cris-r cpu) 4) 20)
  (run-seq cpu '((add-r 2 2 1) (addc-r 4 3))) ; lo overflows C=1 -> hi = 10+20+1 = 31
  (check-eq "addc-lo" (aref (cris-r cpu) 1) 0)
  (check-eq "addc-hi" (aref (cris-r cpu) 3) 31)

  ;; Chained zero with ax + sub
  (setf (aref (cris-r cpu) 1) 5 (aref (cris-r cpu) 2) 5
        (aref (cris-r cpu) 3) 7 (aref (cris-r cpu) 4) 7)
  (run-seq cpu '((sub-r 2 2 1) (ax) (sub-r 2 4 3))) ; both 0 -> Z=1
  (check-eq "ax-sub-z1" (logand (ash (cris-ccs cpu) -2) 1) 1)

  ;; adds / addu / subs / subu / movs / movu
  (setf (aref (cris-r cpu) 1) #x000000FE (aref (cris-r cpu) 2) 10)
  (run-seq cpu '((adds-r 0 1 2) (movu-r 0 1 3) (movs-r 0 1 4)))
  (check-eq "adds.b" (aref (cris-r cpu) 2) 8)
  (check-eq "movu.b" (aref (cris-r cpu) 3) #xFE)
  (check-eq "movs.b" (aref (cris-r cpu) 4) #xFFFFFFFE)

  ;; swap* (W, B, R, N), lz, bound, btstq, shifts
  (setf (aref (cris-r cpu) 1) #x12345678)
  (run-seq cpu '((swapwb 1))) ; byte-reverse 32-bit!
  (check-eq "swapwb" (aref (cris-r cpu) 1) #x78563412)
  (run-seq cpu '((not 1)))
  (check-eq "not" (aref (cris-r cpu) 1) (wrap 32 (lognot #x78563412)))
  (setf (aref (cris-r cpu) 2) #x00100000)
  (run-seq cpu '((lz 2 3) (btstq 20 2)))
  (check-eq "lz" (aref (cris-r cpu) 3) 11)
  (check-eq "btstq-n" (logand (ash (cris-ccs cpu) -3) 1) 1)
  (setf (aref (cris-r cpu) 5) 500 (aref (cris-r cpu) 6) 100)
  (run-seq cpu '((bound-r 2 6 5)))
  (check-eq "bound-r" (aref (cris-r cpu) 5) 100)

  ;; muls / mulu -> MOF (p7) + mcp
  (setf (aref (cris-r cpu) 1) #x10000 (aref (cris-r cpu) 2) #x20000)
  (run-seq cpu '((mulu 2 1 2) (move-pr 7 3)))
  (check-eq "mulu-lo" (aref (cris-r cpu) 2) 0)
  (check-eq "mulu-mof" (aref (cris-r cpu) 3) 2)
  (setf (aref (cris-r cpu) 1) (wrap 32 -3) (aref (cris-r cpu) 2) 5)
  (run-seq cpu '((muls 2 1 2) (move-pr 7 3)))
  (check-eq "muls-lo" (aref (cris-r cpu) 2) (wrap 32 -15))
  (check-eq "muls-mof" (aref (cris-r cpu) 3) #xFFFFFFFF)

  ;; dstep: 1 step of 100 / 7 -> (0x0000000D << 1) = 26 >= 7 -> 19
  (setf (aref (cris-r cpu) 1) 7 (aref (cris-r cpu) 2) 13)
  (run-seq cpu '((dstep 1 2)))
  (check-eq "dstep" (aref (cris-r cpu) 2) 19))

;; 2. ACR address ops, lapcq/lapc-d, support regs, ascending movem, CCS stack (sfe/rfe/rfn)
(let ((cpu (make-cris)))
  (setf (aref (cris-r cpu) 1) #x4000 (aref (cris-r cpu) 2) 3)
  (run-seq cpu '((addi-acr 2 2 1) (addoq 16 1)))
  (check-eq "addoq-acr" (aref (cris-r cpu) 15) #x4010)
  (run-seq cpu '((lapcq 3 5)) #x1400)
  (check-eq "lapcq" (aref (cris-r cpu) 5) #x1406)
  (setf (aref (cris-r cpu) 0) #x11 (aref (cris-r cpu) 1) #x22
        (aref (cris-r cpu) 2) #x33 (aref (cris-r cpu) 14) #x4000)
  (run-seq cpu '((movem-rm 1 2 14) (moveq 0 0) (moveq 0 1) (moveq 0 2)))
  (check-eq "movem-rm-sp" (aref (cris-r cpu) 14) #x400C)
  (setf (aref (cris-r cpu) 14) #x4000)
  (run-seq cpu '((movem-mr 1 14 2)))
  (check-eq "movem-mr-r0" (aref (cris-r cpu) 0) #x11)
  (check-eq "movem-mr-r1" (aref (cris-r cpu) 1) #x22)
  (check-eq "movem-mr-r2" (aref (cris-r cpu) 2) #x33)
  ;; support regs S0..S15
  (setf (aref (cris-r cpu) 1) #xCAFEBABE)
  (run-seq cpu '((move-rt 1 5) (move-tr 5 6)))
  (check-eq "support-reg" (aref (cris-r cpu) 6) #xCAFEBABE)
  ;; sfe / rfe / rfn CCS stack push/pop
  (setf (cris-ccs cpu) #x00000025) ; I=1, Z=1, C=1
  (run-seq cpu '((sfe)))
  (check-eq "sfe" (cris-ccs cpu) (ash #x25 10))
  (run-seq cpu '((rfe)))
  (check-eq "rfe-low" (logand (cris-ccs cpu) #x7F) #x25)
  (run-seq cpu '((fidxd 1) (fidxi 1) (ftagd 1) (ftagi 1)))
  (check-eq "flush-count" (cris-flush-count cpu) 4)
  ;; break & halt
  (run-seq cpu '((break 9)))
  (check-eq "break-exc" (cris-exc cpu) +exc-break+)
  (check-eq "break-vec" (cris-break-vec cpu) 9)
  (run-seq cpu '((halt)))
  (check-eq "halt-exc" (cris-exc cpu) +exc-halt+))

;; 3. Delay-slot branches, bsr/ret, scc
(let ((cpu (make-cris)))
  (run-seq cpu
    '((moveq 1 1)
      (bsr addten)
      (addq 2 1)      ; delay slot runs BEFORE addten! r1 = 3
      (ba done)
      (addq 4 1)      ; delay slot runs BEFORE done! r1 = 17
      addten
      (addq 10 1)     ; r1 = 13
      (ret)
      (nop)           ; delay slot of ret
      done
      (cmpq 17 1)
      (seq 2))
    #x1800)
  (check-eq "delay-bsr-ret" (aref (cris-r cpu) 1) 17)
  (check-eq "seq" (aref (cris-r cpu) 2) 1))

(format t "cris_sem all families OK~%")
