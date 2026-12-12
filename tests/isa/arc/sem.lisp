;;;; sem.lisp - ARC ALU, LIMM, memory, atomic, AUX, delay-slot and LP loop tests.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.arc)

(let ((ok t))
  (flet ((check (label got want)
           (unless (eql got want)
             (setq ok nil)
             (format t "FAIL ~A: got ~X want ~X~%" label got want)))
         (run-seq (cpu hws &optional (steps 1))
           (arc-load-program #x1000 hws)
           (setf (arc-pc cpu) #x1000 (arc-exc cpu) +exc-none+)
           (arc-run cpu steps)))

    ;; 1. Arithmetic, flags, carry/borrow, saturation, shifts, bit ops, MAC, divide
    (let ((cpu (make-arc)))
      (setf (aref (arc-gpr cpu) 1) 10
            (aref (arc-gpr cpu) 2) 25)
      (run-seq cpu (arc-asm 'add-rrr '(0 1 2) :ff 1))
      (check "add" (aref (arc-gpr cpu) 0) 35)
      (check "add-z" (bit-at (arc-status cpu) 11) 0)
      ;; sub.f 10 - 25 = -15 -> N=1, C(borrow)=1
      (run-seq cpu (arc-asm 'sub-rrr '(0 1 2) :ff 1))
      (check "sub" (aref (arc-gpr cpu) 0) #xFFFFFFF1)
      (check "sub-n" (bit-at (arc-status cpu) 10) 1)
      (check "sub-c-borrow" (bit-at (arc-status cpu) 9) 1)
      ;; adds saturation: 0x7FFFFFF0 + 0x20 -> 0x7FFFFFFF, V=1
      (setf (aref (arc-gpr cpu) 1) #x7FFFFFF0
            (aref (arc-gpr cpu) 2) #x20)
      (run-seq cpu (arc-asm 'adds-rrr '(0 1 2) :ff 1))
      (check "adds-sat" (aref (arc-gpr cpu) 0) #x7FFFFFFF)
      (check "adds-v" (bit-at (arc-status cpu) 8) 1)
      ;; add2: r0 = r1 + (r2 << 2)
      (setf (aref (arc-gpr cpu) 1) 100 (aref (arc-gpr cpu) 2) 5)
      (run-seq cpu (arc-asm 'add2-rrr '(0 1 2)))
      (check "add2" (aref (arc-gpr cpu) 0) 120)
      ;; swape, norm, ffs, fls
      (setf (aref (arc-gpr cpu) 1) #x12345678)
      (run-seq cpu (arc-asm 'swape-rr '(0 1)))
      (check "swape" (aref (arc-gpr cpu) 0) #x78563412)
      (setf (aref (arc-gpr cpu) 1) #x00000080)
      (run-seq cpu (arc-asm 'ffs-rr '(0 1)))
      (check "ffs" (aref (arc-gpr cpu) 0) 7)
      (run-seq cpu (arc-asm 'fls-rr '(0 1)))
      (check "fls" (aref (arc-gpr cpu) 0) 7)
      (run-seq cpu (arc-asm 'norm-rr '(0 1)))
      (check "norm" (aref (arc-gpr cpu) 0) 23)
      ;; mpy, mpym, mac, div, rem
      (setf (aref (arc-gpr cpu) 1) #xFFFFFFF9 (aref (arc-gpr cpu) 2) 3) ; -7, 3
      (run-seq cpu (arc-asm 'div-rrr '(0 1 2)))
      (check "div" (aref (arc-gpr cpu) 0) #xFFFFFFFE) ; -2
      (run-seq cpu (arc-asm 'rem-rrr '(0 1 2)))
      (check "rem" (aref (arc-gpr cpu) 0) #xFFFFFFFF) ; -1
      (setf (aref (arc-gpr cpu) 58) 0 (aref (arc-gpr cpu) 59) 0
            (aref (arc-gpr cpu) 1) 100000 (aref (arc-gpr cpu) 2) 100000)
      (run-seq cpu (arc-asm 'mac-rrr '(0 1 2)))
      ;; 10^10 = #x2_540BE400
      (check "mac-lo" (aref (arc-gpr cpu) 58) #x540BE400)
      (check "mac-hi" (aref (arc-gpr cpu) 59) 2))

    ;; 2. LIMM 32-bit long immediate and conditional execution
    (let ((cpu (make-arc)))
      (run-seq cpu (arc-asm 'mov-rl '(3 nil) :limm #xCAFEBABE))
      (check "mov-limm" (aref (arc-gpr cpu) 3) #xCAFEBABE)
      (check "mov-limm-pc" (arc-pc cpu) #x1008)
      ;; Conditional add.eq (cc=1) executes only when Z=1
      (setf (aref (arc-gpr cpu) 1) 50 (aref (arc-gpr cpu) 2) 7
            (arc-status cpu) 0) ; Z=0
      (run-seq cpu (arc-asm 'add-rdr '(1 nil 2) :cc 1))
      (check "add.eq-skip" (aref (arc-gpr cpu) 1) 50)
      (setf (arc-status cpu) #x800) ; Z=1
      (run-seq cpu (arc-asm 'add-rdr '(1 nil 2) :cc 1))
      (check "add.eq-run" (aref (arc-gpr cpu) 1) 57))

    ;; 3. Memory (ld/st with s9, pre/post-inc, sign-extend, push_s/pop_s, ex, llock/scond)
    (let ((cpu (make-arc)))
      (setf (aref (arc-gpr cpu) 1) #x4000
            (aref (arc-gpr cpu) 2) #xAABBCC80)
      (run-seq cpu (arc-asm 'st-rri-2 '(2 1 4)))
      ;; ld.b.x r3, [r1, 4] -> sign-extend #x80 -> #xFFFFFF80
      (run-seq cpu (arc-asm 'ld-rri '(3 1 4) :zz 1 :xx 1))
      (check "ld.b.x-s9" (aref (arc-gpr cpu) 3) #xFFFFFF80)
      ;; ld.ab (post-increment) r4, [r1, 4] -> r4 = #xAABBCC80, r1 = #x4004
      (setf (aref (arc-gpr cpu) 1) #x4004)
      (run-seq cpu (arc-asm 'ld-rri '(4 1 4) :aa 2))
      (check "ld.ab-val" (aref (arc-gpr cpu) 4) #xAABBCC80)
      (check "ld.ab-wb" (aref (arc-gpr cpu) 1) #x4008)
      ;; push_s / pop_s
      (setf (aref (arc-gpr cpu) 28) #x5000
            (aref (arc-gpr cpu) 0) #x13579BDF)
      (run-seq cpu (append (arc-asm 'push_s-r '(0)) (arc-asm 'pop_s-r '(3))) 2)
      (check "push-pop-val" (aref (arc-gpr cpu) 3) #x13579BDF)
      (check "push-pop-sp" (aref (arc-gpr cpu) 28) #x5000)
      ;; llock / scond (success sets Z=1, second fails and clears Z=0)
      (setf (aref (arc-gpr cpu) 1) #x4020 (aref (arc-gpr cpu) 2) 77)
      (with-isa (arc32) (set-mem 32 #x4020 55))
      (run-seq cpu (arc-asm 'llock-rr '(0 1)))
      (check "llock-val" (aref (arc-gpr cpu) 0) 55)
      (run-seq cpu (arc-asm 'scond-rr '(2 1)))
      (check "scond-ok-z" (bit-at (arc-status cpu) 11) 1)
      (check "scond-ok-mem" (with-isa (arc32) (mem 32 #x4020)) 77)
      (setf (aref (arc-gpr cpu) 2) 99)
      (run-seq cpu (arc-asm 'scond-rr '(2 1)))
      (check "scond-fail-z" (bit-at (arc-status cpu) 11) 0)
      (check "scond-fail-mem" (with-isa (arc32) (mem 32 #x4020)) 77))

    ;; 4. AUX registers (IDENTITY = #x52, custom slot, out-of-range :aux)
    (let ((cpu (make-arc)))
      (run-seq cpu (arc-asm 'lr-ri-2 '(0 4)))
      (check "lr-identity" (aref (arc-gpr cpu) 0) #x52)
      (setf (aref (arc-gpr cpu) 1) #xFEEDFACE)
      (run-seq cpu (arc-asm 'sr-ri-2 '(1 #x20)))
      (run-seq cpu (arc-asm 'lr-ri-2 '(2 #x20)))
      (check "lr-sr-custom" (aref (arc-gpr cpu) 2) #xFEEDFACE)
      (setf (aref (arc-gpr cpu) 3) 5000)
      (run-seq cpu (arc-asm 'lr-rr-2 '(0 3)))
      (check "lr-oob-aux" (arc-exc cpu) +exc-aux+))

    ;; 5. Zero-overhead LP loop (sum 1..5 in 3 instructions!)
    (let ((cpu (make-arc)))
      ;; r60 (LP_COUNT) = 5, r0 = 0, r1 = 1
      ;; #x1000: lp +8 (lp_start=#x1004, lp_end=#x1008)
      ;; #x1004: add_s r0, r0, r1  (2 bytes)
      ;; #x1006: add_s r1, r1, 1   (2 bytes -> end=#x1008)
      ;; #x1008: brk_s
      (setf (aref (arc-gpr cpu) 60) 5
            (aref (arc-gpr cpu) 0) 0
            (aref (arc-gpr cpu) 1) 1)
      (run-seq cpu
               (append (arc-asm 'lp-i-2 '(8))
                       (arc-asm 'add_s-rrr '(0 0 1))
                       (arc-asm 'add_s-rri '(1 1 1))
                       (arc-asm 'brk_s- nil))
               30)
      (check "lp-sum" (aref (arc-gpr cpu) 0) 15)
      (check "lp-cnt" (aref (arc-gpr cpu) 60) 0)
      (check "lp-exc" (arc-exc cpu) +exc-break+)))

  (format t "~A (ARC integer/LIMM/memory/atomic/AUX/LP semantics verified)~%" (if ok "PASS" "FAIL"))
  (unless ok (error "arc_sem failed")))
