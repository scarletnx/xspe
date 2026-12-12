;;;; sem.lisp - Fujitsu FR-V semantic tests across ALU, memory, flow, VLIW, FPU and media SIMD.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.frv)

(defun frv-expect (label got want)
  (unless (eql got want)
    (error "frv_sem ~A: got ~S (#x~X), want ~S (#x~X)" label got got want want)))

(defun run-word (cpu w)
  (with-isa (frv)
    (setf (frv-pc cpu) #x1000 (frv-exc cpu) 0)
    (set-mem 32 #x1000 (logior w #x80000000))
    (frv-step cpu)))

(defun run-sem-tests ()
  (let ((cpu (make-frv)) (checks 0))
    (flet ((chk (lbl g w) (frv-expect lbl g w) (setq checks (+ checks 1))))
      ;; 1. gr0 hardwired 0 + SETLO/SETHI/SETLOS
      (run-word cpu (frv-enc/setlos 1 0 123))
      (chk "gr0-zero" (frv-gr-read cpu 0) 0)
      (run-word cpu (frv-enc/setlo 1 1 #x5678))
      (run-word cpu (frv-enc/sethi 1 1 #x1234))
      (chk "sethi-setlo" (frv-gr-read cpu 1) #x12345678)
      (run-word cpu (frv-enc/setlos 1 2 #xFFF6)) ; -10
      (chk "setlos-neg" (frv-gr-read cpu 2) #xFFFFFFF6)

      ;; 2. Integer ALU, CC, carry, multiply, divide, scan, saturating
      (frv-gr-write cpu 3 100) (frv-gr-write cpu 4 42)
      (run-word cpu (frv-enc/addcc 1 5 3 0 4)) ; gr5 = 142, icc0 updated
      (chk "addcc" (frv-gr-read cpu 5) 142)
      (run-word cpu (frv-enc/subcc 1 6 4 0 3)) ; gr6 = 42 - 100 = -58, N=1, C=1
      (chk "subcc-n" (logand (ash (frv-icc-read cpu 0) -3) 1) 1)
      (run-word cpu (frv-enc/smul 1 7 3 4)) ; 4200
      (chk "smul" (frv-gr-read cpu 7) 4200)
      (run-word cpu (frv-enc/udiv 1 8 7 4)) ; 4200 / 42 = 100
      (chk "udiv" (frv-gr-read cpu 8) 100)
      (frv-gr-write cpu 9 #x00100000) (frv-gr-write cpu 10 1)
      (run-word cpu (frv-enc/scan 1 11 9 10)) ; bit 20 -> index 11 from MSB
      (chk "scan" (frv-gr-read cpu 11) 11)
      ;; FR400 integer MAC (IACC0) + SCUTSS
      (frv-gr-write cpu 12 1000) (frv-gr-write cpu 13 2000)
      (run-word cpu (frv-enc/smu 1 12 13))   ; IACC0 = 2,000,000
      (run-word cpu (frv-enc/smass 1 12 13)) ; IACC0 = 4,000,000
      (frv-gr-write cpu 14 0)
      (run-word cpu (frv-enc/scutss 1 15 14))
      (chk "iacc0-scutss" (frv-gr-read cpu 15) 4000000)

      ;; 3. Predicated conditional execution (CKLT + CADD + CNOT)
      ;; icc0 still has N=1, V=0 from 42 - 100 < 0 -> CKLT sets CR[0] = true (3)
      (run-word cpu (frv-enc/cklt 1 0 0)) ; cr0 = icc0.lt (true)
      (chk "cklt-cr0" (frv-cr-read cpu 0) 3)
      (frv-gr-write cpu 16 10) (frv-gr-write cpu 17 25)
      (run-word cpu (frv-enc/cadd 1 18 16 0 1 17)) ; if CR[0]==true: gr18 = 35
      (chk "cadd-t" (frv-gr-read cpu 18) 35)
      (run-word cpu (frv-enc/cadd 1 18 16 0 0 16)) ; if CR[0]==false: skipped!
      (chk "cadd-f" (frv-gr-read cpu 18) 35)

      ;; 4. Memory load/store, update, double, atomic SWAP
      (frv-gr-write cpu 20 #x2000) (frv-gr-write cpu 21 4) (frv-gr-write cpu 22 #xCAFEBABE)
      (run-word cpu (frv-enc/stu 1 22 20 21)) ; mem[#x2004] = #xCAFEBABE, gr20 = #x2004
      (chk "stu-ea" (frv-gr-read cpu 20) #x2004)
      (run-word cpu (frv-enc/ldi 1 23 20 0))
      (chk "ldi" (frv-gr-read cpu 23) #xCAFEBABE)
      (frv-gr-write cpu 24 #x11223344)
      (run-word cpu (frv-enc/swapi 1 24 20 0)) ; swap gr24 with mem[#x2004]
      (chk "swapi-reg" (frv-gr-read cpu 24) #xCAFEBABE)
      (run-word cpu (frv-enc/ldi 1 25 20 0))
      (chk "swapi-mem" (frv-gr-read cpu 25) #x11223344)

      ;; 5. SPR moves (LR, LCR), CALL, BRALR, BCTRLR
      (frv-gr-write cpu 26 #x3000)
      (run-word cpu (frv-enc/movgs 1 #x04 #x10 26)) ; SPR #x110 (LR) = #x3000
      (chk "movgs-lr" (frv-lr cpu) #x3000)
      (run-word cpu (frv-enc/movsg 1 #x04 #x10 27)) ; gr27 = LR
      (chk "movsg-lr" (frv-gr-read cpu 27) #x3000)
      (run-word cpu (frv-enc/bralr 1 0))
      (chk "bralr" (frv-pc cpu) #x3000)

      ;; 6. IEEE 754 single, dual-single SIMD and double FPU
      (frv-fr-write cpu 0 #x40400000) ; 3.0f
      (frv-fr-write cpu 1 #x40800000) ; 4.0f
      (run-word cpu (frv-enc/fadds 1 2 0 1)) ; 7.0f (#x40E00000)
      (chk "fadds" (frv-fr-read cpu 2) #x40E00000)
      (run-word cpu (frv-enc/fmuls 1 3 0 1)) ; 12.0f (#x41400000)
      (chk "fmuls" (frv-fr-read cpu 3) #x41400000)
      (run-word cpu (frv-enc/fstoi 1 4 3)) ; int(12.0f) = 12
      (chk "fstoi" (frv-fr-read cpu 4) 12)
      (run-word cpu (frv-enc/fcmps 1 0 0 1)) ; 3.0 < 4.0 -> FCC0.L=1
      (chk "fcmps" (frv-fcc-read cpu 0) 4)
      ;; Double-precision: 2.5 + 1.5 = 4.0 (#x4010000000000000)
      (frv-f64-write cpu 10 #x4004000000000000)
      (frv-f64-write cpu 12 #x3FF8000000000000)
      (run-word cpu (frv-enc/faddd 1 14 10 12))
      (chk "faddd" (frv-f64-read cpu 14) #x4010000000000000)
      ;; Dual-single SIMD: [3.0, 4.0] + [3.0, 4.0] = [6.0, 8.0]
      (run-word cpu (frv-enc/fdadds 1 6 0 0))
      (chk "fdadds-0" (frv-fr-read cpu 6) #x40C00000)
      (chk "fdadds-1" (frv-fr-read cpu 7) #x41000000)

      ;; 7. Media SIMD & 40-bit accumulators (MADDHSS, MMULHS, MMACHS, MADDACCS, MRDACC, MBTOH/MHTOB)
      (frv-fr-write cpu 20 #x00030005) ; [3, 5]
      (frv-fr-write cpu 21 #x00070004) ; [7, 4]
      (run-word cpu (frv-enc/maddhss 1 22 20 21)) ; [10, 9]
      (chk "maddhss" (frv-fr-read cpu 22) #x000A0009)
      (run-word cpu (frv-enc/mmulhs 1 0 20 21)) ; acc0 = 21, acc1 = 20
      (run-word cpu (frv-enc/mmachs 1 0 20 21)) ; acc0 = 42, acc1 = 40
      (run-word cpu (frv-enc/maddaccs 1 2 0))   ; acc2 = acc0 + acc1 = 82
      (run-word cpu (frv-enc/mrdacc 1 23 2))    ; fr23 = 82
      (chk "mmac-maddacc" (frv-fr-read cpu 23) 82)
      (frv-fr-write cpu 24 #x11223344)
      (run-word cpu (frv-enc/mbtoh 1 26 24))
      (run-word cpu (frv-enc/mhtob 1 28 26))
      (chk "mbtoh-mhtob" (frv-fr-read cpu 28) #x11223344)

      ;; 8. Multi-instruction VLIW packet (3 parallel slots: P=0, P=0, P=1)
      (with-isa (frv)
        (setf (frv-pc cpu) #x1200 (frv-exc cpu) 0)
        (set-mem 32 #x1200 (frv-enc/setlos 0 30 11))
        (set-mem 32 #x1204 (frv-enc/setlos 0 31 22))
        (set-mem 32 #x1208 (frv-enc/add 1 32 30 31)) ; end of packet
        (frv-step cpu))
      (chk "vliw-r32" (frv-gr-read cpu 32) 33)
      (chk "vliw-pc" (frv-pc cpu) #x120C)

      (format t "frv_sem checks ~D ok~%" checks))))

(run-sem-tests)
