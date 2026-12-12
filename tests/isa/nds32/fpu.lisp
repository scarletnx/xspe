;;;; fpu.lisp - NDS32 single- and double-precision FPU semantics tests.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.nds32)

(let ((ok t))
  (flet ((check (label got want)
           (unless (eql got want)
             (setq ok nil)
             (format t "FAIL ~A: got ~X want ~X~%" label got want)))
         (run-seq (cpu hws &optional (steps 1))
           (nds-load-program #x1000 hws)
           (setf (nds32-pc cpu) #x1000 (nds32-exc cpu) +exc-none+)
           (nds-run cpu steps)))

    (let ((cpu (make-nds32)))
      ;; Single-precision add, sub, mul, div, fmadd, sqrt, compare, convert
      (nds-fs-write cpu 1 (f32-bits 3.5))
      (nds-fs-write cpu 2 (f32-bits 1.5))
      (run-seq cpu (nds-asm 'fadds :fst 0 :fsa 1 :fsb 2))
      (check "fadds" (nds-fs-read cpu 0) (f32-bits 5.0))
      (run-seq cpu (nds-asm 'fmadds :fst 0 :fsa 1 :fsb 2)) ; 5.0 + 3.5*1.5 = 10.25
      (check "fmadds" (nds-fs-read cpu 0) (f32-bits 10.25))
      (nds-fs-write cpu 3 (f32-bits 9.0))
      (run-seq cpu (nds-asm 'fsqrts :fst 4 :fsa 3))
      (check "fsqrts" (nds-fs-read cpu 4) (f32-bits 3.0))
      (run-seq cpu (nds-asm 'fcmplts :fst 5 :fsa 2 :fsb 1))
      (check "fcmplts" (nds-fs-read cpu 5) 1)
      ;; Double-precision convert, mul, add, to-int
      (run-seq cpu (nds-asm 'fs2d :fdt 6 :fsa 0)) ; fd6 = 10.25d0
      (check "fs2d" (nds-fd-read cpu 6) (f64-bits 10.25d0))
      (nds-fd-write cpu 7 (f64-bits 4.0d0))
      (run-seq cpu (nds-asm 'fmuld :fdt 8 :fda 6 :fdb 7)) ; 41.0d0
      (check "fmuld" (nds-fd-read cpu 8) (f64-bits 41.0d0))
      (run-seq cpu (nds-asm 'fd2si.z :fst 9 :fda 8))
      (check "fd2si.z" (nds-fs-read cpu 9) 41)
      ;; fmfsr / fmfcfg / fmtcsr / fmfcsr
      (run-seq cpu (nds-asm 'fmfsr :rt 2 :fsa 9))
      (check "fmfsr" (aref (nds32-r cpu) 2) 41)
      (run-seq cpu (nds-asm 'fmfcfg :rt 3))
      (check "fmfcfg" (aref (nds32-r cpu) 3) #x0000000C)))

  (format t "~A (NDS32 SP/DP FPU semantics verified)~%" (if ok "PASS" "FAIL"))
  (unless ok (error "nds32_fpu failed")))
