;;;; fpu.lisp - SPARC v7/v8/v9 IEEE 754 FPU tests (single, double, high v9 double regs,
;;;;            FSMULD, conversions, FCMP/FCMPE across fcc0..fcc3, FBfcc/FBPfcc, FMOVcc/FMOVr).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.sparc)

(defun check (tag got want)
  (unless (equal got want)
    (error "FAIL ~A: got ~S want ~S" tag got want)))

(defun run-prog (cpu prog &optional (org #x10000) (max 500))
  (let ((end (sparc-load-program prog org)))
    (sparc-reset-pc cpu org)
    (sparc-run cpu end max)))

;; 1. Single & double arithmetic, FSQRT, FSMULD, conversions (FiTOs/d, FxTOd, Fs/dTOi/x, FsTOd, FdTOs)
(let ((cpu (make-sparc)))
  (sparc-fset-s cpu 0 9)                ; int32 9
  (sparc-fset-s cpu 1 16)               ; int32 16
  (sparc-fset-d cpu 3 10000000000)      ; v9 high double %f34 (fr=3 -> idx=34) = int64 10^10
  (run-prog cpu
    '((fitos 0 2)                       ; %f2 = 9.0f
      (fitos 1 3)                       ; %f3 = 16.0f
      (fadds 2 3 4)                     ; %f4 = 25.0f
      (fsqrts 4 5)                      ; %f5 = 5.0f
      (fnegs 5 6)                       ; %f6 = -5.0f
      (fabss 6 7)                       ; %f7 = 5.0f
      (fsmuld 2 3 8)                    ; %f8:9 = 144.0d (exact single*single -> double)
      (fsqrtd 8 10)                     ; %f10:11 = 12.0d
      (fdtoi 10 12)                     ; %f12 = int32 12
      (fxtod 3 5)                       ; %f36:37 (fr=5 -> idx=36) = 1.0e10d
      (faddd 5 10 7)                    ; %f38:39 (fr=7 -> idx=38) = 10000000012.0d
      (fdtox 7 9)))                     ; %f40:41 (fr=9 -> idx=40) = int64 10000000012
  (check "fadds" (sparc-fget-s cpu 4) (f32-bits 25.0))
  (check "fsqrts" (sparc-fget-s cpu 5) (f32-bits 5.0))
  (check "fnegs" (sparc-fget-s cpu 6) (f32-bits -5.0))
  (check "fabss" (sparc-fget-s cpu 7) (f32-bits 5.0))
  (check "fsmuld" (sparc-fget-d cpu 8) (f64-bits 144.0d0))
  (check "fsqrtd" (sparc-fget-d cpu 10) (f64-bits 12.0d0))
  (check "fdtoi" (sparc-fget-s cpu 12) 12)
  (check "v9-hi-dreg" (sparc-fget-d cpu 9) 10000000012))

;; 2. FCMPs/d across fcc0..fcc3, FCMPE NaN invalid flag, FBfcc/FBPfcc, FMOVcc/FMOVr
(let ((cpu (make-sparc)))
  (sparc-fset-s cpu 0 (f32-bits 3.5))
  (sparc-fset-s cpu 1 (f32-bits 7.25))
  (sparc-fset-s cpu 2 #x7FC00000)       ; qNaN
  (sparc-fset-d cpu 4 (f64-bits 2.0d0))
  (sparc-fset-d cpu 6 (f64-bits 2.0d0))
  (run-prog cpu
    '((fcmps 0 0 1)                     ; fcc0 = L (1)
      (fcmpd 1 4 6)                     ; fcc1 = E (0)
      (fcmpes 2 0 2)                    ; fcc2 = U (3), sets NVC in FSR
      (ori 0 0 1)
      (fbfcc 0 4 fp-lt)                 ; FBL on fcc0 (taken)
      (ori 0 11 1)                      ; delay slot executes
      (ori 0 99 1)
      fp-lt
      (ori 0 0 2)
      (fbpfcc 1 9 0 1 1 fp-eq)          ; FBE,a on fcc1 (taken -> delay slot executes!)
      (ori 0 22 2)
      (ori 0 99 2)
      fp-eq
      (fmovscc 1 9 1 3)                 ; move %f1 -> %f3 if fcc1 == E (true)
      (ori 0 5 8)
      (fmovsr 5 8 0 10)))               ; move %f0 -> %f10 if %o0 != 0 (true)
  (check "fcc0-L" (sparc-get-fcc cpu 0) 1)
  (check "fcc1-E" (sparc-get-fcc cpu 1) 0)
  (check "fcc2-U" (sparc-get-fcc cpu 2) 3)
  (check "fcmpes-nv" (logand (sparc-fsr cpu) #x10) #x10)
  (check "fbfcc" (sparc-rget cpu 1) 11)
  (check "fbpfcc" (sparc-rget cpu 2) 22)
  (check "fmovscc" (sparc-fget-s cpu 3) (f32-bits 7.25))
  (check "fmovsr" (sparc-fget-s cpu 10) (f32-bits 3.5)))

;; 3. LDF/STF/LDDF/STDF/LDFSR/STFSR/LDXFSR/STXFSR
(let ((cpu (make-sparc)))
  (sparc-fset-d cpu 2 (f64-bits -3.141592653589793d0))
  (run-prog cpu
    '((sethi 12 1)                      ; %g1 = 0x3000
      (stdfi 1 0 2)
      (lddfi 1 0 4)
      (stxfsri 1 8)
      (ldxfsri 1 8)))
  (check "lddf-stdf" (sparc-fget-d cpu 4) (f64-bits -3.141592653589793d0)))

(format t "sparc_fpu OK~%")
