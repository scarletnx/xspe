;;;; vec.lisp - CDC Cyber 200 / Model 205 memory-to-memory vector & control-vector tests.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.cy200)

(defun check (label got want)
  (if (= got want)
      (format t "ok ~A~%" label)
      (format t "FAIL ~A: got ~X want ~X~%" label got want)))

(let ((cpu (make-cy200))
      (ba (* #x4000 8))   ; Vec A: 6 x 64-bit words
      (bb (* #x4100 8))   ; Vec B: 6 x 64-bit words
      (bc (* #x4200 8))   ; Vec C: 6 x 64-bit words
      (bz (* #x4300 8))   ; Control bit vector Z
      (bi (* #x4400 8))   ; Index vector I
      (bd (* #x4500 8)))  ; Destination / Compress / Scatter buffer D
  (cy200-reset cpu 0)

  ;; Populate A = [10, 20, 30, 40, 50, 60], B = [25, 15, 30, 5, 100, 12], C = [999; 6]
  (let ((av #(10 20 30 40 50 60))
        (bv #(25 15 30 5 100 12)))
    (dotimes (i 6)
      (cy200-write-64 cpu (+ ba (* i 64)) (aref av i))
      (cy200-write-64 cpu (+ bb (* i 64)) (aref bv i))
      (cy200-write-64 cpu (+ bc (* i 64)) 999)))

  ;; Descriptors: R1=A(6), R2=B(6), R3=C(6), R4=Z(6)
  (setf (aref (cy200-r cpu) 1) (cy200-make-desc 6 ba)
        (aref (cy200-r cpu) 2) (cy200-make-desc 6 bb)
        (aref (cy200-r cpu) 3) (cy200-make-desc 6 bc)
        (aref (cy200-r cpu) 4) (cy200-make-desc 6 bz))

  ;; 1. VCMP (GT: rel=4 -> g = 4<<5 = #x80): Z[i] = (A[i] > B[i]) -> [0, 1, 0, 1, 0, 1]
  (cy200-execute cpu (cy200-enc/vcmp #x80 0 1 0 2 0 4))
  (check "vcmp0" (cy200-read-bit cpu (+ bz 0)) 0)
  (check "vcmp1" (cy200-read-bit cpu (+ bz 1)) 1)
  (check "vcmp2" (cy200-read-bit cpu (+ bz 2)) 0)
  (check "vcmp3" (cy200-read-bit cpu (+ bz 3)) 1)
  (check "vcmp4" (cy200-read-bit cpu (+ bz 4)) 0)
  (check "vcmp5" (cy200-read-bit cpu (+ bz 5)) 1)

  ;; 2. Control-vector masked VADD (store where Z[i]==1 -> indices 1,3,5 get A+B; indices 0,2,4 stay 999!)
  (cy200-execute cpu (cy200-enc/vadd +vg-mask+ 0 1 0 2 4 3))
  (check "mvadd0" (cy200-read-64 cpu (+ bc (* 0 64))) 999)
  (check "mvadd1" (cy200-read-64 cpu (+ bc (* 1 64))) 35)
  (check "mvadd2" (cy200-read-64 cpu (+ bc (* 2 64))) 999)
  (check "mvadd3" (cy200-read-64 cpu (+ bc (* 3 64))) 45)
  (check "mvadd4" (cy200-read-64 cpu (+ bc (* 4 64))) 999)
  (check "mvadd5" (cy200-read-64 cpu (+ bc (* 5 64))) 72)

  ;; 3. Masked VSUB store-on-zero (+vg-mask+ | +vg-mask-zero+): updates indices 0,2,4 with B-A!
  (cy200-execute cpu (cy200-enc/vsub (logior +vg-mask+ +vg-mask-zero+) 0 2 0 1 4 3))
  (check "mvsub0" (cy200-read-64 cpu (+ bc (* 0 64))) 15)
  (check "mvsub1" (cy200-read-64 cpu (+ bc (* 1 64))) 35)
  (check "mvsub2" (cy200-read-64 cpu (+ bc (* 2 64))) 0)
  (check "mvsub4" (cy200-read-64 cpu (+ bc (* 4 64))) 50)

  ;; 4. VCOMP (sparse vector compress): packs A[1]=20, A[3]=40, A[5]=60 into D[0..2], count=3 -> R10
  (setf (aref (cy200-r cpu) 5) (cy200-make-desc 6 bd))
  (cy200-execute cpu (cy200-enc/vcomp 0 0 1 10 0 4 5))
  (check "vcomp-cnt" (aref (cy200-r cpu) 10) 3)
  (check "vcomp0" (cy200-read-64 cpu (+ bd (* 0 64))) 20)
  (check "vcomp1" (cy200-read-64 cpu (+ bd (* 1 64))) 40)
  (check "vcomp2" (cy200-read-64 cpu (+ bd (* 2 64))) 60)

  ;; 5. VGATH (gather A[I[i]] where I = [5, 0, 3, 2])
  (let ((iv #(5 0 3 2)))
    (dotimes (i 4) (cy200-write-64 cpu (+ bi (* i 64)) (aref iv i))))
  (setf (aref (cy200-r cpu) 6) (cy200-make-desc 4 bi)
        (aref (cy200-r cpu) 7) (cy200-make-desc 4 bd))
  (cy200-execute cpu (cy200-enc/vgath 0 0 1 0 6 0 7))
  (check "vgath0" (cy200-read-64 cpu (+ bd (* 0 64))) 60)
  (check "vgath1" (cy200-read-64 cpu (+ bd (* 1 64))) 10)
  (check "vgath2" (cy200-read-64 cpu (+ bd (* 2 64))) 40)
  (check "vgath3" (cy200-read-64 cpu (+ bd (* 3 64))) 30)

  ;; 6. VSCAT with DUPLICATE target indices [1, 2, 1, 2] proving strict sequential store order!
  ;;    A[0..3] = [10, 20, 30, 40]: i=2 (30) overwrites i=0 (10) at D[1]; i=3 (40) overwrites i=1 (20) at D[2]!
  (let ((sv #(1 2 1 2)))
    (dotimes (i 4) (cy200-write-64 cpu (+ bi (* i 64)) (aref sv i))))
  (setf (aref (cy200-r cpu) 8) (cy200-make-desc 4 ba))
  (cy200-execute cpu (cy200-enc/vscat 0 0 8 0 6 0 7))
  (check "vscat-ord1" (cy200-read-64 cpu (+ bd (* 1 64))) 30)
  (check "vscat-ord2" (cy200-read-64 cpu (+ bd (* 2 64))) 40)

  ;; 7. VSUM masked sum reduction of A where Z==1: 20 + 40 + 60 = 120 -> R11
  (cy200-execute cpu (cy200-enc/vsum +vg-mask+ 0 1 0 0 4 11))
  (check "vsum-masked" (aref (cy200-r cpu) 11) 120)

  ;; 8. Floating-point vector VFADD with scalar broadcast (+vg-bcast-b+): [1.0, 2.0, 3.0, 4.0] + 10.0
  (let ((f1 (f64-bits 1d0)) (f2 (f64-bits 2d0)) (f3 (f64-bits 3d0)) (f4 (f64-bits 4d0))
        (f10 (f64-bits 10d0)))
    (cy200-write-64 cpu (+ ba (* 0 64)) f1)
    (cy200-write-64 cpu (+ ba (* 1 64)) f2)
    (cy200-write-64 cpu (+ ba (* 2 64)) f3)
    (cy200-write-64 cpu (+ ba (* 3 64)) f4)
    (setf (aref (cy200-r cpu) 12) f10
          (aref (cy200-r cpu) 13) (cy200-make-desc 4 ba)
          (aref (cy200-r cpu) 14) (cy200-make-desc 4 bd))
    (cy200-execute cpu (cy200-enc/vfadd +vg-bcast-b+ 0 13 0 12 0 14))
    (check "vfadd0" (cy200-read-64 cpu (+ bd (* 0 64))) (f64-bits 11d0))
    (check "vfadd3" (cy200-read-64 cpu (+ bd (* 3 64))) (f64-bits 14d0))))
