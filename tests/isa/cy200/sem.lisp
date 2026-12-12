;;;; sem.lisp - CDC Cyber 200 / Model 205 scalar semantics tests (R0=0, 256 regs, ALU, float, bit memory, EXJ).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.cy200)

(defun check (label got want)
  (if (= got want)
      (format t "ok ~A~%" label)
      (format t "FAIL ~A: got ~X want ~X~%" label got want)))

(let ((cpu (make-cy200)))
  (cy200-reset cpu #x10000)

  ;; 1. R0 hardwired zero and 256-register addressing (R200, R254, R255)
  (cy200-execute cpu (cy200-enc/ent 0 123))
  (check "r0-zero" (aref (cy200-r cpu) 0) 0)
  (cy200-execute cpu (cy200-enc/ent 200 1000))
  (cy200-execute cpu (cy200-enc/ent 254 250))
  (cy200-execute cpu (cy200-enc/add64 200 254 255))
  (check "r255-add" (aref (cy200-r cpu) 255) 1250)
  (cy200-execute cpu (cy200-enc/sub64 255 254 255))
  (check "sub64" (aref (cy200-r cpu) 255) 1000)
  (cy200-execute cpu (cy200-enc/mul64 200 254 255))
  (check "mul64" (aref (cy200-r cpu) 255) 250000)
  (cy200-execute cpu (cy200-enc/div64 255 254 255))
  (check "div64" (aref (cy200-r cpu) 255) 1000)
  (cy200-execute cpu (cy200-enc/div64 255 0 255))
  (check "div0" (cy200-exc cpu) +exc-div-zero+)
  (setf (cy200-exc cpu) 0)

  ;; 2. 32-bit halfword arithmetic sign-extension
  (cy200-execute cpu (cy200-enc/ent 10 #xFFFB)) ; -5
  (cy200-execute cpu (cy200-enc/ent 11 7))
  (cy200-execute cpu (cy200-enc/mul32 10 11 12))
  (check "mul32-neg" (aref (cy200-r cpu) 12) (wrap 64 -35))

  ;; 3. Logical, shift, popcnt, clz
  (setf (aref (cy200-r cpu) 20) #xF00000000000000F
        (aref (cy200-r cpu) 21) 4)
  (cy200-execute cpu (cy200-enc/pop64 20 0 22))
  (check "pop64" (aref (cy200-r cpu) 22) 8)
  (cy200-execute cpu (cy200-enc/shr64 20 21 23))
  (cy200-execute cpu (cy200-enc/clz64 23 0 24))
  (check "clz64" (aref (cy200-r cpu) 24) 4)

  ;; 4. Bit-addressed memory: 64-bit word, 32-bit halfword, byte, and big-endian single bit!
  ;;    Byte address 0x2000 = bit address 0x10000
  (setf (aref (cy200-r cpu) 30) (* #x2000 8)
        (aref (cy200-r cpu) 31) #xA1B2C3D4E5F60718)
  (cy200-execute cpu (cy200-enc/st64 30 0 31))
  (cy200-execute cpu (cy200-enc/ld64 30 0 32))
  (check "ld64" (aref (cy200-r cpu) 32) #xA1B2C3D4E5F60718)
  (cy200-execute cpu (cy200-enc/ldb 30 0 33))
  (check "ldb0" (aref (cy200-r cpu) 33) #xA1)
  ;; Bit 0 of 0xA1 (10100001) is 1, bit 1 is 0, bit 2 is 1, bit 7 is 1
  (setf (aref (cy200-r cpu) 34) 0
        (aref (cy200-r cpu) 35) 1
        (aref (cy200-r cpu) 36) 2
        (aref (cy200-r cpu) 37) 7)
  (cy200-execute cpu (cy200-enc/ldbit 30 34 40))
  (cy200-execute cpu (cy200-enc/ldbit 30 35 41))
  (cy200-execute cpu (cy200-enc/ldbit 30 36 42))
  (cy200-execute cpu (cy200-enc/ldbit 30 37 43))
  (check "bit0" (aref (cy200-r cpu) 40) 1)
  (check "bit1" (aref (cy200-r cpu) 41) 0)
  (check "bit2" (aref (cy200-r cpu) 42) 1)
  (check "bit7" (aref (cy200-r cpu) 43) 1)
  ;; Flip bit 1 to 1 -> byte 0xA1 becomes 0xE1
  (setf (aref (cy200-r cpu) 44) 1)
  (cy200-execute cpu (cy200-enc/stbit 30 35 44))
  (cy200-execute cpu (cy200-enc/ldb 30 0 45))
  (check "stbit1" (aref (cy200-r cpu) 45) #xE1)

  ;; 5. Scalar binary64 float
  (cy200-execute cpu (cy200-enc/ent 50 15))
  (cy200-execute cpu (cy200-enc/ent 51 4))
  (cy200-execute cpu (cy200-enc/fcvtif 50 0 52))
  (cy200-execute cpu (cy200-enc/fcvtif 51 0 53))
  (cy200-execute cpu (cy200-enc/fmul64 52 53 54)) ; 60.0
  (cy200-execute cpu (cy200-enc/fadd64 54 53 54)) ; 64.0
  (cy200-execute cpu (cy200-enc/fcvtfi 54 0 55))
  (check "fp64" (aref (cy200-r cpu) 55) 64)

  ;; 6. EXJ monitor exchange
  (setf (cy200-np cpu) #x10020
        (aref (cy200-r cpu) 60) #x20000)
  (cy200-execute cpu (cy200-enc/exj 7 60 61))
  (check "exj-exc" (cy200-exc cpu) +exc-exchange+)
  (check "exj-code" (cy200-exc-code cpu) 7)
  (check "exj-link" (aref (cy200-r cpu) 61) #x10020))
