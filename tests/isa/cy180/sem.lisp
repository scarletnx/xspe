;;;; sem.lisp - CDC Cyber 180 concrete semantics tests (ALU, PVA, memory, float, branches, exchange/trap).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.cy180)

(defun check (label got want)
  (if (= got want)
      (format t "ok ~A~%" label)
      (format t "FAIL ~A: got ~X want ~X~%" label got want)))

(let ((cpu (make-cy180)))
  ;; 1. 64-bit integer arithmetic & flags
  (cy180-reset cpu #x1000)
  (setf (aref (cy180-x cpu) 1) 100
        (aref (cy180-x cpu) 2) 25)
  (cy180-execute cpu (cy180-enc/addx 1 2))
  (check "addx" (aref (cy180-x cpu) 1) 125)
  (cy180-execute cpu (cy180-enc/subx 1 2))
  (check "subx" (aref (cy180-x cpu) 1) 100)
  (cy180-execute cpu (cy180-enc/mulx 1 2))
  (check "mulx" (aref (cy180-x cpu) 1) 2500)
  (cy180-execute cpu (cy180-enc/divx 1 2))
  (check "divx" (aref (cy180-x cpu) 1) 100)
  (setf (aref (cy180-x cpu) 3) 7)
  (cy180-execute cpu (cy180-enc/remx 1 3))
  (check "remx" (aref (cy180-x cpu) 1) 2)
  ;; Divide by zero raises :div-zero
  (setf (aref (cy180-x cpu) 4) 0)
  (cy180-execute cpu (cy180-enc/divx 1 4))
  (check "div0" (cy180-exc cpu) +exc-div-zero+)
  (setf (cy180-exc cpu) 0)

  ;; 2. 48-bit PVA construction and segment-local offset wrap
  (cy180-execute cpu (cy180-enc/mkpva 1 3 #x042))
  (check "mkpva" (aref (cy180-a cpu) 1) (cy180-make-pva 3 #x042 0))
  (cy180-execute cpu (cy180-enc/addai 2 1 #xFFFC)) ; -4 wraps within segment 0x042
  (check "pva-wrap" (aref (cy180-a cpu) 2) (cy180-make-pva 3 #x042 #xFFFFFFFC))
  (cy180-execute cpu (cy180-enc/suba 1 2))
  (check "suba" (aref (cy180-x cpu) 1) 4)

  ;; 3. Logical, shift, rotate, popcnt, clz
  (setf (aref (cy180-x cpu) 6) #x0123456789ABCDEF
        (aref (cy180-x cpu) 7) 8)
  (cy180-execute cpu (cy180-enc/rotx 6 7))
  (check "rotx" (aref (cy180-x cpu) 6) #x23456789ABCDEF01)
  (cy180-execute cpu (cy180-enc/popx 8 6))
  (check "popx" (aref (cy180-x cpu) 8) 32)
  (setf (aref (cy180-x cpu) 9) #x0000800000000000)
  (cy180-execute cpu (cy180-enc/clzx 10 9))
  (check "clzx" (aref (cy180-x cpu) 10) 16)

  ;; 4. Big-endian memory loads/stores (byte, halfword, word, 64-bit, 48-bit pointer)
  (setf (aref (cy180-a cpu) 3) (cy180-make-pva 1 0 #x2000)
        (aref (cy180-x cpu) 11) #x1122334455667788)
  (cy180-execute cpu (cy180-enc/sx 11 3))
  (cy180-execute cpu (cy180-enc/lbyt 12 3))
  (check "be-byte0" (aref (cy180-x cpu) 12) #x11)
  (cy180-execute cpu (cy180-enc/lbytd 12 3 7))
  (check "be-byte7" (aref (cy180-x cpu) 12) #x88)
  (cy180-execute cpu (cy180-enc/lhlf 12 3))
  (check "be-half0" (aref (cy180-x cpu) 12) #x1122)
  (cy180-execute cpu (cy180-enc/lwrdd 12 3 4))
  (check "be-word4" (aref (cy180-x cpu) 12) #x55667788)
  (cy180-execute cpu (cy180-enc/lxd 13 3 0))
  (check "be-x64" (aref (cy180-x cpu) 13) #x1122334455667788)
  ;; 48-bit pointer store/load
  (setf (aref (cy180-a cpu) 4) (cy180-make-pva 5 #x123 #x00004560))
  (cy180-execute cpu (cy180-enc/sad 4 3 16))
  (cy180-execute cpu (cy180-enc/lad 5 3 16))
  (check "pva-mem" (aref (cy180-a cpu) 5) (cy180-make-pva 5 #x123 #x00004560))

  ;; 5. IEEE binary64 floating-point core ops
  (setf (aref (cy180-x cpu) 1) 42
        (aref (cy180-x cpu) 2) 3)
  (cy180-execute cpu (cy180-enc/cvtif 3 1))
  (cy180-execute cpu (cy180-enc/cvtif 4 2))
  (cy180-execute cpu (cy180-enc/mulfl 3 4)) ; 126.0
  (cy180-execute cpu (cy180-enc/addfl 3 4)) ; 129.0
  (cy180-execute cpu (cy180-enc/divfl 3 4)) ; 43.0
  (cy180-execute cpu (cy180-enc/cvtfi 5 3))
  (check "fp64" (aref (cy180-x cpu) 5) 43)

  ;; 6. Syscall trap and dual-state Exchange
  (setf (cy180-np cpu) (cy180-make-pva 1 0 #x1004))
  (cy180-execute cpu (cy180-enc/sysc 2 5))
  (check "sysc-exc" (cy180-exc cpu) +exc-trap+)
  (check "sysc-code" (cy180-exc-code cpu) #x25)
  (setf (cy180-exc cpu) 0)
  (setf (aref (cy180-a cpu) 7) (cy180-make-pva 1 #x00A #x00000100))
  (cy180-execute cpu (cy180-enc/exch 15 7))
  (check "exch-exc" (cy180-exc cpu) +exc-exchange+)
  (check "exch-170" (cy180-state170 cpu) 1)
  (check "exch-tpva" (cy180-tpva cpu) (cy180-make-pva 1 #x00A #x00000100)))
