;;;; rv32sem.lisp - RV32G 32-bit XLEN integer, M, A, F, D and Zicsr semantics tests.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.rv64)

(let ((ok t) (checked 0))
  (flet ((check (label got want)
           (incf checked)
           (unless (eql got want)
             (setq ok nil)
             (format t "FAIL ~A: got #x~X want #x~X~%" label got want)))
         (run-prog (prog &key (org #x1000) (max 100))
           (let ((cpu (make-rv64)))
             (let ((end (rv64-load-program prog org)))
               (setf (rv64-pc cpu) org)
               (rv64-run cpu end max)
               cpu))))

    ;; 1. True 32-bit wrapping, 5-bit shifts (shamt masked to 5 bits), 32-bit signed compare.
    (let ((c (run-prog '((lui 1 #x80000)             ; x1 = #x80000000 (-2^31)
                         (addi 2 0 1)                ; x2 = 1
                         (add 3 1 1)                 ; 32-bit wrap -> 0!
                         (slt 4 1 2)                 ; -2^31 < 1 -> 1
                         (sltu 5 1 2)                ; #x80000000 <u 1 -> 0
                         (srai 6 1 4)                ; #xF8000000
                         (addi 7 0 33)               ; shamt = 33 -> mod 32 = 1
                         (sll 8 2 7)))))             ; 1 << 1 = 2
      (check "rv32-add-wrap" (aref (rv64-x c) 3) 0)
      (check "rv32-slt" (aref (rv64-x c) 4) 1)
      (check "rv32-sltu" (aref (rv64-x c) 5) 0)
      (check "rv32-srai" (aref (rv64-x c) 6) #xF8000000)
      (check "rv32-sll-mod32" (aref (rv64-x c) 8) 2))

    ;; 2. RV32M 32-bit mulh/mulhu/mulhsu/div/divu/rem/remu (including INT32_MIN/-1 & div0).
    (let ((c (run-prog '((lui 1 #x80000)             ; x1 = #x80000000 (-2^31)
                         (addi 2 0 -1)               ; x2 = #xFFFFFFFF (-1)
                         (mulh 3 1 2)                ; (-2^31 * -1) >> 32 = 0
                         (mulhu 4 1 2)               ; (#x80000000 * #xFFFFFFFF) >> 32 = #x7FFFFFFF
                         (mulhsu 5 2 1)              ; (-1 * #x80000000) >> 32 = #xFFFFFFFF
                         (div 6 1 2)                 ; INT32_MIN / -1 = #x80000000
                         (div 7 1 0)                 ; div0 = #xFFFFFFFF
                         (rem 8 1 2)                 ; 0
                         (addi 9 0 -100)
                         (addi 10 0 7)
                         (div 11 9 10)               ; -14 (#xFFFFFFF2)
                         (rem 12 9 10)))))           ; -2 (#xFFFFFFFE)
      (check "rv32-mulh" (aref (rv64-x c) 3) 0)
      (check "rv32-mulhu" (aref (rv64-x c) 4) #x7FFFFFFF)
      (check "rv32-mulhsu" (aref (rv64-x c) 5) #xFFFFFFFF)
      (check "rv32-div-ovf" (aref (rv64-x c) 6) #x80000000)
      (check "rv32-div-zero" (aref (rv64-x c) 7) #xFFFFFFFF)
      (check "rv32-rem-ovf" (aref (rv64-x c) 8) 0)
      (check "rv32-div-neg" (aref (rv64-x c) 11) #xFFFFFFF2)
      (check "rv32-rem-neg" (aref (rv64-x c) 12) #xFFFFFFFE))

    ;; 3. RV32A (lr.w/sc.w/amoadd.w), RV32F/D (fcvt/fadd.d), and Zicsr.
    (let ((c (run-prog '((addi 1 0 #x200)
                         (slli 1 1 4)                ; x1 = #x2000
                         (addi 2 0 40)
                         (sw 2 0 1)
                         (lr.w 3 1 0 0)              ; x3 = 40
                         (addi 4 3 2)                ; x4 = 42
                         (sc.w 5 4 1 0 0)            ; x5 = 0 (success), mem = 42
                         (amoadd.w 6 2 1 0 0)        ; x6 = 42, mem = 82
                         (lw 7 0 1)                  ; x7 = 82
                         (fcvt.d.w 1 6 0)            ; f1 = 42.0d
                         (fcvt.d.w 2 7 0)            ; f2 = 82.0d
                         (fadd.d 3 1 2 0)            ; f3 = 124.0d
                         (fcvt.w.d 8 3 0)            ; x8 = 124
                         (csrrwi 9 3 #x05)
                         (csrrs 10 3 0)))))
      (check "rv32-lr" (aref (rv64-x c) 3) 40)
      (check "rv32-sc-ok" (aref (rv64-x c) 5) 0)
      (check "rv32-amoadd-old" (aref (rv64-x c) 6) 42)
      (check "rv32-amoadd-new" (aref (rv64-x c) 7) 82)
      (check "rv32-fadd-d" (aref (rv64-x c) 8) 124)
      (check "rv32-csr" (aref (rv64-x c) 10) #x05)))

  (format t "~A (~D checks)~%" (if ok "PASS" "FAIL") checked)
  (unless ok (error "rv32_sem failed")))
