;;;; rv128sem.lisp - RV128G 128-bit XLEN, LQ/SQ/LDU, ADDD/MULD/DIVD and MULH128 semantics tests.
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

    ;; 1. 128-bit shifts (>= 64), 128-bit add/sub across bit 64, LQ/SQ 128-bit memory, LD vs LDU.
    (let ((c (run-prog '((addi 1 0 1)
                         (slli 2 1 100)              ; x2 = 1 << 100
                         (addi 3 0 #x123)
                         (or 4 2 3)                  ; x4 = (1 << 100) | #x123
                         (slli 5 1 64)               ; x5 = 1 << 64
                         (add 6 4 5)                 ; x6 = (1 << 100) + (1 << 64) + #x123
                         (addi 7 0 #x200)
                         (slli 7 7 4)                ; x7 = #x2000
                         (sq 6 0 7)                  ; store 128-bit x6 at #x2000
                         (lq 8 0 7)                  ; load 128-bit back into x8
                         (addi 9 0 -1)               ; x9 = 2^128 - 1
                         (sd 9 16 7)                 ; store #xFFFFFFFFFFFFFFFF at #x2010
                         (ld 10 16 7)                ; signed LD -> 2^128 - 1!
                         (ldu 11 16 7)))))           ; unsigned LDU -> #xFFFFFFFFFFFFFFFF!
      (check "rv128-slli100" (aref (rv64-x c) 2) (ash 1 100))
      (check "rv128-sq-lq" (aref (rv64-x c) 8) (+ (ash 1 100) (ash 1 64) #x123))
      (check "rv128-ld-sext" (aref (rv64-x c) 10) (1- (ash 1 128)))
      (check "rv128-ldu-zext" (aref (rv64-x c) 11) #xFFFFFFFFFFFFFFFF))

    ;; 2. RV128I doubleword ops (addid/addd/subd/sllid/srlid/sraid) and RV128M (muld/divd/remd + 128-bit mul/mulh/mulhu/div/rem).
    (let ((c (run-prog '((addi 1 0 1)
                         (slli 1 1 63)               ; x1 = 1 << 63 (#x8000000000000000 in low64)
                         (addid 2 1 0)               ; sext64(#x8000000000000000) -> #xFFFFFFFFFFFFFFFF8000000000000000
                         (addi 3 0 -1)
                         (addd 4 1 3)                ; 64-bit: #x8000000000000000 + (-1) = #x7FFFFFFFFFFFFFFF
                         (sraid 5 2 4)               ; sext64(#xF800000000000000)
                         (addi 6 0 -100)
                         (addi 7 0 7)
                         (muld 8 6 7)                ; sext64(-700)
                         (divd 9 6 7)                ; sext64(-14)
                         (remd 10 6 7)               ; sext64(-2)
                         (divd 11 1 3)               ; INT64_MIN / -1 -> sext64(INT64_MIN)
                         ;; Full 128-bit multiply & high half: (1 << 80) * (1 << 80) = 1 << 160 -> mulh = 1 << 32!
                         (addi 12 0 1)
                         (slli 12 12 80)
                         (mulhu 13 12 12)            ; 1 << 32
                         (mulh 14 3 3)               ; (-1 * -1) >> 128 = 0
                         (div 15 6 7)                ; 128-bit -100 / 7 = -14
                         (rem 16 6 7)))))            ; 128-bit -100 % 7 = -2
      (check "rv128-addid-sext" (aref (rv64-x c) 2) (ldb (byte 128 0) (- (ash 1 63))))
      (check "rv128-addd-pos" (aref (rv64-x c) 4) #x7FFFFFFFFFFFFFFF)
      (check "rv128-sraid" (aref (rv64-x c) 5) (ldb (byte 128 0) (- (ash 1 59))))
      (check "rv128-muld" (aref (rv64-x c) 8) (ldb (byte 128 0) -700))
      (check "rv128-divd" (aref (rv64-x c) 9) (ldb (byte 128 0) -14))
      (check "rv128-remd" (aref (rv64-x c) 10) (ldb (byte 128 0) -2))
      (check "rv128-divd-ovf" (aref (rv64-x c) 11) (ldb (byte 128 0) (- (ash 1 63))))
      (check "rv128-mulhu128" (aref (rv64-x c) 13) (ash 1 32))
      (check "rv128-mulh128" (aref (rv64-x c) 14) 0)
      (check "rv128-div128" (aref (rv64-x c) 15) (ldb (byte 128 0) -14))
      (check "rv128-rem128" (aref (rv64-x c) 16) (ldb (byte 128 0) -2))))

  (format t "~A (~D checks)~%" (if ok "PASS" "FAIL") checked)
  (unless ok (error "rv128_sem failed")))
