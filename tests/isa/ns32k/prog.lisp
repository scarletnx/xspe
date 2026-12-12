;;;; prog.lisp - NS32000 concrete program evaluated by ctil and lowered to C99.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.ns32k)

(defvar *cpu* (make-ns32k-cpu))
(declaim (type ns32k-cpu *cpu*))

(defun prog-poke (addr b)
  (declare (type (unsigned-byte 32) addr) (type (unsigned-byte 8) b))
  (ns32k-w8 *cpu* addr b)
  (n32 (+ addr 1)))

(defun run-ns32k-prog ()
  "Compute Fibonacci(10) = 55 in R0 and sum(1..10) = 55 in R2 on NS32532"
  (ns32k-reset *cpu* #x100 #xE00)
  ;; Hand-assembled machine bytes for:
  ;;   0x100: movqd 0, r0          ; 5F 00          (r0 = a = 0)
  ;;   0x102: movqd 1, r1          ; DF 08          (r1 = b = 1)
  ;;   0x104: movqd 0, r2          ; 5F 10          (r2 = sum = 0)
  ;;   0x106: movqd 7, r3          ; DF 1B          (r3 = 7)
  ;;   0x108: addqd 3, r3          ; 8F 19          (r3 = 10)
  ;; loop (0x10A):
  ;;   0x10A: addd r3, r2          ; 83 18          (r2 += r3)
  ;;   0x10C: movd r0, r4          ; 17 01          (r4 = a)
  ;;   0x10E: addd r1, r4          ; 03 09          (r4 = a + b)
  ;;   0x110: movd r1, r0          ; 17 08          (a = b)
  ;;   0x112: movd r4, r1          ; 57 20          (b = a + b)
  ;;   0x114: acbd -1, r3, loop    ; CF 1F 76       (r3 -= 1; branch -10 -> 0x10A if != 0)
  ;;   0x117: wait                 ; B2
  (let ((p #x100))
    (declare (type (unsigned-byte 32) p))
    ;; movqd 0, r0: seed=#x5F (7b), q=0, g1=0 -> 00000 0000 1011111 = #x005F
    (setq p (prog-poke p #x5F)) (setq p (prog-poke p #x00))
    ;; movqd 1, r1: seed=#x5F, q=1, g1=1 -> 00001 0001 1011111 = #x08DF
    (setq p (prog-poke p #xDF)) (setq p (prog-poke p #x08))
    ;; movqd 0, r2: seed=#x5F, q=0, g1=2 -> 00010 0000 1011111 = #x105F
    (setq p (prog-poke p #x5F)) (setq p (prog-poke p #x10))
    ;; movqd 7, r3: seed=#x5F, q=7, g1=3 -> 00011 0111 1011111 = #x1BDF
    (setq p (prog-poke p #xDF)) (setq p (prog-poke p #x1B))
    ;; addqd 3, r3: seed=#x0F, q=3, g1=3 -> 00011 0011 0001111 = #x198F
    (setq p (prog-poke p #x8F)) (setq p (prog-poke p #x19))
    ;; addd r3, r2: seed=#x03, g2=2, g1=3 -> 00011 00010 000011 = #x1883
    (setq p (prog-poke p #x83)) (setq p (prog-poke p #x18))
    ;; movd r0, r4: seed=#x17, g2=4, g1=0 -> 00000 00100 010111 = #x0117
    (setq p (prog-poke p #x17)) (setq p (prog-poke p #x01))
    ;; addd r1, r4: seed=#x03, g2=4, g1=1 -> 00001 00100 000011 = #x0903
    (setq p (prog-poke p #x03)) (setq p (prog-poke p #x09))
    ;; movd r1, r0: seed=#x17, g2=0, g1=1 -> 00001 00000 010111 = #x0817
    (setq p (prog-poke p #x17)) (setq p (prog-poke p #x08))
    ;; movd r4, r1: seed=#x17, g2=1, g1=4 -> 00100 00001 010111 = #x2057
    (setq p (prog-poke p #x57)) (setq p (prog-poke p #x20))
    ;; acbd -1, r3, -10: seed=#x4F, q=15, g1=3 -> 00011 1111 1001111 = #x1FCF; disp=-10 = #x76
    (setq p (prog-poke p #xCF)) (setq p (prog-poke p #x1F)) (setq p (prog-poke p #x76))
    ;; wait: #xB2
    (setq p (prog-poke p #xB2)))
  (let ((steps (ns32532-run *cpu* 200)))
    (host-write-string "fib10=") (host-write-hex (aref (ns32k-r *cpu*) 0) 8)
    (host-write-string " sum10=") (host-write-hex (aref (ns32k-r *cpu*) 2) 8)
    (host-write-string " steps=") (host-write-hex steps 8)
    (host-newline))
  0)

(define-entry main "main" ()
  (run-ns32k-prog)
  0)
