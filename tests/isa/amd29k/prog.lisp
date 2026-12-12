;;;; prog.lisp - Am29050 concrete program evaluated by ctil and lowered to C99.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.amd29k)

(defvar *cpu* (make-a29k-cpu))
(declaim (type a29k-cpu *cpu*))

(defun prog-poke32 (addr w)
  (declare (type (unsigned-byte 32) addr w))
  (a29k-w32 *cpu* addr w)
  (m32 (+ addr 4)))

(defun run-amd29k-prog ()
  "Compute Fibonacci(10) = 55 in gr96 and sum(1..10) = 55 in gr98 on Am29050"
  (a29k-reset *cpu* #x100 #x200)
  ;; Hand-encoded big-endian 32-bit Am29050 instructions:
  ;;   0x100: const gr96, 0          ; 03 00 60 00  (a = 0)
  ;;   0x104: const gr97, 1          ; 03 00 61 01  (b = 1)
  ;;   0x108: const gr98, 0          ; 03 00 62 00  (sum = 0)
  ;;   0x10C: const gr99, 10         ; 03 00 63 0A  (n = 10)
  ;; loop (0x110):
  ;;   0x110: add gr98, gr98, gr99   ; 14 62 62 63  (sum += n)
  ;;   0x114: add gr100, gr96, gr97  ; 14 64 60 61  (t = a + b)
  ;;   0x118: add.i gr96, gr97, 0    ; 15 60 61 00  (a = b)
  ;;   0x11C: add.i gr97, gr100, 0   ; 15 61 64 00  (b = t)
  ;;   0x120: sub.i gr99, gr99, 1    ; 25 63 63 01  (n -= 1)
  ;;   0x124: cpgt.i gr101, gr99, 0  ; 49 65 63 00  (gr101 = (n > 0))
  ;;   0x128: jmpt gr101, loop       ; AC FF 65 FA  (rel = -6 words = #xFFFA -> 0x110)
  ;;   0x12C: nop (delay slot)       ; 70 40 01 01
  ;;   0x130: halt                   ; 89 00 00 00
  (let ((p #x100))
    (declare (type (unsigned-byte 32) p))
    (setq p (prog-poke32 p #x03006000))
    (setq p (prog-poke32 p #x03006101))
    (setq p (prog-poke32 p #x03006200))
    (setq p (prog-poke32 p #x0300630A))
    (setq p (prog-poke32 p #x14626263))
    (setq p (prog-poke32 p #x14646061))
    (setq p (prog-poke32 p #x15606100))
    (setq p (prog-poke32 p #x15616400))
    (setq p (prog-poke32 p #x25636301))
    (setq p (prog-poke32 p #x49656300))
    (setq p (prog-poke32 p #xACFF65FA))
    (setq p (prog-poke32 p #x70400101))
    (setq p (prog-poke32 p #x89000000)))
  (let ((steps (am29050-run *cpu* 200)))
    (host-write-string "fib10=") (host-write-hex (a29k-read-reg *cpu* 96) 8)
    (host-write-string " sum10=") (host-write-hex (a29k-read-reg *cpu* 98) 8)
    (host-write-string " steps=") (host-write-hex steps 8)
    (host-newline))
  0)

(define-entry main "main" ()
  (run-amd29k-prog)
  0)
