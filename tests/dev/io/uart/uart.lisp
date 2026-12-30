;;;; uart.lisp - tests of the 16550 UART (src/dev/io/uart): defaults, :stride, and :console drain.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :dev.io.uart)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defun run-uart-tests ()
  ;; 1. Default (:stride 1, :console 0): reset, DLAB, THR/UART-TAKE-SENT, IER/IIR/OUT2, RX FIFO, loopback
  (let ((u (make-uart)))
    (uart-reset u)
    (check "default reset state"
           (list (uart-read u 5) (uart-read u 2) (uart-line u) (uart-take-sent u) (uart-stride u) (uart-console u))
           '(#x60 1 0 0 1 0))
    (uart-write u 3 #x80)
    (uart-write u 0 #x0C)
    (uart-write u 1 #x01)
    (check "DLAB divisor latch at 0 and 1" (list (uart-read u 0) (uart-read u 1)) '(#x0C #x01))
    (uart-write u 3 #x03)
    (uart-write u 0 65)
    (check "THR write holds sent byte until UART-TAKE-SENT"
           (list (uart-chars u) (uart-take-sent u) (uart-take-sent u))
           '(1 321 0))
    (uart-write u 4 #x08)
    (uart-write u 1 #x02)
    (check "IER THRI with OUT2 raises line and reports IIR 2"
           (list (uart-line u) (uart-read u 2) (uart-line u))
           '(1 2 0))
    (uart-receive u #x34)
    (uart-receive u #x56)
    (check "RX FIFO ready and drains in order"
           (list (uart-read u 5) (uart-read u 0) (uart-read u 0) (uart-read u 5))
           '(#x61 #x34 #x56 #x60))
    (uart-write u 4 #x10)
    (uart-write u 0 #x5A)
    (check "loopback routes THR to RBR without UART-TAKE-SENT"
           (list (uart-take-sent u) (uart-chars u) (uart-read u 0))
           '(0 1 #x5A)))

  ;; 2. :stride 4, :console 0 (32-bit aligned MMIO boards)
  (let ((u (make-uart :stride 4)))
    (uart-reset u)
    (uart-write u #x1C #xA5)
    (check "stride 4 SCR at +1Ch and LSR at +14h"
           (list (uart-read u #x1C) (uart-read u #x14))
           '(#xA5 #x60))
    (uart-write u #x0C #x80)
    (uart-write u #x00 #x33)
    (uart-write u #x04 #x02)
    (check "stride 4 DLAB DLL/DLM at +00h/+04h"
           (list (uart-read u #x00) (uart-read u #x04))
           '(#x33 #x02))
    (uart-write u #x0C #x03)
    (uart-write u #x00 #x42)
    (check "stride 4 THR at +00h queues sent byte"
           (list (uart-take-sent u) (uart-take-sent u))
           '(322 0)))

  ;; 3. :stride 8, :console 1 (Malta CBUS stride 8 + console drain in device)
  (let ((u (make-uart :stride 8 :console 1)))
    (uart-reset u)
    (uart-write u #x38 #x5A)
    (check "stride 8 SCR at +38h preserves config across reset"
           (list (uart-read u #x38) (uart-stride u) (uart-console u))
           '(#x5A 8 1))
    (uart-write u #x00 79)
    (uart-write u #x00 75)
    (uart-write u #x00 10)
    (check "console drain empties sent and increments uart-chars"
           (list (uart-take-sent u) (uart-chars u))
           '(0 3))
    (uart-write u #x20 #x10)
    (uart-write u #x00 #x77)
    (check "console mode still skips console in loopback"
           (list (uart-chars u) (uart-read u #x00))
           '(3 #x77))))

(run-uart-tests)
