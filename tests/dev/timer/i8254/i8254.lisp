;;;; i8254.lisp - tests of what PC firmware asks of the 8254 (GATE, BCD, one-shot), the 8259A (special mask, a request withdrawn) and the MC146818 (UIP).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :test.i8254 (:use :cl :core :lib :dev.timer.i8254 :dev.irq.i8259 :dev.timer.rtc))
(in-package :test.i8254)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

;; ---- 8254: counter 2 as port 61h gates it ----
(defvar *p* (make-i8254))
(defun count2 (now) (i8254-write *p* 3 #x80 now) (let ((l (i8254-read *p* 2 now))) (+ l (* 256 (i8254-read *p* 2 now)))))
(defun start2 (mode n now)
  (i8254-write *p* 3 (logior #xB0 mode) now) (i8254-write *p* 2 (mod n 256) now) (i8254-write *p* 2 (floor n 256) now))
(i8254-reset *p*)
(start2 0 #x1000 100)
(check "GATE low holds the count" (count2 500) #x1000)
(i8254-set-gate *p* 2 1 500)
(check "high, it runs" (count2 #x5F4) (- #x1000 #x400))
(i8254-set-gate *p* 2 0 #x5F4)
(check "low again, it stands" (count2 9999) (- #x1000 #x400))
(i8254-set-gate *p* 2 1 10000)
(check "and goes on from there" (count2 10016) (- #x1000 #x410))
(i8254-write *p* 3 #xB0 10016)
(check "a control word keeps the count until one is written" (count2 10050) (- #x1000 #x410))
(start2 1 #x1000 20000)                 ; BCD, mode 0: 1000 decimal
(check "BCD counts in decades" (count2 20001) #x0999)
(i8254-set-gate *p* 2 0 30000)
(start2 2 10 30000)                     ; mode 1
(check "a one-shot waits for GATE" (list (i8254-out *p* 2 30005) (i8254-out *p* 2 30050)) '(1 1))
(i8254-set-gate *p* 2 1 30100)
(check "and OUT is low for its count" (list (i8254-out *p* 2 30105) (i8254-out *p* 2 30111)) '(0 1))

;; ---- 8259A ----
(defvar *c* (make-i8259))
(i8259-reset *c*)
(dolist (w '((0 #x11) (1 #x08) (1 #x04) (1 #x01) (1 #x00))) (i8259-write *c* (first w) (second w)))
(i8259-set-line *c* 1 1)
(check "IR1's vector" (i8259-ack *c* (i8259-pending *c*)) 9)
(i8259-set-line *c* 5 1)
(check "IR1 in service holds IR5 up" (i8259-pending *c*) -1)
(i8259-write *c* 1 #x02) (i8259-write *c* 0 #x68)
(check "masked, in special mask mode, it does not" (i8259-pending *c*) 5)
(i8259-write *c* 0 #x48)
(check "out of that mode it does again" (i8259-pending *c*) -1)
(i8259-write *c* 0 #x20)
(i8259-withdraw *c* 5)
(check "a request withdrawn before its acknowledge" (i8259-pending *c*) -1)

;; ---- MC146818 ----
(defvar *r* (make-rtc))
(rtc-reset *r*) (rtc-write *r* #xA #x26) (rtc-write *r* #xB #x02)
(rtc-advance *r* (- +rtc-hz+ 10))
(check "UIP is not shown unless asked for" (logand (rtc-read *r* #xA) #x80) 0)
(setf (rtc-uip-ticks *r*) +uip-ticks+)
(check "it is up before the second ends" (logand (rtc-read *r* #xA) #x80) #x80)
(rtc-advance *r* (+ +rtc-hz+ 10))
(check "and down after" (logand (rtc-read *r* #xA) #x80) 0)
