;;;; bpmp_guestprof.lisp - the guest profiler on the Switch's BPMP (core/guestprof.lisp): each class, all instructions counted once.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Small ARM programs in IRAM, run by BPMP-RUN-FRAME (its fast paths, wait turns and halts) and by BPMP-STEP-ONE: the
;;;; classes have to be the same both ways, but for the two turns a loop needs to be known as one.

(defpackage :test-nx-bpmp-guestprof
  (:use :cl :core :lib :dev :isa.a32 :isa.a64 :sys.nx.soc :sys.nx.ccplex :sys.nx.adsp :sys.nx.bpmp))
(in-package :test-nx-bpmp-guestprof)

(defconstant +code+ #x40010000)
(defconstant +word+ #x40020000)
(defconstant +tzram+ #x7C010000)

(defun w32 (pa v) (soc-write32 pa v #xFFFFFFFF))

(defun check (label got want)
  (if (equal got want)
      (progn (host-write-string "ok ") (host-write-string label) (host-newline))
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defun start (words)
  (soc-reset)
  (bpmp-reset +code+)
  (dotimes (i 15) (setf (aref (arm-r *bpmp*) i) 0))
  (arm-write-cpsr *bpmp* #x13)
  (loop for w in words for i from 0 do (w32 (+ +code+ (* i 4)) w))
  (w32 +word+ 0)
  (setf (aref (arm-r *bpmp*) 0) #x60005010              ; TIMERUS_CNTR_1US
        (aref (arm-r *bpmp*) 6) #x700B0030              ; SDMMC1 INT_STATUS
        (aref (arm-r *bpmp*) 5) +word+)
  (guest-prof-reset sys.nx.bpmp::bpmp))

(defun counts ()
  (guest-prof-flush sys.nx.bpmp::bpmp)
  (list (guest-prof-insns sys.nx.bpmp::bpmp :timer-poll) (guest-prof-insns sys.nx.bpmp::bpmp :timer-dev)
        (guest-prof-insns sys.nx.bpmp::bpmp :dev-poll) (guest-prof-insns sys.nx.bpmp::bpmp :ram-loop)
        (guest-prof-insns sys.nx.bpmp::bpmp :halted) (guest-prof-insns sys.nx.bpmp::bpmp :work)))

(defun quiets ()
  (list (guest-prof-insns-quiet sys.nx.bpmp::bpmp :timer-poll) (guest-prof-insns-quiet sys.nx.bpmp::bpmp :timer-dev)
        (guest-prof-insns-quiet sys.nx.bpmp::bpmp :dev-poll) (guest-prof-insns-quiet sys.nx.bpmp::bpmp :ram-loop)
        (guest-prof-insns-quiet sys.nx.bpmp::bpmp :halted) (guest-prof-insns-quiet sys.nx.bpmp::bpmp :work)))

(defun busy (all) "the instructions while others ran" (- (reduce #'+ all) (reduce #'+ (quiets))))

(defun both-ways (label words limit class &key (setup (lambda ())) skips (most-work 40))
  "WORDS for LIMIT instructions, fast and stepped: all counted once, the same classes, CLASS (0-5) has all but MOST-WORK"
  (start words)
  (funcall setup)
  (bpmp-run-frame limit)
  (let ((fast (counts)) (n *bpmp-insns*) (waits *bpmp-wait-insns*))
    (check (format nil "~A: every instruction counted once" label) (reduce #'+ fast) n)
    (check (format nil "~A: turns were counted unrun" label) (> waits 0) skips)
    (check (format nil "~A: its class" label) (>= (nth class fast) (- limit most-work)) t)
    ;; the first instruction runs before the main cores were looked at once
    (check (format nil "~A: the others are quiet" label) (<= (busy fast) 1) t)
    (start words)
    (funcall setup)
    (loop while (= *bpmp-stop* 0) do (bpmp-step-one limit))
    (check (format nil "~A: the same stepped" label) (counts) fast)
    (host-write-string "   ") (host-write-string (format nil "~S" fast)) (host-newline)))

(both-ways "clock poll" '(#xE5901000               ; loop: ldr r1, [r0]
                          #xE1510003               ; cmp r1, r3
                          #xEAFFFFFC)              ; b loop
           3200 0 :skips t)
(both-ways "clock and device poll" '(#xE5964000    ; loop: ldr r4, [r6]
                                     #xE5901000    ; ldr r1, [r0]
                                     #xEAFFFFFC)   ; b loop
           3200 1 :skips t)
(both-ways "device poll" '(#xE5964000 #xEAFFFFFD) 3200 2 :skips t)
(both-ways "memory poll" '(#xE5954000 #xEAFFFFFD) 3200 3 :skips nil)
(both-ways "halted" '(#xEAFFFFFE) 3200 4 :skips nil
           :setup (lambda () (w32 #x60007004 #x40000000)))   ; FLOW_CTLR_HALT_COP_EVENTS, until an interrupt
(both-ways "work: a loop that stores" '(#xE5901000 #xE5851000 #xEAFFFFFC) 3200 5 :skips nil :most-work 0)
(both-ways "work: a plain count" '(#xE2822001 #xEAFFFFFD) 3200 5 :skips nil :most-work 0)

;; a main core that runs: the clock poll's instructions are the same, but not with the others quiet
(start '(#xE5901000 #xE1510003 #xEAFFFFFC))
(w32 +tzram+ #x14000000)                           ; b .
(dolist (p '(0 15 14)) (w32 #x7000E430 (logior #x100 p)))
(w32 #x60007040 1)
(w32 #x6000C230 +tzram+)
(w32 #x6000C234 0)
(w32 #x60006454 (logior 1 (ash 1 16) (ash 1 29)))
(guest-prof-reset sys.nx.bpmp::bpmp)
(bpmp-run-frame 3200)
(let ((c (counts)))
  (check "with a main core running: every instruction once, a clock poll" (list (reduce #'+ c) (> (nth 0 c) 3160)) '(3200 t))
  (check "with a main core running: hardly any with the others quiet" (< (reduce #'+ (quiets)) 4) t))
(guest-prof-report sys.nx.bpmp::bpmp)
(host-write-string "nx_bpmp_guestprof: all passed")
(host-newline)
