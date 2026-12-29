;;;; run_on.lisp - a run of the host mode that ends with its threads and units at work (*SCHED-RUN-ON*), and the rest
;;;; that its driver asks for (SCHED-REST), over real host threads.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Two guest threads and two units count what they run. Each round checks: between two runs they go on; at rest no
;;;; unit runs; a stop that a thread makes between two runs is the next run's, with or without a rest before it; no
;;;; instruction is lost or counted twice.

(in-package :sched)

(defconstant ro-rounds 150)
(defconstant ro-units 2)
(defconstant ro-patience 30000000)       ; microseconds: a machine that stands still for so long has failed
(defconstant ro-look 100)                ; microseconds asleep between two looks, so that who is waited for gets the CPU

;; what each ran, by its own count: the threads at 0 and 1, the units at 2 and 3
(declaim (type (simple-array (unsigned-byte 64) (4)) *ro-count*)
         (type (unsigned-byte 32) *ro-ask*)
         (type (unsigned-byte 8) *ro-exit* *ro-frame*))
(defparameter *ro-count* (make-array 4 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *ro-ask* 0)                ; 1: thread 0's next step ends at a call that stops the run
(defparameter *ro-exit* 0)
(defparameter *ro-frame* 0)              ; 1: something to show the driver, once

(defun os-exit-p () (= *ro-exit* 1))
(defun os-slice-stop-p () (and (= *ro-frame* 1) (progn (setq *ro-frame* 0) t)))
(defun os-slice-usec () 3000)
(defun os-busy-p () t)
(defun os-host-quantum (slot default)
  (declare (type (unsigned-byte 32) slot) (type (unsigned-byte 64) default) (ignore slot default))
  64)
(defun os-call-p (slot)
  (declare (type (unsigned-byte 32) slot))
  (and (= slot 0) (= *ro-ask* 1)))
(defun os-call (slot)
  (declare (type (unsigned-byte 32) slot))
  (setq *ro-ask* 0)
  (setf (aref *ro-count* slot) (+ (aref *ro-count* slot) 1)) ; the run counts a call as one instruction
  sched-stop-hle-todo)
(defun os-step (slot budget)
  (declare (type (unsigned-byte 32) slot) (type (unsigned-byte 64) budget) (ignore budget))
  (setf (aref *ro-count* slot) (+ (aref *ro-count* slot) 1))
  1)
(defun os-unit-ready-p (u) (declare (type (unsigned-byte 32) u)) (< u ro-units))
(defun os-unit-run (u quota)
  (declare (type (unsigned-byte 32) u) (type (unsigned-byte 64) quota) (ignore quota))
  (setf (aref *ro-count* (+ 2 u)) (+ (aref *ro-count* (+ 2 u)) 7))
  7)

(defun ro-fail (round msg)
  (declare (type (unsigned-byte 32) round))
  (host-write-string "FAIL round ")
  (host-write-udec round)
  (host-write-string ": ")
  (host-write-string msg)
  (host-newline)
  nil)

(defun ro-read (k)
  "count K as the lock's holder sees it"
  (declare (type (unsigned-byte 32) k))
  (sched-lock-enter +sched-lc-loop+)
  (let ((n (aref *ro-count* k)))
    (declare (type (unsigned-byte 64) n))
    (sched-lock-leave)
    n))

(defun ro-nap ()
  (sched-lock-enter +sched-lc-loop+)
  (sched-lock-wait thread-max ro-look +sched-lc-loop+)
  (sched-lock-leave)
  nil)

(defun ro-moves-p (k)
  "T once K runs, with no run of the loop to help it"
  (declare (type (unsigned-byte 32) k))
  (let ((was (ro-read k)) (t0 (host-sched-usec)))
    (declare (type (unsigned-byte 64) was t0))
    (loop
      (when (/= (ro-read k) was) (return t))
      (ro-nap)
      (when (> (wrap 64 (- (host-sched-usec) t0)) ro-patience) (return nil)))))

(defun ro-stopped-p ()
  "T once thread 0 made its call and stopped the run"
  (let ((t0 (host-sched-usec)) (stop 0))
    (declare (type (unsigned-byte 64) t0) (type (unsigned-byte 8) stop))
    (loop
      (sched-lock-enter +sched-lc-loop+)
      (setq stop *sched-stop*)
      (sched-lock-leave)
      (when (= stop sched-stop-hle-todo) (return t))
      (ro-nap)
      (when (> (wrap 64 (- (host-sched-usec) t0)) ro-patience) (return nil)))))

(defun ro-pause (usec)
  (declare (type (unsigned-byte 64) usec))
  (let ((t0 (host-sched-usec)))
    (declare (type (unsigned-byte 64) t0))
    (loop (when (> (wrap 64 (- (host-sched-usec) t0)) usec) (return)))))

(defun ro-ask-stop ()
  (sched-lock-enter +sched-lc-loop+)
  (setq *ro-ask* 1)
  (sched-lock-leave))

(define-entry main "main" ()
  (let ((total 0))
    (declare (type (unsigned-byte 64) total))
    (sched-host-set 1)
    (sched-threads-reset)
    (sched-reset)
    (setf (aref *thr-state* 0) thread-ready (aref *thr-state* 1) thread-ready)
    (setq *thr-ready-dirty* 1 *sched-until* #xFFFFFFFFFFFFFFFF *sched-run-on* 1)
    (dotimes (round ro-rounds)
      ;; 1. the driver's turn: by the time, by something to show, by the instructions, by the clock
      (let ((way (logand round 3)))
        (declare (type (unsigned-byte 32) way))
        (when (= way 1) (sched-lock-enter +sched-lc-loop+) (setq *ro-frame* 1) (sched-lock-leave))
        (setq *sched-until* (if (= way 3) (+ (clock-now) 500) #xFFFFFFFFFFFFFFFF))
        (setq total (+ total (sched-loop (if (= way 2) 100 #xFFFFFFFFFFFFFFFF)))))
      (unless (and (= *sched-end* sched-stop-max-steps) (= *sched-rest* 0))
        (ro-fail round "the run did not end for the driver's turn alone")
        (return-from main nil))
      (dotimes (k 4)
        (unless (ro-moves-p k)
          (ro-fail round "a thread or a unit stands still between two runs")
          (return-from main nil)))
      ;; 2. a thread's own stop between two runs: told by the next run, which finds the machine at rest or not
      (ro-ask-stop)
      (unless (ro-stopped-p)
        (ro-fail round "the call between two runs did not stop the run")
        (return-from main nil))
      (when (= (logand round 4) 4)
        (setq total (+ total (sched-rest))))
      (setq total (+ total (sched-loop #xFFFFFFFFFFFFFFFF)))
      (unless (and (= *sched-end* sched-stop-hle-todo) (= *sched-stop-slot* 1)
                   (= *sched-rest* (if (= (logand round 4) 4) 2 1)))
        (ro-fail round "the stop between two runs was lost")
        (return-from main nil))
      ;; 3. after it the machine runs again, and the rest the driver asks for stops every unit
      (setq total (+ total (sched-loop #xFFFFFFFFFFFFFFFF)))
      (unless (= *sched-end* sched-stop-max-steps)
        (ro-fail round "the stop was told twice")
        (return-from main nil))
      (setq total (+ total (sched-rest)))
      (let ((a (ro-read 2)) (b (ro-read 3)))
        (declare (type (unsigned-byte 64) a b))
        (ro-pause 200)
        (unless (and (= *sched-rest* 2) (= a (ro-read 2)) (= b (ro-read 3)))
          (ro-fail round "a unit runs at rest")
          (return-from main nil)))
      (unless (= (sched-rest) 0)
        (ro-fail round "a second rest counted again")
        (return-from main nil)))
    ;; 4. the end of the program between two runs
    (setq total (+ total (sched-loop #xFFFFFFFFFFFFFFFF)))
    (sched-lock-enter +sched-lc-loop+)
    (setq *ro-exit* 1)
    (sched-lock-leave)
    (setq total (+ total (sched-loop #xFFFFFFFFFFFFFFFF)))
    (unless (= *sched-end* sched-stop-exit)
      (ro-fail ro-rounds "the end between two runs was lost")
      (return-from main nil))
    ;; 5. every instruction counted once: what the threads ran, less what no run has returned yet
    (loop (when (and (= (aref *thr-host* 0) 0) (= (aref *thr-host* 1) 0)) (return)) (ro-pause 100))
    (sched-lock-enter +sched-lc-loop+)
    (let ((ran (+ (aref *ro-count* 0) (aref *ro-count* 1) (aref *ro-count* 2) (aref *ro-count* 3)))
          (left (wrap 64 (- *sched-ran* *sched-told*))))
      (declare (type (unsigned-byte 64) ran left))
      (sched-lock-leave)
      (unless (= ran (+ total left))
        (ro-fail ro-rounds "instructions were lost or counted twice")
        (return-from main nil)))
    (host-write-string "lower_sched_run_on: PASS")
    (host-newline)
    nil))
