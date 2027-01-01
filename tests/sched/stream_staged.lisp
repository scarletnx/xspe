;;;; stream_staged.lisp - lowered :threads-host test for Issue #5512:
;;;;   1. NAME-PUSH-LOCKED, NAME-SYNC-LOCKED, and NAME-THREAD-REST-LOCKED flush staged
;;;;      words (*NAME-P-N*) under sched_lock in strict FIFO order (no B-before-A inversion,
;;;;      no stranded staged words on SYNC-LOCKED).
;;;;   2. Re-entrant NAME-STAGE from inside a unit's own :BODY (with :batch 1) refuses
;;;;      cleanly via sched-host-stop without writing *NAME-P-A* or advancing *NAME-P-N*
;;;;      (preventing OOB write at index 1 of a 1-element array).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sched)

(declaim (type (unsigned-byte 32) *stq-n* *stb1-calls*)
         (type (simple-array (unsigned-byte 64) (64)) *stq-log*))
(defparameter *stq-n* 0)
(defparameter *stq-log* (make-array 64 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *stb1-calls* 0)

(defunit stq
  :body stq-item :items 8 :batch 4 :arity 1
  :role :compute :work-ns 80000 :switches 1
  :reads (cmd) :writes (out))

(defunit stb1
  :body stb1-item :items 8 :batch 1 :arity 1
  :role :compute :work-ns 80000 :switches 1
  :reads (cmd) :writes (out))

(define-unit-stream stq)
(define-unit-stream stb1)

(defun stq-item (v)
  (declare (type (unsigned-byte 64) v))
  (let ((i *stq-n*))
    (declare (type (unsigned-byte 32) i))
    (when (< i 64)
      (setf (aref *stq-log* i) v
            *stq-n* (+ i 1))))
  nil)

(defun stb1-item (v)
  (declare (type (unsigned-byte 64) v))
  (setq *stb1-calls* (+ *stb1-calls* 1))
  (when (= v 999)
    ;; Re-entrant STAGE calls on a :batch 1 unit (both unlocked and holding sched_lock via
    ;; sched-unit-locked): must refuse cleanly without self-deadlock, touching *STB1-P-A0*,
    ;; or advancing *STB1-P-N*.
    (stb1-stage 111)
    (stb1-stage 222)
    (sched-unit-locked
      (stb1-stage 333)
      0))
  nil)

(define-unit-runs)

(defun os-call-p (slot)
  (declare (type (unsigned-byte 32) slot) (ignore slot))
  nil)

(defun os-call (slot)
  (declare (type (unsigned-byte 32) slot) (ignore slot))
  0)

(defun os-step (slot max)
  (declare (type (unsigned-byte 32) slot) (type (unsigned-byte 64) max) (ignore slot max))
  0)

(defun ss-fail (code)
  (declare (type (unsigned-byte 32) code))
  (host-write-string "FAIL ")
  (host-write-udec code)
  (host-newline)
  nil)

(defun ss-check (ok code)
  (declare (type (unsigned-byte 32) code))
  (unless ok (ss-fail code))
  nil)

(define-entry main "main" ()
  (sched-threads-reset)
  (sched-reset)
  ;; Force multi-core concplan so both units spawn real worker threads
  (setf (ccrt-nclusters *sched-conc-table*) 1
        (ccrt-total-cores *sched-conc-table*) 4)
  (sched-conc-set-cluster 0 0 4 3600 1 0)
  (sched-conc-set-deterministic 0)
  (sched-host-set 1)
  (sched-lock-check-set 1)

  (stq-thread-start)
  (stb1-thread-start)
  (ss-check (= *stq-thread* 1) 1)
  (ss-check (= *stb1-thread* 1) 2)

  ;; ---- Trap 1a: STAGE(1,2) -> take lock -> PUSH-LOCKED(3,4) -> release -> SYNC => strict FIFO [1,2,3,4] ----
  (setq *stq-n* 0)
  (stq-stream-reset)
  (stq-stage 1)
  (stq-stage 2)
  (ss-check (= *stq-p-n* 2) 10)
  (sched-lock-enter +sched-lc-loop+)
  (stq-push-locked 3)
  (ss-check (= (host-sched-held) 1) 11)
  (ss-check (= *stq-p-n* 0) 12)
  (stq-push-locked 4)
  (ss-check (= (host-sched-held) 1) 13)
  (sched-lock-leave)
  (stq-sync)
  (ss-check (= *stq-n* 4) 14)
  (ss-check (= (aref *stq-log* 0) 1) 15)
  (ss-check (= (aref *stq-log* 1) 2) 16)
  (ss-check (= (aref *stq-log* 2) 3) 17)
  (ss-check (= (aref *stq-log* 3) 4) 18)

  ;; ---- Trap 1b: STAGE(10,20) -> take lock -> SYNC-LOCKED -> release => drained before SYNC-LOCKED returns ----
  (setq *stq-n* 0)
  (stq-stream-reset)
  (stq-stage 10)
  (stq-stage 20)
  (ss-check (= *stq-p-n* 2) 20)
  (sched-lock-enter +sched-lc-loop+)
  (setq *thr-current* 7)
  (stq-sync-locked)
  (ss-check (= (host-sched-held) 1) 21)
  (ss-check (= *thr-current* 7) 22)
  (ss-check (= *stq-p-n* 0) 23)
  (ss-check (= *stq-n* 2) 24)
  (ss-check (= (aref *stq-log* 0) 10) 25)
  (ss-check (= (aref *stq-log* 1) 20) 26)
  (sched-lock-leave)

  ;; ---- Trap 1c: STAGE(30) -> PUSH-LOCKED(40) -> STAGE(50) -> THREAD-REST-LOCKED => strict FIFO [30,40,50] ----
  (setq *stq-n* 0)
  (stq-stream-reset)
  (stq-stage 30)
  (sched-lock-enter +sched-lc-loop+)
  (stq-push-locked 40)
  (sched-lock-leave)
  (stq-stage 50)
  (sched-lock-enter +sched-lc-loop+)
  (stq-thread-rest-locked)
  (ss-check (= (host-sched-held) 1) 30)
  (ss-check (= *stq-p-n* 0) 31)
  (ss-check (= *stq-n* 3) 32)
  (ss-check (= (aref *stq-log* 0) 30) 33)
  (ss-check (= (aref *stq-log* 1) 40) 34)
  (ss-check (= (aref *stq-log* 2) 50) 35)
  (sched-lock-leave)

  ;; ---- Trap 1d: backpressure (> 8-item ring) across STAGE + PUSH-LOCKED + SYNC-LOCKED => strict FIFO 1..13 ----
  (setq *stq-n* 0)
  (stq-stream-reset)
  (stq-stage 1)
  (stq-stage 2)
  (stq-stage 3)
  (sched-lock-enter +sched-lc-loop+)
  (let ((i 4))
    (declare (type (unsigned-byte 64) i))
    (loop while (<= i 13) do
      (stq-push-locked i)
      (setq i (+ i 1))))
  (stq-sync-locked)
  (ss-check (= (host-sched-held) 1) 40)
  (sched-lock-leave)
  (ss-check (= *stq-n* 13) 41)
  (dotimes (k 13)
    (ss-check (= (aref *stq-log* k) (+ k 1)) (+ 50 k)))

  ;; ---- Trap 1e: NAME-CAN-ENQUEUE-P accounts for staged words (*NAME-P-N*) ----
  (setq *stq-n* 0)
  (stq-stream-reset)
  (sched-lock-enter +sched-lc-loop+)
  (ss-check (stq-can-enqueue-p) 64)
  (let ((i 1))
    (declare (type (unsigned-byte 64) i))
    (loop while (<= i 5) do
      (stq-push-locked i)
      (setq i (+ i 1))))
  (ss-check (= *stq-q-count* 5) 65)
  (ss-check (stq-can-enqueue-p) 66)
  (stq-stage 6)
  (stq-stage 7)
  (ss-check (= *stq-p-n* 2) 67)
  (ss-check (stq-can-enqueue-p) 68)
  (stq-stage 8)
  (ss-check (= *stq-p-n* 3) 69)
  (ss-check (not (stq-can-enqueue-p)) 70)
  (sched-lock-leave)
  (stq-sync)
  (ss-check (= *stq-n* 8) 71)
  (dotimes (k 8)
    (ss-check (= (aref *stq-log* k) (+ k 1)) (+ 72 k)))
  (sched-lock-enter +sched-lc-loop+)
  (ss-check (stq-can-enqueue-p) 80)
  (sched-lock-leave)

  ;; ---- Trap 1f: NAME-STAGE hitting batch boundary and NAME-FLUSH while sched_lock is held ----
  (setq *stq-n* 0)
  (stq-stream-reset)
  (sched-lock-enter +sched-lc-loop+)
  (setq *thr-current* 11)
  (stq-stage 101)
  (stq-stage 102)
  (stq-stage 103)
  (stq-stage 104)
  (ss-check (= (host-sched-held) 1) 100)
  (ss-check (= *thr-current* 11) 101)
  (ss-check (= *stq-p-n* 0) 102)
  (ss-check (= *stq-q-count* 4) 103)
  (stq-stage 105)
  (stq-stage 106)
  (ss-check (= *stq-p-n* 2) 104)
  (stq-flush)
  (ss-check (= (host-sched-held) 1) 105)
  (ss-check (= *thr-current* 11) 106)
  (ss-check (= *stq-p-n* 0) 107)
  (ss-check (= *stq-q-count* 6) 108)
  (sched-lock-leave)
  (stq-sync)
  (ss-check (= *stq-n* 6) 109)
  (dotimes (k 6)
    (ss-check (= (aref *stq-log* k) (+ 101 k)) (+ 110 k)))

  ;; Backpressure (> 8-item ring) with NAME-STAGE hitting batch + NAME-FLUSH under sched_lock
  (setq *stq-n* 0)
  (stq-stream-reset)
  (sched-lock-enter +sched-lc-loop+)
  (setq *thr-current* 12)
  (let ((i 201))
    (declare (type (unsigned-byte 64) i))
    (loop while (<= i 210) do
      (stq-stage i)
      (setq i (+ i 1))))
  (stq-flush)
  (stq-sync-locked)
  (ss-check (= (host-sched-held) 1) 120)
  (ss-check (= *thr-current* 12) 121)
  (ss-check (= *stq-p-n* 0) 122)
  (sched-lock-leave)
  (ss-check (= *stq-n* 10) 123)
  (dotimes (k 10)
    (ss-check (= (aref *stq-log* k) (+ 201 k)) (+ 130 k)))

  ;; ---- Trap 2: Re-entrant STAGE inside :BODY on :batch 1 unit (unlocked & under sched-unit-locked) ----
  (setq *stb1-calls* 0)
  (stb1-stream-reset)
  (stb1-push 999)
  (stb1-sync)
  (ss-check (= *stb1-calls* 1) 90)
  (ss-check (= *stb1-p-n* 0) 91)
  (sched-lock-enter +sched-lc-loop+)
  (ss-check (= *sched-stop* sched-stop-exception) 92)
  ;; Clean shutdown of workers
  (setq *sched-stop* sched-stop-exit)
  (sched-lock-broadcast)
  (loop while (or (= (aref *unit-parked* 0) 0) (= (aref *unit-parked* 1) 0)) do
    (sched-lock-wait thread-max 1000 +sched-lc-loop+))
  (sched-lock-leave)

  (sched-lock-check-set 0)
  (sched-host-set 0)
  (host-write-string "lower_sched_stream_staged: PASS")
  (host-newline)
  nil)

#-ctil (main)
