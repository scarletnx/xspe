;;;; notice_periodic.lisp - deterministic test for bounded periodic-handler deferral after async unit notices (#6745).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Verifies the two neutral rules in src/core/sched/:
;;;;   (a) After an asynchronous unit publishes a guest-visible notice, ready CPU threads and short-deadline
;;;;       sleepers get one bounded turn before a periodic handler runs (never shifting the periodic clock);
;;;;   (b) Between consecutive overdue periodic handlers, ready / short-sleeping CPU threads get one turn;
;;;;   (c) The deferral cap is strictly bounded (repeated notices never extend it) and long sleepers never defer;
;;;;   (d) A handler that waits is bounded by one cap: no notice opens a new window before it has run.

(in-package :sched)

(declaim (type (unsigned-byte 32) *np-label0* *np-label1* *np-saw-two* *np-handler-runs* *np-timeouts*))
(defparameter *np-label0* 0)
(defparameter *np-label1* 0)
(defparameter *np-saw-two* 0)
(defparameter *np-handler-runs* 0)
(defparameter *np-timeouts* 0)

(defun os-timeout (slot)
  (declare (type (unsigned-byte 32) slot))
  (setq *np-timeouts* (+ *np-timeouts* 1))
  (sched-resume slot)
  nil)

(defun np-run-periodic-handler ()
  "Periodic handler: decrements label0 if > 0; when label0 reaches 0, overwrites label1 = 1."
  (setq *np-handler-runs* (+ *np-handler-runs* 1))
  (when (> *np-label0* 0)
    (setq *np-label0* (- *np-label0* 1))
    (when (= *np-label0* 0)
      (setq *np-label1* 1)))
  nil)

(define-entry main "main" ()
  (sched-host-set 1)
  (sched-threads-reset)

  ;; ---- Case 1: short sleeper (usleep 30) waiting for label0 == 2 while periodic event lands at t+10 ----
  ;; Without notice deferral, the periodic handler fires at t+10 and decrements label0 2 -> 1 before
  ;; thread 1 wakes at t+30, so thread 1 never observes label0 == 2.
  (let* ((t0 100000)
         (cap 2000)
         (insns 64)
         (handler-slot 7)
         (vb-at (+ t0 10)))
    (declare (type (unsigned-byte 64) t0 cap insns vb-at) (type (unsigned-byte 32) handler-slot))
    (sched-lock-enter +sched-lc-loop+)
    (setq *np-label0* 0 *np-label1* 0 *np-saw-two* 0 *np-handler-runs* 0 *np-timeouts* 0)
    (setf (aref *thr-state* 1) thread-waiting
          (aref *thr-wait* 1) 1
          (aref *thr-deadline* 1) (+ t0 30))

    ;; Async unit publishes label0 = 2 at t0 and notifies scheduler.
    (setq *np-label0* 2)
    (sched-unit-notice-published t0 cap insns 8 handler-slot)
    (unless (and (sched-notice-active-p) (= (sched-periodic-defer-deadline) (+ t0 cap)))
      (host-write-string "FAIL case1-arm") (host-newline)
      (host-exit-status 1))

    ;; Periodic event falls due at vb-at = t0 + 10 (< thread 1's deadline t0 + 30):
    ;; clock and vb-at do not move, only handler invocation yields.
    (unless (sched-periodic-handler-defer-p vb-at 8 handler-slot)
      (host-write-string "FAIL case1-defer-at-vb") (host-newline)
      (host-exit-status 1))
    (unless (= *np-handler-runs* 0)
      (host-write-string "FAIL case1-handler-ran-early") (host-newline)
      (host-exit-status 1))

    ;; At t0 + 30, thread 1's short sleep expires: defer-p wakes thread 1 via os-timeout
    ;; and still holds the periodic handler until thread 1 takes its turn.
    (unless (and (sched-periodic-handler-defer-p (+ t0 30) 8 handler-slot)
                 (= (aref *thr-state* 1) thread-ready)
                 (= *np-timeouts* 1))
      (host-write-string "FAIL case1-wake-short-sleeper") (host-newline)
      (host-exit-status 1))

    ;; Thread 1 runs a short leaf call (must not lose grant), reads label0 == 2, then finishes its turn.
    (unless (= (sched-notice-quantum 1 1000) insns)
      (host-write-string "FAIL case1-quantum") (host-newline)
      (host-exit-status 1))
    (sched-notice-consume 1 4)
    (unless (sched-periodic-handler-defer-p (+ t0 31) 8 handler-slot)
      (host-write-string "FAIL case1-mid-turn") (host-newline)
      (host-exit-status 1))
    (when (= *np-label0* 2)
      (setq *np-saw-two* 1))
    (sched-notice-consume 1 60)

    ;; Once thread 1's turn completes, deferral clears immediately and the periodic handler runs.
    (when (or (sched-notice-active-p) (sched-periodic-handler-defer-p (+ t0 32) 8 handler-slot))
      (host-write-string "FAIL case1-release-after-turn") (host-newline)
      (host-exit-status 1))
    (np-run-periodic-handler)
    (unless (and (= *np-saw-two* 1) (= *np-handler-runs* 1) (= *np-label0* 1) (= *np-label1* 0))
      (host-write-string "FAIL case1-final") (host-newline)
      (host-exit-status 1))
    (sched-lock-leave))

  ;; ---- Case 2: consecutive overdue periodic handlers yield one turn between them (Rule b) ----
  ;; Also verifies pre-notice tail sleep preservation vs post-notice block clearing:
  ;;   2a: unstarted grant + short sleep (<= cap) preserves grant until wakeup;
  ;;   2b: unstarted grant + long sleep (> cap) clears grant immediately;
  ;;   2c: started (post-notice) turn + short sleep clears grant immediately.
  (sched-threads-reset)
  (let ((t0 (clock-now)) (cap 2000) (insns 64))
    (declare (type (unsigned-byte 64) t0 cap insns))
    (sched-lock-enter +sched-lc-loop+)
    (setf (aref *thr-state* 1) thread-ready
          (aref *thr-state* 2) thread-ready)
    (sched-periodic-handler-done t0 cap insns 8 8)
    (unless (sched-periodic-handler-defer-p (+ t0 5) 8 8)
      (host-write-string "FAIL case2-yield-between-handlers") (host-newline)
      (host-exit-status 1))
    ;; 2b: thread 2 has an unstarted grant and enters a long sleep (> cap) -> cleared immediately.
    (sched-block 2 1 0 50000)
    (unless (= (aref *sched-notice-grant* 2) 0)
      (host-write-string "FAIL case2b-long-sleep-clear") (host-newline)
      (host-exit-status 1))
    ;; 2a: thread 1 has an unstarted grant (pre-notice turn tail) and calls short usleep(30) <= cap -> preserved.
    (sched-block 1 1 0 30)
    (unless (and (/= (aref *sched-notice-grant* 1) 0)
                 (sched-periodic-handler-defer-p (+ t0 10) 8 8))
      (host-write-string "FAIL case2a-pre-notice-short-sleep-preserve") (host-newline)
      (host-exit-status 1))
    ;; Thread 1 wakes, starts its post-notice turn, then blocks -> cleared immediately.
    (sched-resume 1)
    (when (= (sched-notice-begin-turn 1) 0)
      (host-write-string "FAIL case2c-begin-turn") (host-newline)
      (host-exit-status 1))
    (sched-block 1 1 0 30)
    (when (or (sched-notice-active-p) (sched-periodic-handler-defer-p (+ t0 35) 8 8))
      (host-write-string "FAIL case2c-clear-on-post-notice-block") (host-newline)
      (host-exit-status 1))
    (sched-lock-leave))

  ;; ---- Case 3: cap strictly bounds deferral and repeated notices never push cap forward ----
  (sched-threads-reset)
  (let ((t0 300000) (cap 2000) (insns 64))
    (declare (type (unsigned-byte 64) t0 cap insns))
    (sched-lock-enter +sched-lc-loop+)
    (setf (aref *thr-state* 1) thread-ready)
    (sched-unit-notice-published t0 cap insns 8 8)
    ;; A second notice 500 us later must NOT extend *sched-notice-defer-until* past t0 + cap.
    (sched-unit-notice-published (+ t0 500) cap insns 8 8)
    (unless (= (sched-periodic-defer-deadline) (+ t0 cap))
      (host-write-string "FAIL case3-cap-no-extend") (host-newline)
      (host-exit-status 1))
    (when (sched-periodic-handler-defer-p (+ t0 cap) 8 8)
      (host-write-string "FAIL case3-cap-expire") (host-newline)
      (host-exit-status 1))
    (when (sched-notice-active-p)
      (host-write-string "FAIL case3-cap-cleared") (host-newline)
      (host-exit-status 1))
    (sched-lock-leave))

  ;; ---- Case 4: long sleepers (> cap) or infinite waits never defer periodic handlers ----
  (sched-threads-reset)
  (let ((t0 400000) (cap 2000) (insns 64))
    (declare (type (unsigned-byte 64) t0 cap insns))
    (sched-lock-enter +sched-lc-loop+)
    (setf (aref *thr-state* 1) thread-waiting (aref *thr-deadline* 1) (+ t0 20000)
          (aref *thr-state* 2) thread-waiting (aref *thr-deadline* 2) no-deadline)
    (sched-unit-notice-published t0 cap insns 8 8)
    (when (or (sched-notice-active-p) (sched-periodic-handler-defer-p (+ t0 10) 8 8))
      (host-write-string "FAIL case4-long-sleeper-no-defer") (host-newline)
      (host-exit-status 1))
    (sched-lock-leave))

  ;; ---- Case 5: expired cap renews on a fresh notice; waited & capped counters track episodes ----
  (sched-threads-reset)
  (let ((t0 500000) (cap 2000) (insns 64))
    (declare (type (unsigned-byte 64) t0 cap insns))
    (sched-lock-enter +sched-lc-loop+)
    (setf (aref *thr-state* 1) thread-ready)
    ;; Episode 1: notice at t0, periodic handler waits at t0 + 10, then hits cap at t0 + cap.
    (sched-unit-notice-published t0 cap insns 8 8)
    (unless (and (sched-periodic-handler-defer-p (+ t0 10) 8 8)
                 (= *sched-notice-waited* 1)
                 (= *sched-notice-capped* 0))
      (host-write-string "FAIL case5-ep1-wait") (host-newline)
      (host-exit-status 1))
    ;; Polling again within the same deferred episode must not double-count *sched-notice-waited*.
    (unless (and (sched-periodic-handler-defer-p (+ t0 20) 8 8)
                 (= *sched-notice-waited* 1))
      (host-write-string "FAIL case5-ep1-no-double-count") (host-newline)
      (host-exit-status 1))
    (when (sched-periodic-handler-defer-p (+ t0 cap) 8 8)
      (host-write-string "FAIL case5-ep1-cap") (host-newline)
      (host-exit-status 1))
    (unless (and (= *sched-notice-waited* 1) (= *sched-notice-capped* 1))
      (host-write-string "FAIL case5-ep1-counters") (host-newline)
      (host-exit-status 1))
    ;; Episode 2: notice at t1 expires WITHOUT defer-p ever polling it; a fresh notice at
    ;; t2 = t1 + cap + 50 must renew the cap to t2 + cap and protect thread 2's short sleep.
    (let* ((t1 (+ t0 10000))
           (t2 (+ t1 cap 50)))
      (declare (type (unsigned-byte 64) t1 t2))
      (setf (aref *thr-state* 1) thread-ready
            (aref *thr-state* 2) thread-waiting
            (aref *thr-wait* 2) 1
            (aref *thr-deadline* 2) (+ t2 30))
      (sched-unit-notice-published t1 cap insns 8 8)
      (setf (aref *thr-state* 1) thread-free)
      (sched-unit-notice-published t2 cap insns 8 8)
      (unless (and (sched-notice-active-p)
                   (= (sched-periodic-defer-deadline) (+ t2 cap))
                   (= (aref *sched-notice-grant* 1) 0)
                   (sched-periodic-handler-defer-p (+ t2 10) 8 8)
                   (= *sched-notice-waited* 2)
                   (= *sched-notice-capped* 1))
        (host-write-string "FAIL case5-expired-cap-renew") (host-newline)
        (host-exit-status 1)))
    (sched-lock-leave))

  ;; ---- Case 6: the cap is the waiting handler's: notices every 1 ms do not renew it ----
  ;; As plat-handlers does it: at each poll the new notice is published first, then the handler asks.
  ;;   6a: a ready thread that never takes its turn;
  ;;   6b: a thread that takes its turn between the polls and is ready again at each one.
  (dotimes (takes 2)
    (declare (type (unsigned-byte 32) takes))
    (sched-threads-reset)
    (let ((t0 600000) (cap 2000) (insns 64) (ran 0))
      (declare (type (unsigned-byte 64) t0 cap insns ran))
      (sched-lock-enter +sched-lc-loop+)
      (setf (aref *thr-state* 1) thread-ready)
      (dotimes (i 8)
        (let ((now (+ t0 (* i 1000))))
          (declare (type (unsigned-byte 64) now))
          (when (= ran 0)
            (sched-unit-notice-published now cap insns 8 8)
            (if (sched-periodic-handler-defer-p now 8 8)
                (when (= takes 1) (sched-notice-consume 1 insns))
                (setq ran now)))))
      (unless (and (/= ran 0) (<= ran (+ t0 cap)))
        (host-write-string (if (= takes 0) "FAIL case6a-handler-starved" "FAIL case6b-handler-starved"))
        (host-newline)
        (host-exit-status 1))
      ;; the handler has run: the next notice arms a window again
      (sched-unit-notice-published (+ ran 100) cap insns 8 8)
      (unless (and (sched-notice-active-p) (= (sched-periodic-defer-deadline) (+ ran 100 cap)))
        (host-write-string "FAIL case6-rearm") (host-newline)
        (host-exit-status 1))
      (sched-lock-leave)))

  ;;   6c: a second notice after the turn was taken, before the handler asked again: the thread gets
  ;;       a turn for it too, and the handler still runs by the first cap.
  (sched-threads-reset)
  (let ((t0 700000) (cap 2000) (insns 64))
    (declare (type (unsigned-byte 64) t0 cap insns))
    (sched-lock-enter +sched-lc-loop+)
    (setf (aref *thr-state* 1) thread-ready)
    (sched-unit-notice-published t0 cap insns 8 8)
    (unless (sched-periodic-handler-defer-p t0 8 8)
      (host-write-string "FAIL case6c-first-wait") (host-newline)
      (host-exit-status 1))
    (sched-notice-consume 1 insns)
    (sched-unit-notice-published (+ t0 100) cap insns 8 8)
    (unless (and (/= (aref *sched-notice-grant* 1) 0)
                 (sched-periodic-handler-defer-p (+ t0 100) 8 8)
                 (= (sched-periodic-defer-deadline) (+ t0 cap)))
      (host-write-string "FAIL case6c-second-notice-turn") (host-newline)
      (host-exit-status 1))
    (when (sched-periodic-handler-defer-p (+ t0 cap) 8 8)
      (host-write-string "FAIL case6c-cap") (host-newline)
      (host-exit-status 1))
    (sched-lock-leave))

  ;;   6d: a notice with a shorter cap, then one after its window expired: clearing that window must not
  ;;       forget the waiting handler's deadline.
  (sched-threads-reset)
  (let ((t0 800000) (insns 64))
    (declare (type (unsigned-byte 64) t0 insns))
    (sched-lock-enter +sched-lc-loop+)
    (setf (aref *thr-state* 1) thread-ready)
    (sched-unit-notice-published t0 2000 insns 8 8)
    (unless (sched-periodic-handler-defer-p t0 8 8)
      (host-write-string "FAIL case6d-first-wait") (host-newline)
      (host-exit-status 1))
    (sched-notice-consume 1 insns)
    (sched-unit-notice-published (+ t0 100) 500 insns 8 8)
    (sched-unit-notice-published (+ t0 700) 2000 insns 8 8)
    (unless (= (sched-periodic-defer-deadline) (+ t0 2000))
      (host-write-string "FAIL case6d-deadline-forgotten") (host-newline)
      (host-exit-status 1))
    (when (sched-periodic-handler-defer-p (+ t0 2000) 8 8)
      (host-write-string "FAIL case6d-cap") (host-newline)
      (host-exit-status 1))
    (sched-lock-leave))

  (host-write-string "lower_sched_notice_periodic: PASS")
  (host-newline)
  nil)
