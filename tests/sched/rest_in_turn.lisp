;;;; rest_in_turn.lisp - SCHED-REST while a guest thread is in the middle of its turn, over real host threads.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The lock let go, a thread may be asleep inside a call (for a unit's queue, for another thread) or alone in the machine
;;;; (SCHED-STOP-WORLD). Each round brings one of those about, asks for the rest, and checks: once SCHED-REST has
;;;; returned no thread runs, draws or ends a call; and what a call that ended meanwhile returned for the run is told by
;;;; the next one, each thread's own. A wait for the host inside a call (SCHED-HOST-AWAY) holds no rest up, nor does the
;;;; thread that waits for that one (SCHED-HOST-AWAY-WAIT), and both calls go on in the next run. A thread that ended in the middle of a call leaves its slot out of any turn, and so
;;;; does a reset. The unit's thread is the unit's also when it comes to life in the middle of the calibration.

(in-package :sched)

(defconstant rt-rounds 80)
(defconstant rt-patience 30000000)       ; microseconds: a machine that stands still for so long has failed
(defconstant rt-nobody 200)              ; a slot that no thread of the test has: who sleeps there is never woken
(defconstant rt-look 100)                ; microseconds asleep between two looks, so that who is waited for gets the CPU

(declaim (type (simple-array (unsigned-byte 64) (2)) *rt-count*)
         (type (simple-array (unsigned-byte 8) (2)) *rt-ask* *rt-in*)
         (type (unsigned-byte 32) *rt-drawn*)
         (type (unsigned-byte 64) *rt-rest-from*)
         (type (unsigned-byte 8) *rt-alone* *rt-answer* *rt-exit* *rt-late*))
(defparameter *rt-count* (make-array 2 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *rt-ask* (make-array 2 :element-type '(unsigned-byte 8) :initial-element 0)) ; what a thread does next
(defparameter *rt-in* (make-array 2 :element-type '(unsigned-byte 8) :initial-element 0)) ; 1: in the middle of its call
(defparameter *rt-drawn* 0)              ; the items the unit's body ended
(defparameter *rt-alone* 0)              ; 1: a thread is alone in the machine
(defparameter *rt-answer* 0)             ; 1: the host's answer is there
(defparameter *rt-exit* 0)
(defparameter *rt-rest-from* 0)          ; when the driver asked for the rest that it waits for; 0: it asks for none
(defparameter *rt-late* 0)               ; 1: that rest did not come

(defconstant rt-draws 1)                 ; a call: two items for the unit, and wait for them
(defconstant rt-sleeps 2)                ; a call: sleep until the run stops
(defconstant rt-stops 3)                 ; a call: stop the run
(defconstant rt-runs-alone 4)            ; guest code: stop the world
(defconstant rt-looks-up 5)              ; a call: wait for the host, the lock let go, until the test answers
(defconstant rt-ends 6)                  ; a call: the thread is gone while it waits, and its host sleeps for good
(defconstant rt-starts 7)                ; a call: thread 1 is ready again, and the run stops before it has a turn
(defconstant rt-waits-for 8)             ; a call: wait for the thread that waits for the host

(defun rt-spin (usec)
  (declare (type (unsigned-byte 64) usec))
  (let ((t0 (host-sched-usec)))
    (declare (type (unsigned-byte 64) t0))
    (loop (when (>= (wrap 64 (- (host-sched-usec) t0)) usec) (return))))
  nil)

(defunit rt-draw
  :body rt-draw-item :items 4 :batch 1 :arity 2
  :role :compute :work-ns 1000000 :switches 1
  :reads (cmd) :writes (out)
  :syncs ((drain :wait-ns 12000 :late-weight 2)))
(define-unit-stream rt-draw)

(defun rt-stopped-p ()
  "the lock not held: T once the run is stopped; it sleeps a little first"
  (sched-lock-enter +sched-lc-unit-sync+)
  (when (= *sched-stop* sched-stop-running) (sched-lock-wait (host-sched-self) rt-look +sched-lc-unit-sync+))
  (let ((stop *sched-stop*))
    (declare (type (unsigned-byte 8) stop))
    (sched-lock-leave)
    (/= stop sched-stop-running)))

(defun rt-draw-item (first us)
  "the first item of a call ends once the run is stopped, so that the second finds the unit's thread parked"
  (declare (type (unsigned-byte 64) first us))
  (when (= first 1)
    (loop (when (rt-stopped-p) (return))))
  (rt-spin us)
  (setq *rt-drawn* (+ *rt-drawn* 1))
  nil)

(define-unit-runs)

(defun rt-answered-p ()
  (sched-lock-enter +sched-lc-unit-sync+)
  (when (= *rt-answer* 0) (sched-lock-wait (host-sched-self) rt-look +sched-lc-unit-sync+))
  (let ((answer *rt-answer*))
    (declare (type (unsigned-byte 8) answer))
    (sched-lock-leave)
    (= answer 1)))

(defun os-exit-p () (= *rt-exit* 1))
(defun os-slice-usec () 1000)
(defun os-busy-p () t)
(defun os-host-tick ()
  "how long the driver sleeps between two looks. SCHED-REST looks for as long as a thread is in a turn, so one that nobody
   ends is ended here, and the test fails"
  (when (and (/= *rt-rest-from* 0) (> (wrap 64 (- (host-sched-usec) *rt-rest-from*)) rt-patience))
    (setq *rt-late* 1)
    (setf (aref *thr-turn* 0) 0 (aref *thr-turn* 1) 0))
  1000)
(defun os-host-quantum (slot default)
  (declare (type (unsigned-byte 32) slot) (type (unsigned-byte 64) default) (ignore slot default))
  64)
(defun os-call-p (slot)
  (declare (type (unsigned-byte 32) slot))
  (and (/= (aref *rt-ask* slot) 0) (/= (aref *rt-ask* slot) rt-runs-alone)))
(defun os-call (slot)
  (declare (type (unsigned-byte 32) slot))
  (let ((what (aref *rt-ask* slot)))
    (declare (type (unsigned-byte 8) what))
    (setf (aref *rt-ask* slot) 0 (aref *rt-in* slot) 1
          (aref *rt-count* slot) (+ (aref *rt-count* slot) 1)) ; the run counts a call as one instruction
    (cond ((= what rt-draws)
           (rt-draw-push-locked 1 200)
           (rt-draw-push-locked 0 1000)
           (rt-draw-sync-locked))
          ((= what rt-sleeps)
           (loop (when (/= *sched-stop* sched-stop-running) (return)) (sched-lock-wait slot 1000 +sched-lc-step+)))
          ((= what rt-looks-up)
           (sched-host-away (slot) (loop (when (rt-answered-p) (return)))))
          ((= what rt-waits-for)
           (loop (when (= *rt-answer* 1) (return)) (sched-host-away-wait 1000)))
          ((= what rt-ends)
           (setf (aref *rt-in* slot) 0 (aref *thr-state* slot) thread-free)
           (unless (sched-host-yield-wait slot)
             (setf (aref *thr-host* slot) 0)
             (sched-lock-signal thread-max)
             (loop (host-sched-wait rt-nobody 0))))
          ((= what rt-starts)
           (setf (aref *thr-state* 1) thread-ready)
           (setq *thr-ready-dirty* 1 *sched-spawn-pending* 1)))
    (setf (aref *rt-in* slot) 0)
    (if (= slot 0) sched-stop-hle-todo sched-stop-syscall-todo)))
(defun os-step (slot budget)
  (declare (type (unsigned-byte 32) slot) (type (unsigned-byte 64) budget) (ignore budget))
  (when (= (aref *rt-ask* slot) rt-runs-alone)
    (setf (aref *rt-ask* slot) 0)
    (sched-stop-world)
    (setq *rt-alone* 1)
    (loop (when (rt-stopped-p) (return)))
    (rt-spin 500)
    (setq *rt-alone* 0)
    (sched-resume-world))
  (setf (aref *rt-count* slot) (+ (aref *rt-count* slot) 1))
  1)

(defun rt-fail (round msg)
  (declare (type (unsigned-byte 32) round))
  (host-write-string "FAIL round ")
  (host-write-udec round)
  (host-write-string ": ")
  (host-write-string msg)
  (host-newline)
  ;; the machine as it stands then: the threads' hosts, turns, calls and orders, the unit's, the stop
  (host-write-string "hosts ") (host-write-udec (+ (* 10 (aref *thr-host* 0)) (aref *thr-host* 1)))
  (host-write-string " turns ") (host-write-udec (+ (* 10 (aref *thr-turn* 0)) (aref *thr-turn* 1)))
  (host-write-string " in ") (host-write-udec (+ (* 10 (aref *rt-in* 0)) (aref *rt-in* 1)))
  (host-write-string " asked ") (host-write-udec (+ (* 10 (aref *rt-ask* 0)) (aref *rt-ask* 1)))
  (host-write-string " unit thread ") (host-write-udec *rt-draw-thread*)
  (host-write-string " host ") (host-write-udec (aref *unit-host* (aref *unit-worker* 0)))
  (host-write-string " busy ") (host-write-udec *rt-draw-busy*)
  (host-write-string " queued ") (host-write-udec *rt-draw-q-count*)
  (host-write-string " waiters ") (host-write-udec *rt-draw-waiters*)
  (host-write-string " drawn ") (host-write-udec *rt-drawn*)
  (host-write-string " stop ") (host-write-udec *sched-stop*)
  (host-write-string " world ") (host-write-udec *sched-world-stop*)
  (host-newline)
  nil)

(defun rt-ask (slot what)
  (declare (type (unsigned-byte 32) slot) (type (unsigned-byte 8) what))
  (sched-lock-enter +sched-lc-loop+)
  (setf (aref *rt-ask* slot) what)
  (sched-lock-leave)
  nil)

(defun rt-there-p (way)
  "T once the round's threads are where it wants them"
  (declare (type (unsigned-byte 32) way))
  (let ((t0 (host-sched-usec)) (there 0))
    (declare (type (unsigned-byte 64) t0) (type (unsigned-byte 8) there))
    (loop
      (sched-lock-enter +sched-lc-loop+)
      (when (cond ((= way 1) (and (= (aref *rt-in* 0) 1) (= (aref *rt-in* 1) 1)))
                  ((= way 2) (= *rt-alone* 1))
                  ((= way 4) (= (aref *rt-in* 0) 1))
                  ((= way 5) (= (aref *thr-host* 1) 0))
                  ((= way 6) (= *rt-drawn* 1))
                  (t (and (= (aref *rt-in* 0) 1) (= *rt-draw-busy* 1) (= *rt-draw-q-count* 1) (> *rt-draw-waiters* 0))))
        (setq there 1))
      (when (= there 0) (sched-lock-wait thread-max rt-look +sched-lc-loop+))
      (sched-lock-leave)
      (when (= there 1) (return t))
      (when (> (wrap 64 (- (host-sched-usec) t0)) rt-patience) (return nil)))))

(defun rt-run-to-stop ()
  "runs, each one a slice, until one ends for another reason than its time (or RT-PATIENCE has gone) -> their instructions"
  (let ((t0 (host-sched-usec)) (n 0))
    (declare (type (unsigned-byte 64) t0 n))
    (loop
      (setq n (+ n (sched-loop #xFFFFFFFFFFFFFFFF)))
      (when (or (/= *sched-end* sched-stop-max-steps) (> (wrap 64 (- (host-sched-usec) t0)) rt-patience))
        (return n)))))

(defun rt-rest ()
  "SCHED-REST, no longer than RT-PATIENCE (*RT-LATE*)"
  (setq *rt-rest-from* (host-sched-usec))
  (let ((n (sched-rest)))
    (declare (type (unsigned-byte 64) n))
    (setq *rt-rest-from* 0)
    n))

(defun rt-state ()
  "what a thread at work would change, as one number, with the top bit when one is in a call or alone"
  (sched-lock-enter +sched-lc-loop+)
  (let ((s (wrap 63 (+ (* 1000003 *rt-drawn*) (aref *rt-count* 0) (aref *rt-count* 1))))
        (in (or (= (aref *rt-in* 0) 1) (= (aref *rt-in* 1) 1) (= *rt-alone* 1)
                (/= *rt-draw-busy* 0) (/= *rt-draw-q-count* 0) (/= *sched-world-stop* 0))))
    (declare (type (unsigned-byte 64) s))
    (sched-lock-leave)
    (if in (logior s (ash 1 63)) s)))

(define-entry main "main" ()
  (let ((total 0))
    (declare (type (unsigned-byte 64) total))
    (sched-host-set 1)
    (sched-threads-reset)
    (sched-reset)
    ;; four cores whatever the host has, so that the unit gets a thread of its own
    (setf (ccrt-nclusters *sched-conc-table*) 1
          (ccrt-total-cores *sched-conc-table*) 4)
    (sched-conc-set-cluster 0 0 4 4000 15 0)
    (rt-draw-stream-reset)
    ;; 0. the unit's thread comes to life while the calibration's probe is on, and in its last order: a thread that took
    ;; itself for the probe's worker would end at once
    (setq *sched-probe-active* 1 *sched-probe-cmd* 3)
    (rt-draw-thread-start)
    (unless (= *rt-draw-thread* 1)
      (rt-fail 0 "the unit has no thread of its own")
      (return-from main nil))
    (sched-lock-enter +sched-lc-loop+)
    (rt-draw-push-locked 0 0)
    (sched-lock-leave)
    (unless (rt-there-p 6)
      (rt-fail 0 "the unit's thread, started while the calibration ran, serves no item")
      (return-from main nil))
    (setq *sched-probe-active* 0 *sched-probe-cmd* 0)
    (setf (aref *thr-state* 0) thread-ready (aref *thr-state* 1) thread-ready)
    (setq *thr-ready-dirty* 1 *sched-until* #xFFFFFFFFFFFFFFFF *sched-run-on* 1)
    ;; on a busy machine a slice can be over before its first turn, which starts the threads' hosts: another run then
    (loop
      (setq total (+ total (sched-loop #xFFFFFFFFFFFFFFFF)))
      (when (and (= (aref *thr-host* 0) 1) (= (aref *thr-host* 1) 1)) (return)))
    (dotimes (round rt-rounds)
      (let ((way (logand round 3)) (told0 0) (told1 0))
        (declare (type (unsigned-byte 32) way told0 told1))
        ;; 1. the threads into the middle of their turns
        (cond ((= way 1) (rt-ask 0 rt-sleeps) (rt-ask 1 rt-sleeps))
              ((= way 2) (rt-ask 0 rt-runs-alone))
              (t (rt-ask 0 rt-draws)))
        (unless (rt-there-p way)
          (rt-fail round "a thread did not come to its place")
          (return-from main nil))
        ;; 2. the rest, asked for while they run on, or after a run that the other thread stopped
        (when (= way 3)
          (rt-ask 1 rt-stops)
          (setq total (+ total (rt-run-to-stop)))
          (unless (and (= *sched-end* sched-stop-syscall-todo) (= *sched-stop-slot* 2))
            (rt-fail round "another stop than the other thread's ended the run")
            (return-from main nil)))
        (setq total (+ total (rt-rest)))
        (let ((s (rt-state)))
          (declare (type (unsigned-byte 64) s))
          (when (logbitp 63 s)
            (rt-fail round "a thread is in the middle of its turn at rest")
            (return-from main nil))
          (rt-spin 2000)
          (unless (= s (rt-state))
            (rt-fail round "a thread runs at rest")
            (return-from main nil)))
        ;; 3. the stops of the calls that ended meanwhile, one a run
        (dotimes (k (cond ((= way 1) 2) ((= way 2) 0) (t 1)))
          (setq total (+ total (rt-run-to-stop)))
          (cond ((and (= *sched-end* sched-stop-hle-todo) (= *sched-stop-slot* 1)) (setq told0 (+ told0 1)))
                ((and (= *sched-end* sched-stop-syscall-todo) (= *sched-stop-slot* 2)) (setq told1 (+ told1 1)))
                (t (rt-fail round "the stop of a call that ended before the rest was lost")
                   (return-from main nil))))
        (unless (and (= told0 (if (= way 2) 0 1)) (= told1 (if (= way 1) 1 0)))
          (rt-fail round "a stop was told twice, and another not at all")
          (return-from main nil))
        (setq total (+ total (sched-loop #xFFFFFFFFFFFFFFFF)))
        (unless (= *sched-end* sched-stop-max-steps)
          (rt-fail round "a stop was told twice")
          (return-from main nil))))
    ;; 4. a wait for the host, and a thread that waits for that one: the rest waits for neither, and the host's answer
    ;; ends no call at rest
    (rt-ask 0 rt-looks-up)
    (rt-ask 1 rt-waits-for)
    (unless (rt-there-p 1)
      (rt-fail rt-rounds "a thread did not come to its place")
      (return-from main nil))
    (setq total (+ total (rt-rest)))
    (when (= *rt-late* 1)
      (rt-fail rt-rounds "the rest waited for the host")
      (return-from main nil))
    (sched-lock-enter +sched-lc-loop+)
    (setq *rt-answer* 1)
    (sched-lock-leave)
    (rt-spin 2000)
    (sched-lock-enter +sched-lc-loop+)
    (let ((in (+ (aref *rt-in* 0) (aref *rt-in* 1))))
      (declare (type (unsigned-byte 32) in))
      (sched-lock-leave)
      (unless (= in 2)
        (rt-fail rt-rounds "the host's answer ended a call at rest")
        (return-from main nil)))
    (let ((told 0))
      (declare (type (unsigned-byte 32) told))
      (dotimes (k 2)
        (setq total (+ total (rt-run-to-stop)))
        (cond ((and (= *sched-end* sched-stop-hle-todo) (= *sched-stop-slot* 1)) (setq told (logior told 1)))
              ((and (= *sched-end* sched-stop-syscall-todo) (= *sched-stop-slot* 2)) (setq told (logior told 2)))))
      (unless (= told 3)
        (rt-fail rt-rounds "the stop of a call that waited for the host was lost")
        (return-from main nil)))
    ;; 5. a thread that ended inside a call, and the slot's next one, started in a stopped run: at rest before its first turn
    (setq total (+ total (sched-loop #xFFFFFFFFFFFFFFFF)))
    (rt-ask 1 rt-ends)
    (unless (rt-there-p 5)
      (rt-fail rt-rounds "a thread did not end")
      (return-from main nil))
    (rt-ask 0 rt-starts)
    (setq total (+ total (rt-run-to-stop)))
    (unless (and (= *sched-end* sched-stop-hle-todo) (= *sched-stop-slot* 1))
      (rt-fail rt-rounds "the stop of the call that starts a thread was lost")
      (return-from main nil))
    (setq total (+ total (rt-rest)))
    (when (= *rt-late* 1)
      (rt-fail rt-rounds "a slot whose thread had ended was still in a turn")
      (return-from main nil))
    (let ((before (aref *rt-count* 1)) (t0 (host-sched-usec)))
      (declare (type (unsigned-byte 64) before t0))
      (loop
        (setq total (+ total (sched-loop #xFFFFFFFFFFFFFFFF)))
        (setq total (+ total (rt-rest)))
        (when (/= before (aref *rt-count* 1)) (return))
        (when (> (wrap 64 (- (host-sched-usec) t0)) rt-patience)
          (rt-fail rt-rounds "the slot's next thread does not run")
          (return-from main nil))))
    ;; 6. the end, and every instruction counted once
    (sched-lock-enter +sched-lc-loop+)
    (setq *rt-exit* 1)
    (sched-lock-leave)
    (setq total (+ total (sched-loop #xFFFFFFFFFFFFFFFF)))
    (setq total (+ total (rt-rest)))
    ;; an item that the unit's own thread ran counts one too, one that a call ran itself does not
    (unless (<= (wrap 64 (- total (+ (aref *rt-count* 0) (aref *rt-count* 1)))) *rt-drawn*)
      (rt-fail rt-rounds "instructions were lost or counted twice")
      (return-from main nil))
    ;; 7. a reset leaves no slot in a turn (slot 2: no host thread, whose end would clear it too)
    (setf (aref *thr-turn* 2) 1)
    (sched-threads-reset)
    (unless (= (aref *thr-turn* 2) 0)
      (rt-fail rt-rounds "a slot is in a turn after a reset")
      (return-from main nil))
    (host-write-string "lower_sched_rest_in_turn: PASS")
    (host-newline)
    nil))
