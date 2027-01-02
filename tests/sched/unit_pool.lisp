;;;; unit_pool.lisp - lowered :threads-host test: a declared unit never runs on a worker of the system's own units.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The system keeps slots 0 and 1 for two units of its own (DEFINE-UNIT-SLOT-BASE), as the PS3 keeps 16 for its SPUs,
;;;; and declares a stream unit. The host has too few threads for the stream unit's number to lie in the budget. Each
;;;; own unit's turn ends only when the stream unit has run an item that was pushed during that turn, and the item ends
;;;; only when both have begun: the order that a shared worker can't do. A turn gives up after PT-GIVE-UP-US.

(in-package :sched)

(defconstant pt-give-up-us 1000000)   ; a round is some microseconds' work, so only a turn that can't end waits this long
(define-unit-slot-base 2)

(declaim (type (unsigned-byte 32) *pt-begun* *pt-items* *pt-want* *pt-gave-up* *pt-turns*)
         (type (simple-array (unsigned-byte 8) (2)) *pt-ready*))
(defparameter *pt-begun* 0 "own units in a turn now")
(defparameter *pt-items* 0 "items that the stream unit ran")
(defparameter *pt-want* 0 "own units with a turn to run in this round")
(defparameter *pt-gave-up* 0)
(defparameter *pt-turns* 0)
(defparameter *pt-ready* (make-array 2 :element-type '(unsigned-byte 8) :initial-element 0))

(defunit pool-card
  :body pool-card-item :items 32 :batch 1 :arity 1
  :role :compute :switches 1
  :reads (cmd) :writes (out)
  :syncs ((drain :wait-ns 12000 :late-weight 2)))
(define-unit-stream pool-card)

(defun pt-look (what)
  "a word of the test, read with the machine lock (the caller does not hold it)"
  (declare (type (unsigned-byte 32) what))
  (sched-unit-locked (if (= what 0) *pt-begun* *pt-items*)))

(defun pt-until (what least)
  "wait until the word WHAT is LEAST or more -> 1, or 0 after PT-GIVE-UP-US"
  (declare (type (unsigned-byte 32) what least))
  (let ((t0 (host-sched-usec)))
    (declare (type (unsigned-byte 64) t0))
    (loop
      (when (>= (pt-look what) least) (return 1))
      (when (> (- (host-sched-usec) t0) pt-give-up-us) (return 0)))))

(defun pool-card-item (a0)
  (declare (type (unsigned-byte 64) a0) (ignore a0))
  (let ((ok (pt-until 0 *pt-want*)))
    (declare (type (unsigned-byte 32) ok))
    (sched-unit-locked
      (when (= ok 0) (setq *pt-gave-up* (+ *pt-gave-up* 1)))
      (setq *pt-items* (+ *pt-items* 1))
      0))
  nil)

(define-unit-runs :prefix pt-)

(defun os-setup (slot) (declare (type (unsigned-byte 32) slot) (ignore slot)) nil)
(defun os-unit-ready-p (u)
  (declare (type (unsigned-byte 32) u))
  (if (< u 2) (= (aref *pt-ready* u) 1) (pt-os-unit-ready-p u)))
(defun os-unit-recheck (u) (declare (type (unsigned-byte 32) u) (ignore u)) 0)
(defun os-unit-begin (u)
  (declare (type (unsigned-byte 32) u))
  (if (< u 2)
      (progn (setf (aref *pt-ready* u) 0) (setq *pt-begun* (+ *pt-begun* 1)))
      (pt-os-unit-begin u))
  nil)
(defun os-unit-run (u max)
  (declare (type (unsigned-byte 32) u) (type (unsigned-byte 64) max))
  (if (< u 2)
      (let ((ok (pt-until 1 1)))
        (declare (type (unsigned-byte 32) ok))
        (sched-unit-locked
          (when (= ok 0) (setq *pt-gave-up* (+ *pt-gave-up* 1)))
          0)
        1)
      (pt-os-unit-run u max)))
(defun os-unit-end (u n)
  (declare (type (unsigned-byte 32) u) (type (unsigned-byte 64) n))
  (if (< u 2)
      (progn (setq *pt-begun* (- *pt-begun* 1) *pt-turns* (+ *pt-turns* 1))
             (sched-lock-signal thread-max))
      (pt-os-unit-end u n))
  nil)
(defun os-unit-role (u) (declare (type (unsigned-byte 32) u)) (if (< u 2) +cc-role-compute+ (pt-os-unit-role u)))

(defun pt-round (own)
  "OWN units of the system's take a turn each, and the stream unit gets one item once they are in it"
  (declare (type (unsigned-byte 32) own))
  (sched-lock-enter +sched-lc-ext+)
  (setq *pt-items* 0 *pt-turns* 0 *pt-want* own)
  (dotimes (u own) (setf (aref *pt-ready* u) 1) (sched-unit-wake u))
  (sched-lock-leave)
  (pt-until 0 own)
  (pool-card-push 1)
  (pool-card-sync)
  (sched-lock-enter +sched-lc-ext+)
  (loop while (< *pt-turns* own) do (sched-lock-wait thread-max 1000 +sched-lc-ext+))
  (sched-lock-leave)
  nil)

(defun pt-host (threads)
  "one run on a host of THREADS threads, by the plan's table"
  (declare (type (unsigned-byte 32) threads))
  (sched-threads-reset)
  (setf (ccrt-nclusters *sched-conc-table*) 1 (ccrt-total-cores *sched-conc-table*) threads)
  (sched-conc-set-cluster 0 0 threads 4000 0 0)
  (setq *sched-stop* sched-stop-running *pt-gave-up* 0)
  (pool-card-stream-reset)
  (pool-card-thread-arm)
  (dotimes (k 20)
    (when (= *pt-gave-up* 0) (pt-round 1))
    (when (= *pt-gave-up* 0) (pt-round 2)))
  (host-write-string "host threads ") (host-write-udec threads)
  (host-write-string ": budget ") (host-write-udec (sched-conc-unit-worker-budget))
  (host-write-string ", worker of unit 2: ") (host-write-udec (aref *unit-worker* 2))
  (host-write-string ", turns that gave up: ") (host-write-udec *pt-gave-up*)
  (host-newline)
  ;; the next run may put the unit elsewhere: no worker is in a turn now, and each stays parked on its own wait
  (pool-card-thread-rest)
  nil)

(define-entry main "main" ()
  (sched-host-set 1)
  (sched-threads-reset)
  (pt-host 2)
  (pt-host 3)
  (pt-host 12)
  ;; a unit's turn that ran something is a notice (a periodic handler waits for its readers, table.lisp)
  (unless (> *sched-unit-notices* 0)
    (host-write-string "FAIL unit-turns-give-no-notice")
    (host-newline)
    (host-exit-status 1))
  nil)
