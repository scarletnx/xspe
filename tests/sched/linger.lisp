;;;; linger.lisp - lowered :threads-host test: a wait in a unit's turn loses no ring, and gives up when its time is over.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; SCHED-LINGER-UNTIL reads the bell, then looks, then rests. The order that loses a ring is the change right after the
;;;; look: so here the look itself makes the change, once it has seen that there was none, and rings. Read in any other
;;;; order the ring is behind the reading, and the rest lasts its whole turn, which the plan's table makes a second.

(in-package :sched)

(declaim (type (unsigned-byte 32) *lg-word* *lg-looks* *lg-late*) (type (unsigned-byte 64) *lg-spent*))
(defparameter *lg-word* 0)
(defparameter *lg-looks* 0)
(defparameter *lg-late* 0 "waits that lasted as long as a turn")
(defparameter *lg-spent* 0)

(defun os-setup (slot) (declare (type (unsigned-byte 32) slot) (ignore slot)) nil)
(defun os-unit-ready-p (u) (declare (type (unsigned-byte 32) u) (ignore u)) nil)
(defun os-unit-recheck (u) (declare (type (unsigned-byte 32) u) (ignore u)) 0)
(defun os-unit-begin (u) (declare (type (unsigned-byte 32) u) (ignore u)) nil)
(defun os-unit-run (u max) (declare (type (unsigned-byte 32) u) (type (unsigned-byte 64) max) (ignore u max)) 0)
(defun os-unit-end (u n) (declare (type (unsigned-byte 32) u) (type (unsigned-byte 64) n) (ignore u n)) nil)
(defun os-unit-role (u) (declare (type (unsigned-byte 32) u) (ignore u)) +cc-role-compute+)

(defun lg-look (change-p)
  "is the word set? When not, and CHANGE-P is 1, it's set and rung for right after this look"
  (declare (type (unsigned-byte 32) change-p))
  (let ((was *lg-word*))
    (declare (type (unsigned-byte 32) was))
    (setq *lg-looks* (+ *lg-looks* 1))
    (when (and (= was 0) (= change-p 1))
      (setq *lg-word* 1)
      (sched-unit-ring 3))
    (= was 1)))

(defun lg-say (what v)
  (declare (type string what) (type (unsigned-byte 32) v))
  (host-write-string what) (host-write-string " ") (host-write-udec v) (host-newline)
  nil)

(define-entry main "main" ()
  (sched-host-set 1)
  (sched-threads-reset)
  (setq *sched-stop* sched-stop-running)
  (sched-conc-ensure-init)
  ;; a sleep costs a second here, and a turn of the rest is as long
  (setf (ccrt-kernel-wait-ns *sched-conc-table*) 1000000000 (ccrt-handoff-ns *sched-conc-table*) 1000
        (ccrt-handoff-p99-ns *sched-conc-table*) 0 (ccrt-spin-turn-ns *sched-conc-table*) 1000000000
        (ccrt-mwait-turn-ns *sched-conc-table*) 0)
  (let ((ended 0) (spent 0))
    (declare (type (unsigned-byte 32) ended) (type (unsigned-byte 64) spent))
    (dotimes (k 1000)
      (setq *lg-word* 0)
      (when (sched-linger-until (3 spent) (lg-look 1) nil) (setq ended (+ ended 1)))
      (when (>= spent 500000000) (setq *lg-late* (+ *lg-late* 1)) (return)))
    (lg-say "ended by a ring right after the look:" ended)
    (lg-say "of them a turn late:" *lg-late*)
    ;; what is there already costs no rest
    (setq *lg-word* 1 *lg-looks* 0)
    (lg-say "there already:" (if (and (sched-linger-until (3 spent) (lg-look 0) nil) (= spent 0) (= *lg-looks* 1)) 1 0))
    ;; nobody rings: the plan's time, then NIL
    (setf (ccrt-kernel-wait-ns *sched-conc-table*) 1000000 (ccrt-spin-turn-ns *sched-conc-table*) 1000)
    (setq *lg-word* 0)
    (lg-say "nobody rang, given up:" (if (sched-linger-until (3 spent) (lg-look 0) nil) 0 1))
    (lg-say "after the plan's time or more:" (if (>= spent (sched-linger-budget 3)) 1 0))
    ;; a stop ends it at the first look
    (setq *sched-world-stop* 1)
    (lg-say "the world stops:" (if (or (sched-linger-until (3 spent) (lg-look 0) nil) (> spent 0)) 0 1))
    (setq *sched-world-stop* 0)
    ;; most waits long: the next one sleeps at once; most short again: it stays
    (dotimes (k 32) (sched-linger-observe 3 50000000 1))
    (lg-say "budget after long waits:" (if (= (sched-linger-budget 3) 0) 0 1))
    (dotimes (k 64) (sched-linger-observe 3 2000 0))
    (lg-say "budget after short waits:" (if (= (sched-linger-budget 3) 0) 0 1))
    ;; more threads awake than the host has CPUs: who ends the wait may need this one
    (let ((was *sched-unlocked*))
      (setq *sched-unlocked* (+ (sched-conc-host-threads-detected) 1))
      (lg-say "budget with every CPU taken:" (if (= (sched-linger-budget 3) 0) 0 1))
      (setq *sched-unlocked* was)))
  nil)
