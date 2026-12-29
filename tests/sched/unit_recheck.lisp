;;;; unit_recheck.lisp - lowered :threads-host test: UNIT-RECHECK-READY loops immediately without sleeping.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sched)

(declaim (type (unsigned-byte 32) *ur-active-unit* *ur-target* *ur-runs* *ur-rechecks* *ur-shared-mode*)
         (type (simple-array (unsigned-byte 8) (3)) *ur-ready*))
(defparameter *ur-active-unit* 0)
(defparameter *ur-target* 0)
(defparameter *ur-runs* 0)
(defparameter *ur-rechecks* 0)
(defparameter *ur-shared-mode* 0)
(defparameter *ur-ready* (make-array 3 :element-type '(unsigned-byte 8) :initial-element 0))

(defun os-setup (slot) (declare (type (unsigned-byte 32) slot) (ignore slot)) nil)

(defun os-unit-ready-p (u)
  (declare (type (unsigned-byte 32) u))
  (and (< u 3) (= (aref *ur-ready* u) 1)))

(defun os-unit-recheck (u)
  (declare (type (unsigned-byte 32) u))
  (cond ((and (= u *ur-active-unit*) (< *ur-runs* *ur-target*))
         (setq *ur-rechecks* (+ *ur-rechecks* 1))
         (setf (aref *ur-ready* u) 1)
         unit-recheck-ready)
        ;; In shared-worker mode, sibling units before and after *ur-active-unit* return a
        ;; positive timeout so sched-worker-recheck must explicitly propagate UNIT-RECHECK-READY
        ;; rather than taking min(1000, #xFFFFFFFFFFFFFFFF).
        ((and (= *ur-shared-mode* 1) (< u 3) (< *ur-runs* *ur-target*))
         1000)
        (t 0)))

(defun os-unit-begin (u)
  (declare (type (unsigned-byte 32) u))
  (when (< u 3)
    (setf (aref *ur-ready* u) 0))
  nil)

(defun os-unit-run (u max)
  (declare (type (unsigned-byte 32) u) (type (unsigned-byte 64) max) (ignore u max))
  1)

(defun os-unit-end (u n)
  (declare (type (unsigned-byte 32) u) (type (unsigned-byte 64) n) (ignore u n))
  (setq *ur-runs* (+ *ur-runs* 1))
  (when (>= *ur-runs* *ur-target*)
    (sched-lock-signal thread-max))
  nil)

(defun ur-run-phase (unit target shared)
  "Run TARGET turns on UNIT (SHARED=1 packs units 0, 1 and 2 onto worker 0) where turns 1..TARGET-1 become ready in os-unit-recheck."
  (declare (type (unsigned-byte 32) unit target shared))
  (sched-lock-enter +sched-lc-ext+)
  (setq *ur-shared-mode* shared)
  (when (= shared 1)
    (setf (aref *unit-worker* 0) 0
          (aref *unit-worker* 1) 0
          (aref *unit-worker* 2) 0)
    (setq *unit-shared-mask* (logior *unit-shared-mask* 1)))
  (setf (aref *sched-lock-calls* +sched-lc-unit+) 0)
  (setq *ur-active-unit* unit
        *ur-target* target
        *ur-runs* 0
        *ur-rechecks* 0)
  (setf (aref *ur-ready* unit) 1)
  (sched-unit-wake unit)
  (loop while (< *ur-runs* target) do
    (sched-lock-wait thread-max 1000 +sched-lc-ext+))
  (let ((runs *ur-runs*)
        (rechecks *ur-rechecks*)
        (calls (aref *sched-lock-calls* +sched-lc-unit+)))
    (declare (type (unsigned-byte 32) runs rechecks) (type (unsigned-byte 64) calls))
    (sched-lock-leave)
    (if (and (= runs target) (= rechecks (- target 1)) (<= calls (+ target 3)))
        1
        0)))

(define-entry main "main" ()
  (sched-host-set 1)
  (sched-threads-reset)
  (setq *sched-lock-prof* 1
        *sched-stop* sched-stop-running)
  (let ((ok1 (ur-run-phase 0 200 0))
        (ok2 (ur-run-phase 1 200 1)))
    (declare (type (unsigned-byte 32) ok1 ok2))
    (sched-lock-enter +sched-lc-ext+)
    (setq *sched-stop* sched-stop-exit)
    (sched-lock-leave)
    (if (and (= ok1 1) (= ok2 1))
        (host-write-string "lower_sched_unit_recheck: PASS")
        (host-write-string "lower_sched_unit_recheck: FAIL"))
    (host-newline))
  nil)
