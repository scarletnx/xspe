;;;; fskeep.lisp - regression test for #5852: overlapping FS-WITH-LOCK-KEPT across two host threads.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :sys.ps3.lv2)

(declaim (type (simple-array (unsigned-byte 32) (8)) *au-out*))
(defparameter *au-out* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))

;; a thread that reads a file with the lock kept (prx.lisp:584, trophy.lisp:374, imgdec.lisp:184) while another
;; read of the disc is under way
(defun sched:os-setup (slot)
  (declare (type (unsigned-byte 32) slot))
  (fs-with-lock-kept (fs-disc-wait-idle))
  (setf (aref *au-out* slot) 1
        (aref sched:*thr-state* slot) sched:thread-free)
  nil)
(defun sched:os-step (slot max)
  (declare (type (unsigned-byte 32) slot) (type (unsigned-byte 64) max) (ignorable slot max))
  1)
(defun sched:os-call-p (slot) (declare (type (unsigned-byte 32) slot) (ignorable slot)) nil)
(defun sched:os-fault-p (slot) (declare (type (unsigned-byte 32) slot) (ignorable slot)) nil)

(define-entry main "main" ()
  (sched-host-set 1)
  (sched-threads-reset)
  (setq sched:*sched-stop* sched:sched-stop-running)
  (let ((stuck 0) (rounds 20))
    (declare (type (unsigned-byte 32) stuck rounds))
    (dotimes (r rounds)
      (sched-lock-enter +sched-lc-loop+)
      (setq *fs-disc-busy* 1)
      (dotimes (i fs-keep-slots) (setf (aref *fs-keep-lock* i) 0))
      (setf (aref *au-out* 1) 0 (aref *au-out* 2) 0)
      (sched-lock-leave)
      (dotimes (k 2)
        (sched-lock-enter +sched-lc-loop+)
        (setf (aref sched:*thr-fresh* (+ k 1)) 1 (aref sched:*thr-host* (+ k 1)) 1
              (aref sched:*thr-state* (+ k 1)) sched:thread-ready)
        (sched-lock-leave)
        (sched::host-sched-start (+ k 1))
        (loop
          (sched-lock-enter +sched-lc-loop+)
          (when (>= *fs-waiters* (+ k 1))
            (sched-lock-leave)
            (return))
          (sched-lock-wait thread-max 1000 +sched-lc-loop+)
          (sched-lock-leave)))
      ;; the read under way ends
      (sched-lock-enter +sched-lc-loop+)
      (fs-disc-release)
      (loop
        (when (and (= (aref *au-out* 1) 1) (= (aref *au-out* 2) 1)
                   (= (aref sched:*thr-host* 1) 0) (= (aref sched:*thr-host* 2) 0))
          (return))
        (sched-lock-wait thread-max 1000 +sched-lc-loop+))
      (let ((any 0))
        (declare (type (unsigned-byte 8) any))
        (dotimes (i fs-keep-slots)
          (when (/= (aref *fs-keep-lock* i) 0) (setq any 1)))
        (unless (= any 0) (setq stuck (+ stuck 1))))
      (sched-lock-leave))
    (host-write-string "rounds that left *fs-keep-lock* at 1 with nobody in a kept section: ")
    (host-write-udec stuck) (host-write-string " of ") (host-write-udec rounds) (host-newline))
  nil)
