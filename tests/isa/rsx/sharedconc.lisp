;;;; sharedconc.lisp - lines that a thread notes in a surface's memory while the RSX's thread takes them: none is lost.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Lowered, with host threads. A unit's worker is the SPU: it notes each line of a surface once (RSX-SHARED-MOVED).
;;;; The main thread asks and takes meanwhile, as before each draw, and once more when the worker is done. Each line must
;;;; have been taken once by then. Nothing here reads the memory itself.

(in-package :sched)

(defconstant +surface+ #x30100000)
(defconstant +bytes+ #x20000)           ; two pieces, 1024 lines
(defconstant +rounds+ 6000)

(declaim (type (unsigned-byte 64) *noted-round*))
(defparameter *noted-round* 0 "the last round whose lines are all noted")

(defunit spu
  :body spu-item :items 32 :batch 1 :arity 2
  :role :compute :work-ns 80000 :switches 1
  :reads (cmd) :writes (out)
  :syncs ((drain :wait-ns 12000 :late-weight 2)))
(define-unit-stream spu)

(defun spu-item (round bytes)
  (declare (type (unsigned-byte 64) round bytes))
  (dotimes (k (ash bytes -7))
    (isa.rsx:rsx-shared-moved nil (+ +surface+ (* 128 k)) 128))
  (order-accesses :ss)
  (setq *noted-round* round)
  nil)

(define-unit-runs)

(defun taken-lines ()
  "how many lines a draw takes, when something is new"
  (let ((got 0))
    (declare (type (unsigned-byte 32) got))
    (when (= (isa.rsx:rsx-shared-new-p 1) 1)
      (let ((n (isa.rsx:rsx-shared-take +surface+ +bytes+)))
        (declare (type (unsigned-byte 32) n))
        (unless (= n 0)
          (dotimes (k (ash +bytes+ -7))
            (setq got (+ got (isa.rsx:rsx-shared-taken-p (+ +surface+ (* 128 k)))))))
        (isa.rsx:rsx-shared-return +surface+ +bytes+ n)))
    got))

(define-entry main "main" ()
  (let ((lost 0) (more 0) (asked 0))
    (declare (type (unsigned-byte 64) lost more asked))
    (sched-threads-reset)
    (sched-reset)
    ;; four cores, so that the unit has a thread on a small runner too
    (setf (ccrt-nclusters *sched-conc-table*) 1
          (ccrt-total-cores *sched-conc-table*) 4)
    (sched-conc-set-cluster 0 0 4 4000 15 0)
    (spu-stream-reset)
    (spu-thread-start)
    (unless (= *spu-thread* 1) (host-write-string "no thread") (host-newline))
    (isa.rsx:rsx-shared-note +surface+ +bytes+)
    (loop for round of-type (unsigned-byte 64) from 1 to +rounds+
          do (let ((got 0))
               (declare (type (unsigned-byte 32) got))
               (spu-push round +bytes+)
               (loop
                 (order-accesses :ll)
                 (when (= *noted-round* round) (return))
                 (setq asked (+ asked 1) got (+ got (taken-lines))))
               (spu-sync)
               (setq got (+ got (taken-lines)))
               (if (< got (ash +bytes+ -7))
                   (setq lost (+ lost (- (ash +bytes+ -7) got)))
                   (setq more (+ more (- got (ash +bytes+ -7)))))))
    (host-write-string "lines noted ") (host-write-udec (* +rounds+ (ash +bytes+ -7)))
    (host-write-string ", lost ") (host-write-udec lost)
    (host-write-string ", taken twice ") (host-write-udec more)
    (host-write-string (if (> asked +rounds+) ", asked meanwhile" ", not asked meanwhile")) (host-newline))
  ;; the worker rests before the process ends
  (sched-lock-enter +sched-lc-loop+)
  (setq *sched-stop* sched-stop-exit)
  (sched-lock-broadcast)
  (loop while (= (aref *unit-parked* 0) 0) do
    (sched-lock-wait thread-max 1000 +sched-lc-loop+))
  (sched-lock-leave)
  nil)
