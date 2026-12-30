;;;; wordwait.lisp - host threads that sleep and wake each other: is a wake ever lost, does a deadline ever hide one?
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; tests/core/waitmodel.lisp proves the order of the steps; this runs the functions of the host, unix.c's or, with the
;;;; layer of src/hostisa/wait/wordbody.lisp, those on a word. Every wait here has a deadline of five seconds that no
;;;; wake needs: a wait that ends by it although what it waited for is there has lost its wake, and is counted. A
;;;; scheduler that looks again each millisecond would never show it. The words count up from just below 2^31 and from just
;;;; below 2^32, so that the scenes go past both.

(in-package :sched)

(defconstant +wt-long+ 5000000)
(defconstant +wt-shared+ 100)               ; a who on which four threads wait at once
(defconstant +wt-lost+ 3)                   ; so many wakes lost say enough: from then on each wait looks again by itself

(declaim (type u32 *wt-threads* *wt-turn* *wt-live* *wt-late* *wt-stop* *wt-left* *wt-gen* *wt-here* *wt-permits*
               *wt-taken* *wt-job* *wt-pin* *wt-bad* *wt-lost*))
(defparameter *wt-threads* 0)
(defparameter *wt-turn* 0)
(defparameter *wt-live* 0)
(defparameter *wt-late* 0)
(defparameter *wt-stop* 0)
(defparameter *wt-left* 0)
(defparameter *wt-gen* 0)
(defparameter *wt-here* 0)
(defparameter *wt-permits* 0)
(defparameter *wt-taken* 0)
(defparameter *wt-job* 0)
(defparameter *wt-pin* 0)
(defparameter *wt-bad* 0)
(defparameter *wt-lost* 0)

(defmacro wt-until (who condition)
  "with the machine lock held: sleep on WHO until CONDITION, and count the sleeps that its wake did not end"
  `(loop until ,condition do
     (let ((t0 (host-sched-usec)))
       (declare (type u64 t0))
       (host-sched-wait ,who (if (< *wt-lost* +wt-lost+) +wt-long+ 1000))
       (when (and ,condition (> (- (host-sched-usec) t0) 4900000))
         (setq *wt-late* (+ *wt-late* 1) *wt-lost* (+ *wt-lost* 1))))))

(defmacro wt-words (from)
  "the words that the threads sleep on, all at FROM; nothing where the host's functions sleep otherwise"
  (let ((words (find-symbol "*WW-WORD*" "CORE")))
    (when (and words (boundp words))
      `(dotimes (i (length ,words)) (setf (aref ,words i) ,from)))))

(defun wt-who (i)
  "the who of the ring's member I: a thread's slot, the run loop's for the last"
  (declare (type u32 i))
  (if (= i *wt-threads*) thread-max i))

(defun wt-ring (i)
  "member I of the ring: when its turn comes, the next one's, until the turns are used up"
  (declare (type u32 i))
  (let ((next (if (= i *wt-threads*) 0 (+ i 1))))
    (declare (type u32 next))
    (loop while (= *wt-stop* 0) do
      (wt-until (wt-who i) (or (= *wt-turn* i) (/= *wt-stop* 0)))
      (when (= *wt-stop* 0)
        (if (= *wt-left* 0)
            (progn
              (setq *wt-stop* 1)
              (dotimes (k (+ *wt-threads* 1))
                (when (/= k i) (host-sched-signal (wt-who k)))))
            (progn
              (setq *wt-left* (- *wt-left* 1) *wt-turn* next)
              (host-sched-signal (wt-who next))))))
    nil))

(define-entry wt-thread "sched_thread" (slot)
  (declare (type u32 slot))
  (when (/= *wt-pin* 0) (host-sched-affinity 1 0))
  (host-sched-lock)
  (cond ((= *wt-job* 0) (wt-ring slot))
        ((or (= *wt-job* 1) (= *wt-job* 4))  ; a round for all: each waits for the next generation, on its own who or on one
         (loop while (< *wt-gen* 2000) do
           (let ((g *wt-gen*) (who (if (= *wt-job* 1) slot +wt-shared+)))
             (declare (type u32 g who))
             (setq *wt-here* (+ *wt-here* 1))
             (when (= *wt-here* *wt-threads*) (host-sched-signal thread-max))
             (wt-until who (/= *wt-gen* g)))))
        ((= *wt-job* 3)                      ; a wake after 3 ms
         (host-sched-wait slot 3000)
         (setq *wt-permits* 1))
        (t                                   ; several threads on one who: a permit each wake
         (loop while (= *wt-stop* 0) do
           (wt-until +wt-shared+ (or (/= *wt-permits* 0) (/= *wt-stop* 0)))
           (when (/= *wt-permits* 0)
             (setq *wt-permits* (- *wt-permits* 1) *wt-taken* (+ *wt-taken* 1))
             (host-sched-signal thread-max)))))
  (setq *wt-live* (- *wt-live* 1))
  (host-sched-signal thread-max)
  (host-sched-unlock)
  nil)

(defun wt-start (threads job)
  (declare (type u32 threads job))
  (setq *wt-threads* threads *wt-live* threads *wt-job* job *wt-stop* 0 *wt-turn* 0 *wt-gen* 0 *wt-here* 0
        *wt-permits* 0 *wt-taken* 0)
  (dotimes (i threads)
    (when (< (host-sched-start i) 0) (setq *wt-bad* 1)))
  nil)

(defun wt-say (what)
  (declare (type string what))
  (host-write-string what)
  (host-write-string (if (and (= *wt-late* 0) (= *wt-bad* 0)) ": every wake came" ": FAIL, late "))
  (when (or (/= *wt-late* 0) (/= *wt-bad* 0)) (host-write-udec *wt-late*))
  (host-newline)
  (setq *wt-late* 0 *wt-bad* 0)
  nil)

(defun wt-run-ring (threads turns)
  (declare (type u32 threads turns))
  (setq *wt-left* turns)
  (wt-start threads 0)
  (host-sched-lock)
  (wt-ring threads)
  (wt-until thread-max (= *wt-live* 0))
  (when (/= *wt-left* 0) (setq *wt-bad* 1))
  (host-sched-unlock)
  nil)

(defun wt-run-rounds (job)
  "2000 rounds that end by a wake of all"
  (declare (type u32 job))
  (wt-start 4 job)
  (host-sched-lock)
  (loop while (< *wt-gen* 2000) do
    (wt-until thread-max (= *wt-here* 4))
    (setq *wt-here* 0 *wt-gen* (+ *wt-gen* 1))
    (host-sched-broadcast))
  (wt-until thread-max (= *wt-live* 0))
  (host-sched-unlock)
  nil)

(define-entry main "main" ()
  (wt-words #x7FFFFF00)
  (wt-run-ring 1 100000)
  (wt-say "two threads, 100000 turns")
  (wt-words #xFFFFFF00)
  (wt-run-ring 3 100000)
  (wt-say "four threads, 100000 turns")
  (wt-words #x7FFFFF00)
  (wt-run-rounds 1)
  (wt-say "2000 wakes of all four")
  (wt-words #xFFFFFF00)
  (wt-run-rounds 4)
  (wt-say "2000 wakes of all four, on one who")
  ;; four threads on one who, a permit at a time and then four at once
  (wt-start 4 2)
  (host-sched-lock)
  (dotimes (r 20000)
    (let ((n (if (= (logand r 1) 0) 1 4)) (from *wt-taken*))
      (declare (type u32 n from))
      (dotimes (k n)
        (setq *wt-permits* (+ *wt-permits* 1))
        (host-sched-signal +wt-shared+))
      (wt-until thread-max (= *wt-taken* (+ from n)))))
  (setq *wt-stop* 1)
  (dotimes (k 4) (host-sched-signal +wt-shared+))
  (wt-until thread-max (= *wt-live* 0))
  (host-sched-unlock)
  (wt-say "four threads on one who, 50000 permits")
  ;; the deadline: not before its time, but for a few that end for no reason; one of more microseconds than 32 bits hold
  ;; does not end at once
  (host-sched-lock)
  (let ((early 0))
    (declare (type u32 early))
    (dotimes (i 50)
      (let ((t0 (host-sched-usec)))
        (declare (type u64 t0))
        (host-sched-wait thread-max 2000)
        (when (< (- (host-sched-usec) t0) 1999) (setq early (+ early 1)))))
    (when (> early 5) (setq *wt-bad* 1)))
  (host-sched-unlock)
  (wt-say "50 deadlines of 2 ms")
  (wt-start 1 3)
  (host-sched-lock)
  (let ((sleeps 0))
    (declare (type u32 sleeps))
    (loop while (= *wt-permits* 0) do
      (host-sched-wait thread-max 8589934593)
      (setq sleeps (+ sleeps 1)))
    (when (> sleeps 5) (setq *wt-bad* 1)))
  (wt-until thread-max (= *wt-live* 0))
  (host-sched-unlock)
  (wt-say "a deadline of 2^33 us, woken after 3 ms")
  ;; all on one CPU: a thread woken runs only when its waker sleeps or its time is up
  (setq *wt-pin* 1)
  (host-sched-affinity 1 0)
  (wt-run-ring 3 100000)
  (wt-say "four threads on one CPU, 100000 turns")
  nil)
