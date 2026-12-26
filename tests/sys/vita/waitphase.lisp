;; waitphase.lisp - a call that waits is made again when its thread is woken, and knows it by the thread's phase
;; (src/sys/vita/hle/thread.lisp, thread-block-once). The switch to another thread comes inside the wait: the phase must be
;; the waiting thread's, not the one's that runs next. Three threads, the third always ready; no guest code runs.
;; Each wait of one step (a delay, a vblank, the pad, the touch screen), then a condition with its lightweight mutex: the
;; second thread waits right after the first, and has to give the mutex up as the first did.
(in-package :sys.vita)

(defconstant +wp-at+ #x81100000)        ; names, work areas and samples
(defun wp-start ()
  (setq *cpu-nested* 0 *cpu-stopped* 0 *cur-thread* 0 *thr-count* 3 *dsp-next-vblank* (+ *cpu-insns* 1000))
  (dotimes (i 3)
    (setf (aref *thr-state* i) +thr-run+ (aref *thr-phase* i) 0 (aref *thr-prio* i) #xA0 (aref *thr-name* i) +wp-at+
          (aref *thr-waited* i) 0 (aref *thr-timed-out* i) 0 (aref *thr-wake-at* i) 0)))
(defun wp-as (i fn)
  "FN called on thread I"
  (setq *cur-thread* i)
  (funcall fn))
(defun wp-now ()
  "each of the two threads: its phase, and what it waits for (0: it is ready)"
  (loop for i below 2 collect (list (aref *thr-phase* i) (if (= (aref *thr-state* i) +thr-blocked+) (aref *thr-wait-kind* i) 0))))
(defun wp-later ()
  "both waits' time has come"
  (setq *cpu-insns* (max *cpu-insns* (aref *thr-wake-at* 0) (aref *thr-wake-at* 1)))
  (thread-wake-sleepers))

(defun wp-once (what fn)
  (wp-start)
  (let ((a (progn (wp-as 0 fn) (wp-now))) (b (progn (wp-as 1 fn) (wp-now))) (c 0) (d 0))
    (wp-later)
    (setq c (progn (wp-as 0 fn) (wp-now)) d (progn (wp-as 1 fn) (wp-now)))
    (format t "~A: the first waits ~S, the second too ~S; made again ~S, ~S~%" what a b c d)))

(mem-write 32 (+ +wp-at+ 64) 0 :le)
(wp-once "delay" (lambda () (delay 100)))
(wp-once "vblank" (lambda () (vblank-wait 1)))
(wp-once "pad" (lambda () (ctrl-read 0 (+ +wp-at+ #x400) 1 0)))
(wp-once "touch" (lambda () (touch-read 0 (+ +wp-at+ #x800) 1)))

(let* ((m (+ +wp-at+ #x100)) (c (+ +wp-at+ #x140)) (o (obj-new +obj-lwmutex+ +wp-at+)) (k (obj-new +obj-lwcond+ +wp-at+)))
  (mem-write 32 m (obj-uid o) :le)
  (mem-write 32 c (obj-uid k) :le)
  (setf (aref *obj-a* o) 0 (aref *obj-b* o) 0 (aref *obj-c* o) 0 (aref *obj-a* k) m)
  (flet ((lock () (mutex-lock o +w-lwmutex+ m 1 0))
         (owner () (case (aref *obj-a* o) (0 "free") (1 "the first's") (2 "the second's") (t "nobody's"))))
    (wp-start)
    (wp-as 0 #'lock) (wp-as 0 (lambda () (lwcond-wait c 0)))
    (format t "condition: the first waits ~S, the mutex is ~A~%" (wp-now) (owner))
    (wp-as 1 #'lock) (wp-as 1 (lambda () (lwcond-wait c 0)))
    (format t "the second too ~S, the mutex is ~A~%" (wp-now) (owner))
    (loop while (= (thread-wake-one +w-lwcond+ c) 1))
    (let ((r (wp-as 0 (lambda () (lwcond-wait c 0)))))
      (format t "signaled, the first returns ~D ~S, the mutex is ~A~%" r (wp-now) (owner)))
    (wp-as 1 (lambda () (lwcond-wait c 0)))
    (format t "the second waits for the mutex ~S~%" (wp-now))
    (wp-as 0 (lambda () (mutex-unlock o +w-lwmutex+ m 1)))
    (let ((r (wp-as 1 (lambda () (lwcond-wait c 0)))))
      (format t "given up, the second returns ~D ~S, the mutex is ~A~%" r (wp-now) (owner)))))
