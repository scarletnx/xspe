;;;; wordbody.lisp - the scheduler's host threads sleep on a word (HOST-SCHED-WAIT, -SIGNAL, -BROADCAST).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A host layer (src/hostisa/body.lisp). Where the host has a call that sleeps on a word (futex.lisp, umtx.lisp: the one
;;;; whose :needs are all among the facts of its headers, cmake/hostos_waitprobe.c), the three functions are made here, in
;;;; the place of unix.c's condition variables, by the steps that wordform.lisp gives for that call's row. They are the
;;;; same lists that tests/core/waitmodel.lisp runs through every order of the threads. Where no row fits, nothing is
;;;; defined here and unix.c's functions stand.
;;;;
;;;; Each who (a slot of the scheduler, the run loop, a unit: unix.c's SCHED_WHO) has a word that every wake counts up. The
;;;; words, the counts of waiters and their mask change only with the machine lock held (the contract of hosts.lisp), so
;;;; the kernel's comparison is the only reader without it.

(in-package :core)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun ww-facts () (getf (find-model 'host-os nil) :wait-abi))
  (defun ww-has (fact) (not (eq (getf (ww-facts) fact :%missing) :%missing)))
  (defun ww-fact (fact)
    (if (ww-has fact) (getf (ww-facts) fact) (error "wordbody.lisp: the host's headers gave no ~S" fact)))

  (defun ww-rows (field)
    "the calls on a word that have FIELD (:check a wait's, :wakes a wake's) and all they need of this host: ((api . row) ...)"
    (loop for ((api . nil) . row) in *api-calls*
          when (and (eq (getf row :on) :word) (getf row field) (every #'ww-has (getf row :needs)))
            collect (cons api row)))

  (defun ww-wait-row ()
    "the row of this host's sleep on a word, nil when it has none"
    (let ((rows (and (some (lambda (h) (string= (symbol-name (first h)) "HOST-SCHED-WAIT")) *ctil-hosts*)
                     (ww-rows :check))))
      (when (rest rows)
        (error "wordbody.lisp: this host has more than one sleep on a word, and nothing here chooses:~{ ~A~}"
               (mapcar #'first rows)))
      (when rows
        (destructuring-bind (&key clock from unit most (never nil never-p)) (getf (rest (first rows)) :timeout)
          (declare (ignore never))
          (unless (and (eq clock :monotonic) (eq from :relative) (eq unit :struct) (null most) never-p)
            (error "wordbody.lisp: ~A's :timeout ~S, and WW-SLEEP makes a relative :struct of :monotonic, with a :never"
                   (first (first rows)) (getf (rest (first rows)) :timeout)))))
      (first rows)))

  (defun ww-wake-row (many)
    "the call that wakes MANY (:one or :all) of the sleepers of this host's sleep on a word"
    (let ((api (first (ww-wait-row))))
      (or (rest (find-if (lambda (r) (and (equal (first r) api) (member many (getf (rest r) :wakes)))) (ww-rows :wakes)))
          (error "wordbody.lisp: ~A sleeps on a word and has no call that wakes ~(~A~)" api many))))

  (defparameter *ww-wait* (ww-wait-row))
  (defparameter *ww-wake-one* (and *ww-wait* (ww-wake-row :one)))
  (defparameter *ww-wake-all* (and *ww-wait* (ww-wake-row :all)))

  (defconstant +ww-slots+ 256 "unix.c's SCHED_SLOTS, the scheduler's THREAD-MAX")
  (defconstant +ww-units+ 24 "unix.c's SCHED_UNITS, the scheduler's UNIT-MAX")
  (defconstant +ww-who+ (+ +ww-slots+ 1 +ww-units+))
  (let ((p (find-package "SCHED")))
    (loop for (name value) in `(("THREAD-MAX" ,+ww-slots+) ("UNIT-MAX" ,+ww-units+))
          for s = (and p (find-symbol name p))
          when (and s (boundp s) (/= (symbol-value s) value))
            do (error "wordbody.lisp: ~A is ~D in the scheduler and ~D here" name (symbol-value s) value)))

  (defun ww-has-host (name)
    "non-nil when the build has a DEFHOST NAME (answered in Lisp or not)"
    (find name (append (mapcar #'first *ctil-hosts*) *ctil-host-bodies*) :key #'symbol-name :test #'string=))

  (defun ww-host (name)
    "the symbol of the build's DEFHOST NAME, answered in Lisp or not"
    (or (ww-has-host name) (error "wordbody.lisp: no DEFHOST ~A" name))))

(defmacro ww-host-call (name &rest args)
  "a call of the build's DEFHOST NAME, whatever its package"
  `(,(ww-host name) ,@args))

(defmacro ww-when (test &body body) (when (eval test) `(progn ,@body)))

(defmacro ww-require-lock ()
  "trap when HOST-SCHED-HELD is present and 0"
  '(ww-when (ww-has-host "HOST-SCHED-HELD")
     (when (= (ww-host-call "HOST-SCHED-HELD") 0) (ww-unlocked))))

(defmacro ww-call (row &key word seen time count)
  "the call of ROW: its operands by name, its facts as numbers"
  (let ((c (getf (eval row) :call)))
    `(,(first c)
      ,@(mapcar (lambda (a)
                  (cond ((integerp a) a)
                        ((keywordp a) (ww-fact a))
                        ((string= a "WORD") word)
                        ((string= a "SEEN") seen)
                        ((string= a "TIME") time)
                        ((string= a "TIME-SIZE") (ww-fact :time-size))
                        ((string= a "COUNT") count)
                        (t (error "ww-call: ~S is no operand that this body gives a call on a word" a))))
                (rest c)))))

(defmacro ww-do (row &rest operands)
  "the call of ROW with its OPERANDS. An error that is not one of its ends (:fails) is a call that does not sleep or wake at
all: a loop around it would only burn the CPU, so it ends the program"
  (let ((fails (getf (eval row) :fails)))
    (ecase (getf fails :by)
      (:errno `(when (= (ww-call ,row ,@operands) -1)
                 (let ((e (host-os-errno)))
                   (declare (type s32 e) (ignorable e))
                   (unless (or ,@(mapcar (lambda (fact) `(= e ,(ww-fact fact))) (getf fails :but)))
                     (ww-refused))))))))

(defmacro ww-const (fact) (ww-fact fact))
(defmacro ww-never () "TIME for a sleep with no deadline" (getf (getf (rest *ww-wait*) :timeout) :never))

(defmacro ww-poke (bits at offset value)
  "store VALUE in the field of the time at OFFSET, BITS wide (both facts)"
  (if (= (ww-fact bits) 64)
      `(host-poke64 (+ ,at (ww-const ,offset)) ,value)
      `(host-poke32 (+ ,at (ww-const ,offset)) (wrap 32 ,value))))

(defmacro ww-steps (steps &rest forms)
  "the FORMS ((step form...) ...) in the order of STEPS; each step must have its form"
  `(progn
     ,@(mapcan (lambda (s)
                 (copy-list (rest (or (assoc s forms) (error "wordbody.lisp: no form for the step ~S" s)))))
               (eval steps))))

(ww-when *ww-wait*
  (declaim (type (simple-array u32 (281)) *ww-word* *ww-waiters*)
           (type (simple-array u64 (5)) *ww-mask*)
           (type (simple-array u64 (4)) *ww-time*))
  (define-aligned *ww-word* 64)
  (defvar *ww-word* (make-array +ww-who+ :element-type '(unsigned-byte 32) :initial-element 0))
  (defvar *ww-waiters* (make-array +ww-who+ :element-type '(unsigned-byte 32) :initial-element 0))
  (defvar *ww-mask* (make-array 5 :element-type '(unsigned-byte 64) :initial-element 0))
  ;; the call's time, each host thread its own
  (define-tls *ww-time*)
  (defvar *ww-time* (make-array 4 :element-type '(unsigned-byte 64) :initial-element 0))

  (declaim (inline ww-word-at ww-usec-sec ww-usec-nsec))
  (defun ww-word-at (who)
    (declare (type (integer 0 280) who))
    (the u64 (host-buf-addr *ww-word* who)))

  ;; a time of microseconds as the seconds and nanoseconds of a timespec. Above 2^31 - 1 seconds (68 years) it is that
  ;; many: a 32-bit time_t holds no more, and who wakes looks again
  (defun ww-usec-sec (usec)
    (declare (type u64 usec))
    (the (integer 0 2147483647) (min (floor usec 1000000) 2147483647)))
  (defun ww-usec-nsec (usec)
    (declare (type u64 usec))
    (the (integer 0 999999000) (* (mod usec 1000000) 1000)))

  (defos-call ww-perror "perror" ((what :ptr)) nil :effects (:writes t))
  (defos-call ww-abort "abort" () nil :effects (:writes t))
  (declaim (type (simple-array u8 (64)) *ww-refused*))
  (defvar *ww-refused* (let ((a (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0))
                             (text "the scheduler's sleep on a word, refused by the system"))
                         (dotimes (i (length text) a) (setf (aref a i) (char-code (char text i))))))
  (define-cold ww-refused ww-unlocked)
  (defun ww-refused ()
    "a call on a word that the system does not do: no thread could sleep or wake again, so the program ends, the cause said"
    (ww-perror (host-buf-addr *ww-refused* 0))
    (ww-abort)
    nil)
  (defun ww-unlocked ()
    "a wake on a word without the machine lock held would lose a count: end the program"
    (host-console-error 1)
    (host-write-string "wordbody.lisp: ww-count called without the machine lock")
    (host-newline)
    (host-console-error 0)
    (ww-abort)
    nil)

  (defun ww-sleep (who seen usec)
    "sleep while WHO's word is SEEN, USEC microseconds at most (0: no end), the machine lock not held"
    (declare (type (integer 0 280) who) (type u32 seen) (type u64 usec))
    (let ((time (ww-never)))
      (declare (type u64 time))
      (when (/= usec 0)
        (let ((at (host-buf-addr *ww-time* 0)))
          (declare (type u64 at))
          (ww-poke :time-sec-bits at :time-sec (ww-usec-sec usec))
          (ww-poke :time-nsec-bits at :time-nsec (ww-usec-nsec usec))
          (ww-when (ww-has :time-clock)
            (host-poke32 (+ at (ww-const :time-clock)) (ww-const :clock-monotonic)))
          (setq time at)))
      (ww-do (rest *ww-wait*) :word (ww-word-at who) :seen seen :time time))
    nil)

  (defun ww-wake-one (who)
    (declare (type (integer 0 280) who))
    (ww-do *ww-wake-one* :word (ww-word-at who) :count 1)
    nil)
  (defun ww-wake-all (who)
    (declare (type (integer 0 280) who))
    (ww-do *ww-wake-all* :word (ww-word-at who) :count 2147483647)
    nil)

  (defun ww-enter (who)
    (declare (type (integer 0 280) who))
    (when (= (aref *ww-waiters* who) 0)
      (setf (aref *ww-mask* (ash who -6)) (logior (aref *ww-mask* (ash who -6)) (wrap 64 (ash 1 (logand who 63))))))
    (setf (aref *ww-waiters* who) (wrap 32 (+ (aref *ww-waiters* who) 1)))
    nil)
  (defun ww-leave (who)
    (declare (type (integer 0 280) who))
    (setf (aref *ww-waiters* who) (wrap 32 (- (aref *ww-waiters* who) 1)))
    (when (= (aref *ww-waiters* who) 0)
      (setf (aref *ww-mask* (ash who -6)) (logandc2 (aref *ww-mask* (ash who -6)) (wrap 64 (ash 1 (logand who 63))))))
    nil)

  (defun ww-count (who)
    "WHO's word, one more: who read it before goes to no sleep"
    (declare (type (integer 0 280) who))
    (ww-require-lock)
    (host-atomic-store32 (ww-word-at who) (wrap 32 (+ (host-atomic-load32 (ww-word-at who)) 1)))
    nil))

(ww-when *ww-wait*
  ;; the names that the host's C calls (gpuown_mbox.h)
  (define-entry ww-wait-c "host_sched_wait" (who usec)
    (declare (type u32 who) (type u64 usec)) (ww-host-call "HOST-SCHED-WAIT" who usec) nil)
  (define-entry ww-signal-c "host_sched_signal" (who)
    (declare (type u32 who)) (ww-host-call "HOST-SCHED-SIGNAL" who) nil)
  (define-entry ww-broadcast-c "host_sched_broadcast" () (ww-host-call "HOST-SCHED-BROADCAST") nil)

  (defhost-if "HOST-SCHED-WAIT" (who usec)
    (when (< who +ww-who+)
      (let ((seen 0))
        (declare (type u32 seen))
        (ww-steps (word-wait-steps (rest *ww-wait*))
                  (:read-word (setq seen (host-atomic-load32 (ww-word-at who))))
                  (:enter (ww-enter who))
                  (:unlock (ww-host-call "HOST-SCHED-UNLOCK"))
                  (:sleep (ww-sleep who seen usec))
                  (:lock (ww-host-call "HOST-SCHED-LOCK"))
                  (:leave (ww-leave who)))))
    nil)

  (defhost-if "HOST-SCHED-SIGNAL" (who)
    (when (< who +ww-who+)
      (ww-steps (word-wake-steps (rest *ww-wait*) nil)
                (:count-word (ww-count who))
                (:wake-one-if-waiters (when (/= (aref *ww-waiters* who) 0) (ww-wake-one who)))
                (:wake-all-if-waiters (when (/= (aref *ww-waiters* who) 0) (ww-wake-all who)))))
    nil)

  (defhost-if "HOST-SCHED-BROADCAST" ()
    (ww-require-lock)
    (dotimes (w 5)
      (let ((m (aref *ww-mask* w)))
        (declare (type u64 m))
        (loop while (/= m 0) do
          (let ((who (+ (* w 64) (- (integer-length (logand m (wrap 64 (- m)))) 1))))
            (declare (type (integer 0 280) who))
            (setq m (logand m (wrap 64 (- m 1))))
            (ww-steps (word-wake-steps (rest *ww-wait*) t)
                      (:only-if-waiters nil) ; the mask's bit said so
                      (:count-word (ww-count who))
                      (:wake-all-if-waiters (ww-wake-all who)))))))
    nil))
