;;;; waitmodel.lisp - every order of the threads around a sleep on a word: is a wake ever lost?
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The steps are those of src/hostisa/wait/wordform.lisp, which the kit's functions are made of. The model has waiters
;;;; and one or two wakers. A waiter takes the lock, looks for a permit of its word, sleeps by the wait's steps while there is none,
;;;; then takes the permit and lets the lock go. The waker gives permits one by one under the lock, and wakes. One step of
;;;; one thread at a time, in every order; a sleeper may also end its sleep by its deadline, and a word's count may stay
;;;; unseen by the others until something orders it (an A64 store passes a later load).
;;;;
;;;; A wake is lost when nothing can run any more, a thread still sleeps, and its permit is there. A real thread with a
;;;; deadline would come late, not never; the scheduler looks again each millisecond, which is why no frame ever stood
;;;; still and why it takes a model to see it.

(in-package :core)

(defconstant +wm-words+ 2)
(defconstant +wm-base+ 7) ; lock, 2 permits, 2 words, 2 expected counts
(defconstant +wm-each+ 7) ; a thread: pc, word read, asleep, watch, count not yet seen, waiters read, deadline passed
(defconstant +wm-bits+ 5)

(defun wm-code (steps)
  (coerce steps 'vector))

(defun wm-waiter (row word steps &key deadline)
  "a waiter for one permit of WORD: (:waiter row word deadline code)"
  (list :waiter row word deadline
        (wm-code (append '(:lock :look) steps '(:again :take :unlock :end)))))

(defun wm-waker (row gives &key (signal :locked))
  "a waker: GIVES is ((word steps) ...), each a permit of a word and the wake's steps. SIGNAL is where they stand: with the
   lock held, after it is let go (:after), or with the permit given without the lock too (:never-locked)"
  (list :waker row nil nil
        (wm-code (append (loop for (word steps) in gives
                               for ss = (mapcar (lambda (s) (list s word)) steps)
                               append (ecase signal
                                        (:locked `(:lock (:give ,word) ,@ss :unlock))
                                        (:after `(:lock (:give ,word) :unlock ,@ss))
                                        (:never-locked `((:give ,word) ,@ss))))
                         '(:end)))))

(defun wm-key (s)
  (let ((k 0))
    (dotimes (i (length s) k) (setq k (+ (ash k +wm-bits+) (aref s i))))))

(defmacro wm-th (s i field)
  `(aref ,s (+ +wm-base+ (* ,i +wm-each+) ,(position field '(pc seen asleep watch buffered count late)))))
(defmacro wm-permits (s w) `(aref ,s (+ 1 ,w)))
(defmacro wm-word (s w) `(aref ,s (+ 3 ,w)))
(defmacro wm-counts (s w) `(aref ,s (+ 5 ,w)))

(defun wm-store-seen (s threads w &optional val)
  "the count of word W reaches the others (VAL, or one more than now): watches of it go off, sleepers that a write ends
   come awake"
  (setf (wm-word s w) (or val (mod (+ (wm-word s w) 1) 32)))
  (loop for th in threads for i from 0
        when (and (eq (first th) :waiter) (= (third th) w))
          do (when (= (wm-th s i watch) 1) (setf (wm-th s i watch) 2))
             (when (and (= (wm-th s i asleep) 1) (member :store (getf (second th) :ends)))
               (setf (wm-th s i asleep) 0 (wm-th s i watch) 0))))

(defun wm-flush (s threads i)
  (let ((b (wm-th s i buffered)))
    (when (> b 0)
      (setf (wm-th s i buffered) 0)
      (wm-store-seen s threads (- b 1)))))

(defun wm-sleepers (s threads w shared)
  "the threads that a wake of word W may find in its queue"
  (loop for th in threads for i from 0
        when (and (eq (first th) :waiter) (= (wm-th s i asleep) 1) (or shared (= (third th) w)))
          collect i))

(defun wm-waiters (s threads w)
  "the threads between :enter and :leave of word W: what the count of its waiters says"
  (loop for th in threads for i from 0
        count (and (eq (first th) :waiter) (= (third th) w) (= (wm-th s i count) 1))))

(defun wm-next (s threads i)
  "the states that one step of thread I can give, nil when it can do none"
  (let* ((th (nth i threads)) (row (second th)) (code (fifth th)) (pc (wm-th s i pc)) (op (aref code pc))
         (w (if (consp op) (second op) (third th))) (out nil))
    (flet ((to (f &optional (at (+ pc 1)))
             (let ((n (copy-seq s))) (setf (wm-th n i pc) at) (funcall f n) (push n out)))
           (keep (n) (declare (ignore n)) nil))
      ;; a count on its way may be seen at any time
      (when (> (wm-th s i buffered) 0)
        (let ((n (copy-seq s))) (wm-flush n threads i) (push n out)))
      (if (= (wm-th s i asleep) 1)
          (when (fourth th)                         ; the deadline
            (let ((n (copy-seq s)))
              (setf (wm-th n i asleep) 0 (wm-th n i watch) 0 (wm-th n i late) 1)
              (push n out)))
          (ecase (if (consp op) (first op) op)
            (:end nil)
            (:lock (when (= (aref s 0) 0) (to (lambda (n) (setf (aref n 0) (+ i 1))))))
            (:unlock (to (lambda (n) (wm-flush n threads i) (setf (aref n 0) 0))))
            ;; the waiter's loop
            (:look (cond ((> (wm-permits s w) 0) (to #'keep (position :take code)))
                         ((= (wm-th s i late) 1) (to #'keep (+ 1 (position :take code))))
                         (t (to #'keep))))
            (:again (to #'keep (position :look code)))
            (:take (to (lambda (n) (setf (wm-permits n w) (- (wm-permits n w) 1)))))
            ;; the wait
            (:read-word (to (lambda (n) (setf (wm-th n i seen) (wm-word n w)))))
            (:enter (to (lambda (n) (setf (wm-th n i count) 1))))
            (:leave (to (lambda (n) (setf (wm-th n i count) 0 (wm-th n i seen) 0))))
            (:arm (to (lambda (n) (setf (wm-th n i watch) 1))))
            (:look-again (if (= (wm-word s w) (wm-th s i seen))
                             (to #'keep)
                             (to (lambda (n) (setf (wm-th n i watch) 0)) (+ 1 (position :sleep code)))))
            (:sleep (to (lambda (n)
                          (cond ((eq (getf row :check) :armed)
                                 (if (= (wm-th n i watch) 1)
                                     (setf (wm-th n i asleep) 1)
                                     (setf (wm-th n i watch) 0)))
                                ((= (wm-word n w) (wm-th n i seen)) (setf (wm-th n i asleep) 1))))))
            (:unlock-and-sleep (to (lambda (n) (setf (aref n 0) 0 (wm-th n i asleep) 1))))
            ;; the waker
            (:give (to (lambda (n) (setf (wm-permits n w) (+ (wm-permits n w) 1)))))
            (:only-if-waiters           ; else past this word's steps
             (to #'keep (if (> (wm-waiters s threads w) 0)
                            (+ pc 1)
                            (or (position-if (lambda (o) (not (and (consp o) (eql (second o) w) (not (eq (first o) :give)))))
                                             code :start pc)
                                (- (length code) 1)))))
            (:count-word (to (lambda (n)
                               (wm-flush n threads i)
                               (setf (wm-counts n w) (mod (+ (wm-counts n w) 1) 32)
                                     (wm-th n i buffered) (+ w 1)))))
            (:count-load (to (lambda (n) (setf (wm-th n i seen) (wm-word n w)))))
            (:count-store (to (lambda (n)
                                (setf (wm-counts n w) (mod (+ (wm-counts n w) 1) 32))
                                (wm-store-seen n threads w (mod (+ (wm-th n i seen) 1) 32)))))
            ((:wake-one-if-waiters :wake-all-if-waiters)
             ;; the count of waiters is read before the call's own barrier
             (if (= (wm-waiters s threads w) 0)
                 (to #'keep)
                 (let* ((base (let ((n (copy-seq s))) (wm-flush n threads i) n))
                        (found (wm-sleepers base threads w (eq (getf row :queue) :shared))))
                   (flet ((wake (n k) (setf (wm-th n k asleep) 0 (wm-th n k watch) 0)))
                     (cond ((null found) (to (lambda (n) (wm-flush n threads i))))
                           ((eq (if (consp op) (first op) op) :wake-all-if-waiters)
                            (to (lambda (n) (wm-flush n threads i) (dolist (k found) (wake n k)))))
                           (t (dolist (k found)
                                (to (lambda (n) (wm-flush n threads i) (wake n k))))))))))))
      out)))

(defun wm-run (threads)
  "every order of THREADS: (states lost stuck counted count-lost), LOST the first state where a wake is lost or nil"
  (let* ((n (length threads)) (seen (make-hash-table :test 'equal)) (todo nil) (states 0) (lost nil) (stuck nil)
         (counted nil) (count-lost nil))
    (flet ((add (s)
             (let ((k (wm-key s)))
               (unless (gethash k seen) (setf (gethash k seen) t) (incf states) (push s todo)))))
      (add (make-array (+ +wm-base+ (* n +wm-each+)) :initial-element 0))
      (loop while todo do
        (let* ((s (pop todo)) (any nil))
          (dotimes (i n)
            (dolist (x (wm-next s threads i)) (setq any t) (add x)))
          (unless any
            (loop for th in threads for i from 0
                  do (cond ((and (= (wm-th s i asleep) 1) (> (wm-permits s (third th)) 0)) (setq lost (or lost s)))
                           ((and (= (wm-th s i asleep) 0) (not (eq (aref (fifth th) (wm-th s i pc)) :end)))
                            (setq stuck (or stuck s)))
                           ;; who sleeps is counted, who went is not
                           ((/= (wm-th s i asleep) (wm-th s i count)) (setq counted (or counted s)))))
            (dotimes (w +wm-words+)
              (when (/= (wm-word s w) (wm-counts s w))
                (setq count-lost (or count-lost s))))))))
    (list states lost stuck counted count-lost)))

;;; ---- the checks ----------------------------------------------------------------------------------

(defvar *wm-bad* 0)

(defun wm-expect (what want threads)
  "WANT is :none (no wake or count is lost) or :lost (the model must find one)"
  (destructuring-bind (states lost stuck counted count-lost) (wm-run threads)
    (let ((ok (and (null stuck) (null counted) (eq (if (or lost count-lost) :lost :none) want))))
      (unless ok (incf *wm-bad*))
      (format t "~A ~A: ~D states, ~A~A~A~A~%" (if ok "ok  " "FAIL") what states
              (if lost "a wake is lost" "no wake is lost")
              (if count-lost ", a count is lost" "")
              (if stuck ", a thread is stuck" "") (if counted ", the waiters' count is wrong" "")))))

(defparameter *wm-kernel* '(:check :kernel :queue :word :ends (:wake :time :any)))
(defparameter *wm-shared* '(:check :kernel :queue :shared :ends (:wake :time :any)))
(defparameter *wm-armed* '(:check :armed :queue :word :ends (:store :time :any)))
(defparameter *wm-cond* '(:check :lock :queue :word :ends (:wake :time :any)))

(defun wm-scenes (name row want &key (wait (word-wait-steps row)) (one (word-wake-steps row nil))
                                  (all (word-wake-steps row t)) (signal :locked))
  "one waiter; two of one word; one each of two words, the second woken; the same with deadlines; a wake of all"
  (flet ((w (word &optional deadline) (wm-waiter row word wait :deadline deadline))
         (k (&rest gives) (wm-waker row gives :signal signal)))
    (dolist (scene (list (list "one waiter" (w 0) (k (list 0 one)))
                         (list "one waiter with a deadline" (w 0 t) (k (list 0 one)))
                         (list "two waiters of one word" (w 0) (w 0) (k (list 0 one) (list 0 one)))
                         (list "two of one word, one with a deadline" (w 0 t) (w 0) (k (list 0 one) (list 0 one)))
                         (list "two words, one is woken" (w 0) (w 1) (k (list 1 one)))
                         (list "two words, all are woken" (w 0) (w 1) (k (list 0 all) (list 1 all)))))
      (when (or (eq want :none) (member (first scene) want :test #'string=))
        (wm-expect (format nil "~A, ~A" name (first scene)) (if (eq want :none) :none :lost) (rest scene))))))

(defun wm-main ()
  ;; the rows as they stand in src/hostisa/wait: who sleeps until a wake has a call that wakes one and a call that wakes
  ;; all, be it the same, and loses no wake
  (loop for ((api . command) . row) in (reverse *api-calls*)
        when (and (eq (getf row :on) :word) (getf row :check))
          do (dolist (many (and (member :wake (getf row :ends)) '(:one :all)))
               (unless (find-if (lambda (c) (and (eq (caar c) api) (member many (getf (rest c) :wakes)))) *api-calls*)
                 (incf *wm-bad*)
                 (format t "FAIL ~(~A~) ~A: no call of the API wakes ~(~A~) of its sleepers~%" api command many)))
             (wm-scenes (format nil "~(~A~) ~A" api command) row :none))
  ;; the forms as they are derived
  (wm-scenes "the kernel compares" *wm-kernel* :none)
  (wm-scenes "the kernel compares, the wake after the lock" *wm-kernel* :none :signal :after)
  (wm-scenes "one queue for several words" *wm-shared* :none)
  (wm-scenes "one queue for several words, the wake after the lock" *wm-shared* :none :signal :after)
  (wm-scenes "a watch, then a second look" *wm-armed* :none)
  (wm-scenes "a watch, then a second look, the wake after the lock" *wm-armed* :none :signal :after)
  (wm-scenes "a condition variable" *wm-cond* :none)
  ;; and what is wrong must be found, else the lines above say nothing
  (wm-scenes "BROKEN: a watch without the second look" *wm-armed* '("one waiter")
             :wait (remove :look-again (word-wait-steps *wm-armed*)))
  (wm-scenes "BROKEN: a wake of one in a queue of several words" *wm-shared* '("two words, one is woken")
             :one (word-wake-steps *wm-kernel* nil))
  (wm-scenes "BROKEN: the word read after the lock is let go" *wm-kernel* '("one waiter")
             :wait '(:enter :unlock :read-word :sleep :lock :leave))
  (wm-scenes "BROKEN: the wake does not count the word" *wm-kernel* '("one waiter") :one '(:wake-one-if-waiters))
  (wm-scenes "BROKEN: the waiter enters after the lock is let go" *wm-kernel* '("one waiter")
             :wait '(:read-word :unlock :enter :sleep :lock :leave) :signal :after)
  (wm-scenes "BROKEN: the permit is given without the lock" *wm-kernel* '("one waiter") :signal :never-locked)
  ;; two wakers and the count in two steps (load then store): safe with the lock, loses a count without it
  (let ((wait (word-wait-steps *wm-kernel*))
        (two-step '(:count-load :count-store :wake-one-if-waiters)))
    (wm-expect "two wakers, the count in two steps under the lock" :none
               (list (wm-waiter *wm-kernel* 0 wait)
                     (wm-waker *wm-kernel* (list (list 0 two-step)) :signal :locked)
                     (wm-waker *wm-kernel* (list (list 0 two-step)) :signal :locked)))
    (wm-expect "BROKEN: two wakers, the count in two steps without the lock" :lost
               (list (wm-waiter *wm-kernel* 0 wait)
                     (wm-waker *wm-kernel* (list (list 0 two-step)) :signal :after)
                     (wm-waker *wm-kernel* (list (list 0 two-step)) :signal :after))))
  (format t "waitmodel: ~D wrong~%" *wm-bad*)
  (when (> *wm-bad* 0) (error "waitmodel: ~D wrong" *wm-bad*)))

(wm-main)
