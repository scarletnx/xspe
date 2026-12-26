;; SPDX-License-Identifier: GPL-3.0-or-later
;; Positive lowered C99 test: (strongly (wt) ...) called outside weak-section does not acquire wt (#5210).
(in-package :core)

(defmodel build :family build :role :build :machine :test :mode :hle :features (:hle :weak-locks))

(declaim (type (unsigned-byte 32) *wt-depth* *wt-in-weak* *wt-upgraded*))
(defparameter *wt-depth* 0)
(defparameter *wt-in-weak* 0)
(defparameter *wt-upgraded* 0)

(defun wt-take () (setq *wt-depth* (+ *wt-depth* 1)) nil)
(defun wt-drop () (setq *wt-depth* (- *wt-depth* 1)) nil)
(defun wt-upgrade ()
  (when (= *wt-in-weak* 1)
    (wt-take)
    (setq *wt-upgraded* 1))
  nil)

(defweakening wt-lock :what (:lock wt) :when :uncontended :checked-by :ctil :switch :weak-locks :page "a test")
(deflock wt :take wt-take :release wt-drop :upgrade wt-upgrade :weakening wt-lock :never (:file))

(defun wt-fake-io (x)
  (declare (type (unsigned-byte 32) x))
  (+ x 10))
(host-does :file wt-fake-io)

;; Mirrors clock-now / sched-self: uses (strongly (wt) ...) for weak_walk, but is also called outside weak-section
(defun wt-read-val (fast-p x)
  (declare (type (unsigned-byte 8) fast-p) (type (unsigned-byte 32) x))
  (if (/= fast-p 0)
      (+ x 1)
      (strongly (wt) (+ x 2))))

(define-entry main "main" ()
  ;; Outside weak-section: wt-read-val does not acquire wt, so wt-fake-io after it is allowed
  (let ((a (wt-read-val 0 3))
        (b (wt-fake-io 4))
        (c 0))
    (declare (type (unsigned-byte 32) a b c))
    ;; Inside weak-section: fast path stays unlocked, then outer caller normalises lock state like sched-host-thread
    (setq *wt-in-weak* 1 *wt-upgraded* 0)
    (setq c (weak-section (wt) (wt-read-val 1 5) 0))
    (setq *wt-in-weak* 0)
    (unless (= *wt-upgraded* 1)
      (wt-take))
    (wt-drop)
    (let ((d (wt-fake-io 6)))
      (declare (type (unsigned-byte 32) d))
      (host-write-udec a) (host-write-char 32)
      (host-write-udec b) (host-write-char 32)
      (host-write-udec c) (host-write-char 32)
      (host-write-udec d) (host-write-char 32)
      (host-write-udec *wt-depth*)
      (host-newline)))
  nil)

#-ctil (main)
