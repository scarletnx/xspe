;;;; goeson.lisp - a machine whose guest goes on after each run, for goeson.cmake.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

;; a machine for the test of a run that goes on (goeson.cmake): with --goes-on its guest runs beside the run loop, as
;; the PS3's threads do on host threads, and its clock is the host's; without, it is at rest after every run

(defpackage :goesontest
  (:use :cl :core :lib :run))

(in-package :core)
(defhost host-test-pause ((on (unsigned-byte 32))) nil nil)

(in-package :goesontest)

(declaim (type u64 *opt-goes-on* *opt-rest-in-run* *opt-close-at* *opt-pause-at* *frames* *insns* *rests* *asked* *limited* *wrong*) (type u8 *rest*))
(defparameter *opt-goes-on* 0)
(defparameter *opt-rest-in-run* 0)
(defparameter *opt-close-at* 0)
(defparameter *opt-pause-at* 0)
(defparameter *frames* 0)
(defparameter *insns* 0)
(defparameter *rests* 0)       ; the rests that stopped the guest
(defparameter *asked* 0)       ; the turns' window looks given to the drawing thread
(defparameter *limited* 0)     ; the runs with an end in time
(defparameter *wrong* 0)       ; the commands' ends and summaries with the guest still running
(defparameter *rest* 1)

(define-machine-options "IMAGE: anything (the test machine boots nothing)"
  (:flag "--goes-on" *opt-goes-on* "the guest goes on after each run")
  (:flag "--rest-in-run" *opt-rest-in-run* "each run needs the machine at rest before its guest runs")
  (:number "--close-at" *opt-close-at* "N" "the window is asked to close during frame N")
  (:number "--pause-at" *opt-pause-at* "N" "a pause that begins during frame N and is over before the guest is at rest"))

(defun machine-boot () 0)
(defun machine-frames () *frames*)
(defun machine-insns () *insns*)
(defun machine-clock () (host-real-usec))
(defun machine-clock-host-p () (= *opt-goes-on* 1))

(defun machine-run (until)
  (declare (type u64 until))
  (when (/= until #xFFFFFFFFFFFFFFFF) (setq *limited* (+ *limited* 1)))
  (when (= *opt-rest-in-run* 1) (machine-rest))
  (setq *frames* (+ *frames* 1) *insns* (+ *insns* (run-insns-left 100)))
  (when (= *opt-goes-on* 1) (setq *rest* 0))
  (when (= *frames* *opt-close-at*) (host-win-inject win-ev-close 0 0))
  (when (= *frames* *opt-pause-at*) (core::host-test-pause 1))
  +run-go+)

(defun machine-rest ()
  (when (= *rest* 0)
    ;; what the guest ran beside the loop since the last run
    (setq *rest* 1 *rests* (+ *rests* 1) *insns* (+ *insns* 7))
    (when (= *frames* *opt-pause-at*) (core::host-test-pause 0)))
  nil)

(defun machine-window-ask ()
  "the drawing thread's look, as a presenter's: it takes the window's events where the window gives them to any thread"
  (if (= *rest* 1)
      nil
      (progn (setq *asked* (+ *asked* 1))
             (when (= (host-win-get 0 win-taker) win-taker-any) (host-win-pump))
             (when (window-turn *frames*) (window-close-note))
             t)))

(defun machine-status ()
  (when (= *rest* 0) (setq *wrong* (+ *wrong* 1)))
  (say 0 "ok frame " (udec *frames*) " insns " (udec *insns*)))

(defun machine-summary (real-us)
  (declare (type u64 real-us) (ignorable real-us))
  (when (= *rest* 0) (setq *wrong* (+ *wrong* 1)))
  (say 0 "goeson: frames " (udec *frames*) " insns " (udec *insns*) " rests " (udec *rests*) " asked " (udec *asked*)
       " limited " (udec *limited*) " wrong " (udec *wrong*))
  nil)

(define-machine-entry)
