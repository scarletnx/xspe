;; a machine for the live pad test (padlive.cmake): a frame a run, pad 0 read every frame and said when it changes,
;; so the test sees what the guest got from a pad script with the live keyboard and pad merged over it

(defpackage :padlivetest
  (:use :cl :core :lib :run))

(in-package :padlivetest)

(declaim (type u64 *frames* *last* *front* *rear*))
(defparameter *frames* 0)
(defparameter *last* 0)
(defparameter *front* 0)
(defparameter *rear* 0)

(define-machine-options "IMAGE: anything (the test machine boots nothing)")

(defun machine-boot () 0)
(defun machine-frames () *frames*)

(defun machine-run (until)
  (declare (type u64 until) (ignorable until))
  (let ((now (logior (ash (logand (host-pad-state 0) #xFFFF) 32) (host-pad-axes 0))))
    (declare (type u64 now))
    (unless (= now *last*)
      (say 0 "pad: frame " (udec *frames*) " buttons " (hex (ash now -32) 4) " sticks " (hex (logand now #xFFFFFFFF) 8))
      (setq *last* now)))
  (let ((front (host-pointer 0)) (rear (host-pointer 1)))
    (declare (type u64 front rear))
    (unless (and (= front *front*) (= rear *rear*))
      (say 0 "touch: frame " (udec *frames*) " front " (hex front 9) " rear " (hex rear 9))
      (setq *front* front *rear* rear)))
  (setq *frames* (+ *frames* 1))
  +run-go+)

(defun machine-summary (real-us)
  (declare (type u64 real-us) (ignorable real-us))
  (say 0 "run: summary")
  nil)

(define-machine-entry)
