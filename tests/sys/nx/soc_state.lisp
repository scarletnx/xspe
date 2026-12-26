;;;; soc_state.lisp - tests of the board's part of a save state: the user's keys out of it and back (soc/state.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.nx.soc)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defun slot (k i) (aref (tse-keys *se*) (+ (* 16 k) i)))
(defun fuse-key (i) (dev-reg *fuse* (+ #x1A4 (* 4 i))))
(defun words (fn) (list (funcall fn 0) (funcall fn 1) (funcall fn 2) (funcall fn 3)))
(defun slot-words (k) (words (lambda (i) (slot k i))))

;; made-up keys: 1..12 by word
(defun start ()
  (soc-reset)
  (dotimes (i 12) (setf (aref *tsec-keys* i) (+ i 1)))
  (soc-sbk)
  (soc-tsec-keys))

(defun test-save ()
  (start)
  (dotimes (i 4) (setf (aref (tse-keys *se*) (+ (* 16 13) i)) (+ 100 i)))   ; the guest's own key in slot 13
  (check "the run has the keys" (list (slot-words 12) (slot-words 14) (words #'fuse-key))
         '((1 2 3 4) (9 10 11 12) (9 10 11 12)))
  (soc-state-note)
  (check "a state has none of them" (list (slot-words 12) (slot-words 14) (words #'fuse-key))
         '((0 0 0 0) (0 0 0 0) (0 0 0 0)))
  (check "what the guest wrote is the machine's" (slot-words 13) '(100 101 102 103))
  (soc-state-note)
  (soc-state-resume)
  (check "the run goes on with them, after two saves too" (list (slot-words 12) (slot-words 13) (slot-words 14) (words #'fuse-key))
         '((1 2 3 4) (100 101 102 103) (9 10 11 12) (9 10 11 12)))
  (setf (aref (tse-keys *se*) (* 16 12)) 77)
  (soc-state-resume)
  (check "once only" (slot 12 0) 77))

(defun test-load ()
  "a state's registers in place of the run's: the keys that were out come back from this run's file"
  (start)
  (soc-state-forget)
  (dotimes (i 4)                                ; as the state has them: slot 12 was out, 14 the guest's zeros
    (setf (aref (tse-keys *se*) (+ (* 16 12) i)) 0 (aref (tse-keys *se*) (+ (* 16 14) i)) 0
          (dev-reg *fuse* (+ #x1A4 (* 4 i))) 0))
  (setq *soc-user-out* 9)
  (soc-state-resume)
  (check "the load's keys" (list (slot-words 12) (slot-words 14) (words #'fuse-key))
         '((1 2 3 4) (0 0 0 0) (9 10 11 12)))
  (check "no state, no complaint" (soc-state-check 1) 1))

(test-save)
(test-load)
