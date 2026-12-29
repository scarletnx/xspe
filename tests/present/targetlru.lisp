;;;; targetlru.lisp - the table of render targets when it is full: which one gives way, and what is said of it (#3977).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; On the reference hosts, without a GPU. A frame draws one target first, then others, taken in turn from three times as many
;;;; addresses as the table has room for, and samples the first one last.

(in-package :present)

(setq *print-pretty* nil)
(defvar *format* (tf-code (find-if (lambda (f) (and (/= (present-surface-vk-format (tf-code f)) 0)
                                                    (= (present-surface-depth-p (tf-code f)) 0)))
                                   (remove-if (function tf-host) *texfmts*))))

(defun frames (share)
  "as many frames as put each address out, with a SHAREth of the table in other targets each -> in how many the first
   target was gone when it was sampled"
  (let* ((p (make-present)) (turn 0) (gone 0) (others (floor (present-targets) share))
         (addresses (* 3 (present-targets))) (frames (* 6 share)))
    (present-reset-common p)
    (dotimes (f frames)
      (present-target p #x1000000 1280 720 *format*)
      (dotimes (k others)
        (present-target p (+ #x2000000 (* #x10000 turn)) 256 256 *format*)
        (setq turn (mod (+ turn 1) addresses)))
      (when (= (present-target-at p #x1000000) 0) (setq gone (+ gone 1))))
    (format t "1/~D of the table in others a frame: gone in ~D of ~D frames, ~D times the table put out~%"
            share gone frames (floor (pr-target-evicted p) (present-targets)))))
(frames 32)
(frames 7)

;; what a machine notes of a target goes where its slot goes
(let ((p (make-present)))
  (present-reset-common p)
  (dotimes (i 5)
    (present-target p (+ #x2000000 (* #x10000 i)) 64 64 *format*)
    (setf (aref (pr-target-offset p) i) (+ 100 i)))
  (present-target-forget p #x2010000)
  (format t "five targets, the second forgotten:~{ ~D~}, and a new one ~D~%"
          (loop for i in '(0 2 3 4) collect (aref (pr-target-offset p) (- (present-target-at p (+ #x2000000 (* #x10000 i))) 1)))
          (progn (present-target p #x9000000 64 64 *format*)
                 (aref (pr-target-offset p) (- (present-target-at p #x9000000) 1)))))

;; the table's cursor is in the keys of what was resolved for a pass: each target that gives way moves it
(let ((p (make-present)) (was 0) (same 0))
  (present-reset-common p)
  (dotimes (i (present-targets)) (present-target p (+ #x2000000 (* #x10000 i)) 64 64 *format*))
  (present-target-drawn p #x2000000 64 64 *format* 0)
  (present-target-drawn p #x2010000 64 64 *format* 0)
  (dotimes (i 6)
    (setq was (pr-target-next p))
    (present-target p (+ #x9000000 (* #x10000 i)) 64 64 *format*)
    (when (= was (pr-target-next p)) (setq same (+ same 1))))
  (format t "six more: ~D put out, ~D of them drawn and not written back; the cursor stood still ~D times~%"
          (pr-target-evicted p) (pr-target-lost p) same))
