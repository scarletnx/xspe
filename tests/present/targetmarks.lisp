;;;; targetmarks.lisp - the marks of the render targets (src/core/gfx/replay.lisp): one for every target that the table
;;;; holds, found by its address, and none lost when others go.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; On the reference hosts, without a GPU: as many targets as the table has room for, each at its own memory.

(in-package :present)

(setq *print-pretty* nil)
(defvar *format* (tf-code (find-if (lambda (f) (and (/= (present-surface-vk-format (tf-code f)) 0)
                                                    (= (present-surface-depth-p (tf-code f)) 0)))
                                   (remove-if (function tf-host) *texfmts*))))
(defvar *p* (make-present))
(defun place (k) (+ #x1000000 (* #x1000 k)))

(defun drawn (k)
  "target K made and drawn to"
  (present-target *p* (place k) 16 16 *format*)
  (present-replay-mark-target *p* (place k) 64 64 16))

(defun current (from to)
  "how many of the targets FROM up to TO are newer than their memory"
  (loop for k from from below to count (= (present-replay-target-current-p (place k)) 1)))

(defun said (what n of)
  (format t "~A: ~A~%" what (cond ((= n of) "all") ((= n 0) "none") (t (format nil "~D of ~D" n of)))))

(present-reset-common *p*)
(let ((n (present-targets)))
  (dotimes (k n) (drawn k))
  (said "the table full, newer than their memory" (current 0 n) n)
  ;; a mark for memory that no target lies at takes nobody's
  (present-replay-mark-target *p* (place (+ n n)) 64 64 16)
  (said "after a mark without a target" (current 0 n) n)
  ;; each third one's memory is written: found by its hash, or said by a transfer
  (loop for k from 0 below n by 3
        do (if (evenp k)
               (mem-write 32 (+ (place k) 4) #x12345678)
               (present-replay-invalidate-rect (place k) 64 64 16)))
  (said "a third of them written, those" (loop for k from 0 below n by 3 count (= (current k (+ k 1)) 1)) n)
  (said "the others" (loop for k below n unless (= (mod k 3) 0) count (= (current k (+ k 1)) 1)) (- n (ceiling n 3)))
  ;; the GPU writes them again
  (loop for k from 0 below n by 3 do (drawn k))
  (said "drawn again" (current 0 n) n)
  ;; more targets than the table holds: the marks of those that gave way go
  (loop for k from n below (+ n 40) do (drawn k))
  (said "forty more, those" (current n (+ n 40)) 40)
  (said "the targets that are left"
        (loop for k below n count (and (/= (present-target-at *p* (place k)) 0) (= (current k (+ k 1)) 1)))
        (- n 40)))
