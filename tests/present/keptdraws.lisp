;;;; keptdraws.lisp - the draws of indices.lisp in three frames, their vertices and indices kept (src/core/gfx/kept.lisp)
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; After each frame: what was put into the upload space, and what the draws were given. The second frame puts nothing
;;;; from guest memory again and binds the same places. Then a colour is written: all that lies in its page is put again,
;;;; in other places, for the second frame may still be drawn.

(in-package :sys.ps3.present)

(setq *print-pretty* nil)
(defvar *model* (isa.vk:make-vk-model))
(setq *present-arena* (isa.vk:vkm-arena *model*)
      isa.vk:*vk-reference-model* *model*
      isa.vk:*vk-trace* *present-arena*
      *present-trace* t)

; the host's question, by the pages that STORE writes
(defparameter *asked* (make-hash-table))
(defparameter *clock* 0)
(defun model-written (ea bytes point)
  (declare (ignore point))
  (loop for page from (ash ea -12) to (ash (+ ea bytes -1) -12)
        maximize (or (gethash page *asked*) (setf (gethash page *asked*) (incf *clock*)))))
(setf (symbol-function 'host-mem-written-known) (lambda () 1)
      (symbol-function 'host-mem-written-clock) (lambda () (incf *clock*))
      (symbol-function 'host-mem-written) #'model-written
      (symbol-function 'host-mem-written-note) (lambda (ea bytes) (declare (ignore ea bytes)) (clrhash *asked*)))
(defun store (ea word) (mem-write 32 ea word) (remhash (ash ea -12) *asked*))

(defun starts (line what) (and (>= (length line) (length what)) (string= what line :end2 (length what))))
(defun frame (label)
  (mem-write 32 (+ +control+ 4) #x1000)
  (mem-write 32 +control+ (frame-end))
  (let ((said (with-output-to-string (*standard-output*) (rsx-run *rsx* 1000))) (at 0))
    (format t "~A~%" label)
    (loop for end = (position #\Newline said :start at) while end do
      (let ((line (subseq said at end)))
        (when (some (lambda (what) (starts line what))
                    '("vkp put-guest" "vkp put-indices" "vkCmdBindVertex" "vkCmdBindIndex" "vkCmdDrawIndexed"))
          (format t "  ~A~%" line)))
      (setq at (+ end 1)))))

(let ((r *rsx*))
  (setf (rsx-io-base r) +io+ (rsx-io-size r) #x1000000 (rsx-control r) +control+ (rsx-label-base r) +labels+
        (aref (rsx-display-width r) 0) 64 (aref (rsx-display-height r) 0) 32 (rsx-display-count r) 1)
  (dotimes (i 28) (mem-write 32 (+ +io+ #x100000 (* 4 i)) (aref *positions* i)))
  (dotimes (i 7) (mem-write 32 (+ +io+ #x100100 (* 4 i)) (aref *colours* i)))
  (dotimes (i 3) (mem-write 16 (+ +io+ #x100200 (* 2 i)) i))
  (loop for x in '(1 2 4 3 #xFFFFFFFF) for i from 0 do (mem-write 32 (+ +io+ #x100210 (* 4 i)) x))
  (dotimes (i 4) (mem-write 32 (+ #xC0020000 (* 4 i)) (aref *fragment-program* i)))
  (dotimes (i (length *frame*)) (mem-write 32 (+ +io+ #x1000 (* 4 i)) (aref *frame* i))))
(with-output-to-string (*standard-output*) (present-open 64 32 2))
(frame "the first frame")
(frame "the same again")
(store (+ +io+ #x100100) #xFFFFFFFF)
(frame "after a colour was written, in the page of them all")
(with-output-to-string (*standard-output*) (present-close))
