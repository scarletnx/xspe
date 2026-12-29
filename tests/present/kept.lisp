;;;; kept.lisp - what stays in the upload space from frame to frame (src/core/gfx/kept.lisp), over a model of the card
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The host is flatwatch.lisp's model: pages that were written since the last question. The card is a model too: for each
;;;; 64 bytes of the upload space it has what was converted there, which is the word of the reading and the state its pages
;;;; had. A frame's draws keep what they were given; the frame is read when it is done, a frame later than it was recorded,
;;;; and then each draw must find in its place what guest memory had when it was drawn.

(in-package :present)

(defparameter *states* (make-hash-table))  ; page -> the number of the store that wrote it last
(defparameter *stores* 0)
(defparameter *asked* (make-hash-table))   ; page -> its generation, absent: written since
(defparameter *clock* 0)
(defparameter *card* (make-array 65536 :initial-element nil))
(defparameter *frames* (list nil nil))     ; the draws of the frame being recorded, and of the one before it
(defparameter *wrong* 0)
(defparameter *between* nil "called when a reading's bytes were read and before they are used")
(defparameter *p* *present*)

(defun pages (ea bytes) (loop for page from (ash ea -12) to (ash (+ ea bytes -1) -12) collect page))
(defun store (ea &optional (bytes 4))
  (dolist (page (pages ea bytes)) (setf (gethash page *states*) (incf *stores*)) (remhash page *asked*)))
(defun model-written (ea bytes point)
  (declare (ignore point))
  (reduce #'max (mapcar (lambda (page) (or (gethash page *asked*) (setf (gethash page *asked*) (incf *clock*))))
                        (pages ea bytes))))
(defun model-note (ea bytes)
  (if (= bytes #xFFFFFFFF) (clrhash *asked*) (dolist (page (pages ea bytes)) (remhash page *asked*))))
(setf (symbol-function 'host-mem-written-known) (lambda () 1)
      (symbol-function 'host-mem-written-clock) (lambda () (incf *clock*))
      (symbol-function 'host-mem-written) #'model-written
      (symbol-function 'host-mem-written-note) #'model-note)

(defun check (what got want)
  (unless (equal got want) (incf *wrong*))
  (format t "~A ~A~@[: got ~A~]~%" (if (equal got want) "ok   " "WRONG") what (if (equal got want) nil got)))

(defun made-of (ea bytes how) (list how ea (mapcar (lambda (page) (gethash page *states* 0)) (pages ea bytes))))
(defun cells (at room) (loop for c from (ash at -6) to (ash (+ at room -1) -6) collect c))

(defun draw (ea bytes how room)
  "a draw that reads this -> 0 the ring, 1 it was there, 2 it was made, and the place"
  (multiple-value-bind (what at) (present-kept-find *p* ea bytes how room)
    (when (= what 2)
      (let ((made (made-of ea bytes how)))
        (when *between* (funcall *between*))
        (dolist (c (cells at room)) (setf (aref *card* c) made))))
    (unless (= what 0) (push (list at room (made-of ea bytes how)) (first *frames*)))
    (values what at)))
(defun was (&rest draw) (values (apply #'draw draw)))

(defparameter *torn* 0 "places that had something else when their frame was done")
(defun next-frame ()
  "the frame before the one that was recorded last is done"
  (dolist (d (second *frames*))
    (destructuring-bind (at room made) d
      (dolist (c (cells at room)) (unless (equal (aref *card* c) made) (incf *torn*)))))
  (setq *frames* (list nil (first *frames*)))
  (present-kept-turn))

(defun words ()
  (let ((v (present-kept-vertices 24 12 12 #x42)) (i (present-kept-indices 1 1 #xFFFFFFFF)))
    (check "another stride, size, made size or format is another reading"
           (length (remove-duplicates (list v (present-kept-vertices 28 12 12 #x42) (present-kept-vertices 24 16 12 #x42)
                                            (present-kept-vertices 24 12 16 #x42) (present-kept-vertices 24 12 12 #x43)
                                            (present-kept-vertices 24 12 12 #x80000042))))
           6)
    (check "and so are other indices, another restart index, none"
           (length (remove-duplicates (list v i (present-kept-indices 0 1 #xFFFF) (present-kept-indices 1 1 #xFFFFFFFE)
                                            (present-kept-indices 1 0 0) (present-kept-indices 0 0 0)
                                            (present-kept-indices 1 1 #xFFFF))))
           7)
    (check "a restart index that is off is no difference" (present-kept-indices 1 0 5) (present-kept-indices 1 0 6))
    (check "what does not fit the word is not kept"
           (list (present-kept-vertices 16384 12 12 1) (present-kept-vertices 24 128 12 1) (present-kept-vertices 24 12 128 1))
           '(0 0 0))
    (check "the largest that fit" (integer-length (present-kept-vertices 16383 127 127 #xFFFFFFFF)) 62)))

(defun one-by-one ()
  (check "closed, all goes to the ring" (was #x100000 1200 1 1200) 0)
  (check "it opens where the host tells" (list (present-flat-watch-open) (present-kept-open #x10000 #x20000 2)) '(1 1))
  (check "made once, there for the next draw" (list (was #x100000 1200 1 1200) (was #x100000 1200 1 1200)) '(2 1))
  (next-frame)
  (check "and for the next frame" (was #x100000 1200 1 1200) 1)
  (check "two readings of the same bytes" (list (was #x100000 1200 5 2400) (was #x100000 1200 1 1200) (was #x100000 1200 5 2400))
         '(2 1 1))
  (check "a longer one is another" (list (was #x100000 1300 1 1300) (was #x100000 1300 1 1300)) '(2 1))
  (let ((first (nth-value 1 (draw #x140000 640 1 640))) (seen nil))
    (store #x140000)
    (multiple-value-bind (what at) (draw #x140000 640 1 640)
      (check "written: made again, in another place" (list what (= at first)) '(2 nil)))
    ;; written in each frame: the places of the frames that are done serve again
    (dotimes (i 20)
      (next-frame) (store #x140000)
      (multiple-value-bind (what at) (draw #x140000 640 1 640)
        (unless (= what 2) (incf *wrong*))
        (pushnew at seen)))
    (check "written each frame: three places in turn" (length seen) 3))
  (multiple-value-bind (what at place) (present-kept-find *p* #x150000 64 1 64)
    (declare (ignore at))
    (present-kept-set-note place #x123400005678)
    (check "the caller's word of it" (list what (present-kept-note (nth-value 2 (present-kept-find *p* #x150000 64 1 64))))
           (list 2 #x123400005678)))
  (setq *between* (lambda () (store #x160000)))
  (check "a store while it is made" (was #x160000 64 1 64) 2)
  (setq *between* nil *frames* (list nil (second *frames*)))
  (check "is found by the next look" (list (was #x160000 64 1 64) (was #x160000 64 1 64)) '(2 1))
  (present-wpg-reset)
  (check "a state that was loaded: all is made again" (list (was #x100000 1200 1 1200) (was #x140000 640 1 640)) '(2 2))
  (check "more than the part" (was #x200000 #x10001 1 #x10001) 0)
  (dotimes (i 3) (next-frame))
  (check "no draw found another's bytes" *torn* 0))

(defun full ()
  "small places take the part, then a large one is asked for"
  (present-kept-open #x10000 #x20000 2)
  (check "small ones fill it" (loop for i below 1024 count (= (was (+ #x300000 (* 64 i)) 64 1 64) 2)) 1024)
  (check "a large one goes to the ring" (was #x400000 #x8000 1 #x8000) 0)
  (check "and everything else, while a frame may read the part" (was #x300000 64 1 64) 0)
  (next-frame)
  (check "the next frame's too" (was #x400000 #x8000 1 #x8000) 0)
  (next-frame)
  (check "then it is cut anew" (list (was #x400000 #x8000 1 #x8000) (was #x400000 #x8000 1 #x8000) (was #x300000 64 1 64)
                                     (present-kept-drains))
         '(2 1 2 1))
  (dotimes (i 3) (next-frame))
  (check "no draw found another's bytes" *torn* 0))

(defparameter *seed* 1)
(defun dice (n) (setq *seed* (mod (+ (* *seed* 1103515245) 12345) 2147483648)) (mod (ash *seed* -8) n))

(defun many ()
  "frames of draws of all sizes, and stores between them"
  (present-kept-open #x10000 #x50000 2)
  (let ((counts (list 0 0 0)))
    (dotimes (f 400)
      (dotimes (i 30)
        (let* ((n (dice 60)) (bytes (+ 1 (mod (* n n 37) (if (< n 50) 3000 40000)))))
          (incf (nth (was (+ #x800000 (* n #x3400)) bytes (+ 1 (mod n 3)) (* bytes (+ 1 (mod n 2)))) counts)))
        (when (= (dice 12) 0) (store (+ #x800000 (* (dice 60) #x3400) (dice 3000)))))
      (next-frame))
    (dotimes (i 3) (next-frame))
    (format t "ring ~D, there ~D, made ~D, cut anew ~D~%" (first counts) (second counts) (third counts) (present-kept-drains))
    (check "12000 draws, none found another's bytes" *torn* 0)))

(words)
(one-by-one)
(full)
(many)
(check "closed" (list (present-kept-open 0 0 1) (was #x100000 1200 1 1200)) '(0 0))
(format t "wrong ~D~%" *wrong*)
