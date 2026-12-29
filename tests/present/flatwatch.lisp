;;;; flatwatch.lisp - what the presenter keeps for as long as guest memory is not written: its tokens (flatwatch.lisp), a texture's
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; checksum (common.lisp), over the host's question (HOST-MEM-WRITTEN)
;;;;
;;;; The host here is a model: a set of written pages that a question empties, as the kernel's note is, and the generation of
;;;; each page. A copy is good until its page is written, whoever asked in between; a page that two copies share is told to
;;;; both; what cannot be told is never good. A place in the command stream asks once.

(in-package :present)

(defparameter *written* (make-hash-table))
(defparameter *gen* (make-hash-table))
(defparameter *at-point* (make-hash-table))
(defparameter *clock* 0)
(defparameter *asked* 0)
(defparameter *blind* nil)
(defparameter *known* 1)

(defun model-host-mem-written-known () *known*)
(defun model-host-mem-written-clock () (incf *clock*))
(defun model-host-mem-written (ea bytes point)
  (if (or *blind* (= *known* 0) (= bytes 0))
      #xFFFFFFFFFFFFFFFF
      (let ((newest 0))
        (loop for page from (ash ea -12) to (ash (+ ea bytes -1) -12) do
          (unless (and (/= point 0) (eql (gethash page *at-point*) point))
            (incf *asked*)
            (setf (gethash page *at-point*) point)
            (when (or (gethash page *written*) (null (gethash page *gen*)))
              (remhash page *written*)
              (setf (gethash page *gen*) (incf *clock*))))
          (setq newest (max newest (gethash page *gen*))))
        newest)))
(defun model-host-mem-written-note (ea bytes)
  (when (> bytes 0)
    (if (= bytes #xFFFFFFFF)
        (maphash (lambda (page g) (declare (ignore g)) (setf (gethash page *written*) t)) *gen*)
        (loop for page from (ash ea -12) to (ash (+ ea bytes -1) -12) do (setf (gethash page *written*) t)))))
(defun store (ea) (mem-write 32 ea 7) (setf (gethash (ash ea -12) *written*) t))

(setf (symbol-function 'host-mem-written-known) #'model-host-mem-written-known
      (symbol-function 'host-mem-written-clock) #'model-host-mem-written-clock
      (symbol-function 'host-mem-written) #'model-host-mem-written
      (symbol-function 'host-mem-written-note) #'model-host-mem-written-note)

(defparameter *wrong* 0)
(defun check (what got want)
  (unless (equal got want) (incf *wrong*))
  (format t "~A ~A~@[: got ~A~]~%" (if (equal got want) "ok   " "WRONG") what (if (equal got want) nil got)))
(defun stale (ea bytes token) (present-wpg-written-since-p ea bytes token))
(defun take (ea bytes) (present-wpg-arm-and-now ea bytes))

(defun hashed (address bytes)
  "the checksum of these bytes, right or not, and how many bytes were read for it"
  (let* ((made (tsm-made *texture-sums*)) (h (present-texture-hash address bytes)))
    (list (if (= h (present-texture-sum address bytes)) 'right 'wrong) (- (tsm-made *texture-sums*) made))))

(defun texture-sums-main ()
  (dotimes (i 2048) (mem-write 32 (+ #x500000 (* 4 i)) (* i 77)))
  (check "a texture is read at its first use" (hashed #x500000 6000) '(right 6000))
  (check "and not again" (list (hashed #x500000 6000) (hashed #x500000 6000)) '((right 0) (right 0)))
  (check "part of it is another" (hashed #x500000 64) '(right 64))
  (store #x501700)
  (check "a store in its last page: read again" (list (hashed #x500000 6000) (hashed #x500000 6000)) '((right 6000) (right 0)))
  (check "a texture in the first page only is not" (hashed #x500000 64) '(right 0))
  (host-mem-written-note #x501000 4)
  (check "nor for a device's write to the second" (hashed #x500000 64) '(right 0))
  (check "which is read for the one that has it" (hashed #x500000 6000) '(right 6000))
  ;; two that take one place: each is right, whichever came last
  (let ((other #x903000))
    (check "another in its place" (list (hashed other 6000) (first (hashed #x500000 6000)) (first (hashed other 6000)))
           '((right 6000) right right)))
  (let ((*blind* t))
    (store #x500000)
    (check "a host that cannot tell: read each time" (list (hashed #x500000 6000) (hashed #x500000 6000))
           '((right 6000) (right 6000))))
  (check "nothing at all" (first (hashed #x500000 0)) 'right)
  ;; 8 x 6000 + 64 bytes above, and 3 x 6000 + 2 x 64
  (check "what was read and what was not, in KiB" (list (present-texture-sums-kib 0) (present-texture-sums-kib 1)) '(46 17)))

(defun flatwatch-main ()
  (setq *known* 0)
  (check "a host that cannot tell changes nothing" (list (present-flat-watch-open) (present-wpg-tracked-p)) '(0 0))
  (setq *known* 1)
  (check "one that can is used" (list (present-flat-watch-open) (present-wpg-tracked-p)) '(1 1))
  (let ((a (take #x100000 #x1000)) (b (take #x100800 #x1000)))
    (check "two copies that share a page" (list (stale #x100000 #x1000 a) (stale #x100800 #x1000 b)) '(0 0))
    (store #x100900)
    (check "a store to it is told to both" (list (stale #x100000 #x1000 a) (stale #x100800 #x1000 b) (stale #x100000 #x1000 a))
           '(1 1 1))
    (setq a (take #x100000 #x1000))
    (check "copied again, one is good and the other is not" (list (stale #x100000 #x1000 a) (stale #x100800 #x1000 b)) '(0 1)))
  ;; the store is found by the question that arms: the copy made next has it already
  (store #x200000)
  (let ((a (take #x200000 16)))
    (check "a write before the copy costs no second one" (stale #x200000 16 a) 0)
    (check "no token equals the time now" (= a (present-wpg-now)) nil)
    (present-wpg-mark-range #x200000 4)
    (check "a device's write" (stale #x200000 16 a) 1)
    (setq a (take #x200000 16))
    (present-wpg-reset)
    (check "a reset ends every copy" (stale #x200000 16 a) 1))
  (let ((*blind* t))
    (check "memory that cannot be told is not armed" (take #x300000 16) 0)
    (check "and no token is good" (stale #x300000 16 #xFFFFFFFFFFFFFF) 1))
  (check "an address past the flat memory" (take #x100000000 16) 0)
  (check "nothing at all is never written" (stale #x300000 0 1) 0)
  ;; a place in the command stream: asked once at each, and a write is told at the next
  (setq *present-flat-point* 1)
  (let ((a (take #x400000 #x2000)) (n *asked*))
    (dotimes (i 5) (stale #x400000 #x1000 a) (stale #x401000 #x1000 a))
    (check "asked once at a place" (- *asked* n) 0)
    (store #x401000)
    (setq *present-flat-point* 2)
    (check "the next place asks again" (list (stale #x400000 #x1000 a) (stale #x401000 #x1000 a) (- *asked* n)) '(0 1 2)))
  (setq *present-flat-point* 0)
  (present-flat-watch-close)
  (check "closed" (present-wpg-tracked-p) 0)
  (texture-sums-main)
  (format t "wrong ~D~%" *wrong*))
(flatwatch-main)
