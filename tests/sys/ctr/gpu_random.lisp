;;;; gpu_random.lisp - the fill and transfer engines by their rules (src/isa/ctrxfer) against the same written by hand
;;;; (gpu_before.lisp) on random commands over random memory: every word of it, the counters, what CTR-GPU-SYNC is told.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The source and the output lie in one region, so that many states overlap them, and some have them in VRAM.

(in-package :sys.ctr)

(defconstant +region+ #x14000000)
(defconstant +words+ 8192 "the words of the region and of the piece of VRAM that are compared")

(declaim (type u64 *r-seed*))
(defparameter *r-seed* #x2545F4914F6CDD1D)
(defun r-bits ()
  (let ((x *r-seed*))
    (declare (type u64 x))
    (setq x (logxor x (wrap 64 (ash x 13))))
    (setq x (logxor x (ash x -7)))
    (setq x (logxor x (wrap 64 (ash x 17))))
    (setq *r-seed* x)
    (wrap 32 (ash x -20))))
(defun r-below (n) (declare (type u32 n)) (wrap 32 (mod (r-bits) n)))

(declaim (type (simple-array u32 (16384)) *start* *hand*) (type (simple-array u32 (64)) *synced* *synced-hand*)
         (type u32 *synced-n*))
(defvar *start* (make-array 16384 :element-type 'u32 :initial-element 0))
(defvar *hand* (make-array 16384 :element-type 'u32 :initial-element 0))
(defvar *synced* (make-array 64 :element-type 'u32 :initial-element 0))
(defvar *synced-hand* (make-array 64 :element-type 'u32 :initial-element 0))
(defparameter *synced-n* 0)

(declaim (notinline ctr-gpu-sync))
(defun ctr-gpu-sync (va bytes)
  (when (< *synced-n* 31)
    (setf (aref *synced* (* 2 *synced-n*)) va (aref *synced* (+ 1 (* 2 *synced-n*))) bytes)
    (setq *synced-n* (+ *synced-n* 1)))
  nil)

(defun word-va (i)
  (declare (type u32 i))
  (if (< i +words+) (+ +region+ (* 4 i)) (+ +vram-base+ (* 4 (- i +words+)))))

(defun restore () (dotimes (i 16384) (wr32 (word-va i) (aref *start* i))) nil)

(defun address ()
  "somewhere in the middle of the region or of VRAM, mostly on 8 bytes"
  (let ((a (if (< (r-below 6) 1)
               (+ +vram-base+ #x1000 (r-below #x5000))
               (+ +region+ #x1000 (r-below #x5000)))))
    (declare (type u32 a))
    (if (< (r-below 8) 1) a (logand a #xFFFFFFF8))))

(defun near (a)
  "an address near A: the two overlap"
  (declare (type u32 a))
  (if (< (r-below 2) 1) a (wrap 32 (- (+ a (* 4 (r-below 64))) 128))))

(defun extent () (if (< (r-below 40) 1) 0 (+ 1 (r-below 24))))

(declaim (type u32 *a1* *a2* *a3* *a4* *a5* *engine*))
(defparameter *engine* 0 "0 a fill, 1 a display transfer, 2 a texture copy")
(defparameter *a1* 0) (defparameter *a2* 0) (defparameter *a3* 0) (defparameter *a4* 0) (defparameter *a5* 0)

(defun r-format () (if (< (r-below 40) 1) (r-below 8) (r-below 5)))

(defun r-command ()
  (setq *engine* (case (r-below 8) (0 0) (1 2) (t 1)))
  (case *engine*
    (0 (setq *a1* (+ (address) (r-below 8)) *a2* (wrap 32 (- (+ *a1* (r-below 600)) 40)) *a3* (r-bits)
             *a4* (logand (r-bits) #x303)))
    (1 (setq *a1* (address))
       (setq *a2* (if (< (r-below 3) 1) (near *a1*) (address)))
       (let* ((wide (= (r-below 6) 0))
              (ow (if wide (+ 65 (r-below 32)) (extent)))
              (oh (if wide (+ 1 (r-below 4)) (extent)))
              (iw (if wide ow (if (< (r-below 3) 1) ow (if (< (r-below 2) 1) (+ ow (r-below 16)) (extent)))))
              (ih (if wide oh (if (< (r-below 2) 1) oh (extent))))
              (scaling (if wide 0 (if (< (r-below 2) 1) 0 (if (< (r-below 20) 1) 3 (+ 1 (r-below 2)))))))
         (declare (type u32 ow oh iw ih scaling))
         (setq *a3* (logior iw (ash ih 16)) *a4* (logior ow (ash oh 16)))
         (setq *a5* (logior (logand (r-bits) #x27) (ash (r-format) 8) (ash (r-format) 12) (ash scaling 24)
                            (logand (r-bits) #x00FF0000)))
         ;; linear with a scaling is refused: most states with it have none
         (when (and (logbitp 1 *a5*) (< (r-below 4) 3)) (setq *a5* (logand *a5* (lognot (ash 3 24)))))))
    (t (setq *a1* (address))
       (setq *a2* (if (< (r-below 3) 1) (near *a1*) (address)))
       (setq *a3* (r-below 1200)
             *a4* (logior (r-below 6) (ash (r-below 4) 16))
             *a5* (logior (r-below 6) (ash (r-below 4) 16)))))
  nil)

(defun run (old)
  "the command, by the old text or the new -> what it returns"
  (declare (type u32 old))
  (setq *synced-n* 0 *gx-fills* 0 *gx-transfers* 0 *gx-copies* 0 *gx-refused* 0)
  (case *engine*
    (0 (if (= old 1) (old-gpu-fill *a1* *a2* *a3* *a4*) (gpu-fill *a1* *a2* *a3* *a4*)) 0)
    (1 (if (= old 1) (old-gpu-display-transfer *a1* *a2* *a3* *a4* *a5*) (gpu-display-transfer *a1* *a2* *a3* *a4* *a5*)))
    (t (if (= old 1) (old-gpu-texture-copy *a1* *a2* *a3* *a4* *a5*) (gpu-texture-copy *a1* *a2* *a3* *a4* *a5*)) 0)))

(defun counters () (+ *gx-fills* (* 4 *gx-transfers*) (* 16 *gx-copies*) (* 64 *gx-refused*) (* 256 *synced-n*)))

(defun gpu-judge ()
  (let ((bad 0) (written 0) (fills 0) (transfers 0) (copies 0) (refused 0) (overlap 0) (line-hits 0))
    (declare (type u32 bad written fills transfers copies refused overlap line-hits))
    (mem-set-mode 0)
    (fc-alloc-linear #x14000000 #x40000)
    (ctr-map #x14000000 #x40000 +ms-continuous+ 3)
    (ctr-map +vram-base+ #x8000 +ms-io+ 3)
    (setq *xfer-line-hits* 0)
    (dotimes (i 16384) (setf (aref *start* i) (r-bits)))
    (restore)
    (dotimes (k r-states)
      (r-command)
      (let ((r (run 1)) (c (counters)) (n *synced-n*))
        (declare (type u32 r c n))
        (dotimes (i 16384) (setf (aref *hand* i) (rd32 (word-va i))))
        (dotimes (i 62) (setf (aref *synced-hand* i) (aref *synced* i)))
        (restore)
        (let ((r2 (run 0)) (differ 0) (changed 0))
          (declare (type u32 r2 differ changed))
          (dotimes (i 16384)
            (unless (= (aref *hand* i) (rd32 (word-va i))) (setq differ (+ differ 1)))
            (unless (= (aref *hand* i) (aref *start* i)) (setq changed (+ changed 1))))
          (dotimes (i (* 2 n))
            (unless (= (aref *synced-hand* i) (aref *synced* i)) (setq differ (+ differ 1))))
          (unless (and (= r r2) (= c (counters))) (setq differ (+ differ 1)))
          (when (> changed 0) (setq written (+ written 1)))
          (setq fills (+ fills *gx-fills*) transfers (+ transfers *gx-transfers*) copies (+ copies *gx-copies*)
                refused (+ refused *gx-refused*))
          (when (and (> *synced-n* 1) (< (if (> *a1* *a2*) (- *a1* *a2*) (- *a2* *a1*)) 256)) (setq overlap (+ overlap 1)))
          (unless (= differ 0)
            (setq bad (+ bad 1))
            (when (< bad 6)
              (format t "state ~D: ~D differ; engine ~D ~X ~X ~X ~X ~X~%" k differ *engine* *a1* *a2* *a3* *a4* *a5*))))
        (restore)))
    (setq line-hits *xfer-line-hits*)
    (format t "ctr gpu: ~D states, ~D wrote, ~D fills, ~D transfers, ~D copies, ~D refused, ~D near, ~D line-fast, ~D differ~%"
            r-states written fills transfers copies refused overlap line-hits bad)
    (if (and (= bad 0) (or (< r-states 1000) (> line-hits 0))) 0 1)))

(define-entry main "main" () (gpu-judge))
