;;;; y2r_random.lisp - the Y2R engine by its instructions (src/isa/pica/y2rpx.lisp) against the same written by hand
;;;; (y2r_before.lisp) on random states and pictures (ctr_y2r_random): every byte of the output and the words around it.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.ctr)

(defconstant +in+ #x14000000)
(defconstant +out+ #x14020000)
(defconstant +out-bytes+ #x4000)

(mem-set-mode 0)
(fc-alloc-linear #x14000000 #x40000)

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

(declaim (type (simple-array u32 (4096)) *r-hand*))
(defvar *r-hand* (make-array 4096 :element-type 'u32 :initial-element 0))

(defun r-state ()
  "a random state of the engine that Y2R-CHECK takes, a small picture"
  (setq *y2r-in* (r-below 5) *y2r-out* (r-below 4) *y2r-rotation* (r-below 4) *y2r-block* (r-below 2)
        *y2r-width* (* 8 (+ 1 (r-below 4))) *y2r-alpha* (r-below 256))
  (setq *y2r-lines* (if (= *y2r-block* 1) (* 8 (+ 1 (r-below 2))) (+ 1 (r-below 16))))
  (when (y2r-420-p)   ; a 4:2:0 strip has its lines two by two
    (setq *y2r-lines* (* 8 (+ 1 (r-below 2)))))
  (dotimes (i 8)
    (setf (aref *y2r-coef* i) (if (< (r-below 3) 2) (y2r-standard (r-below 4) i) (logand (r-bits) #xFFFF))))
  (let ((bpp (isa.pica:pica-pixel-bytes (y2r-pixel-format))))
    (declare (type u32 bpp))
    (dotimes (s 4)
      (setf (aref *y2r-addr* s) (if (= s 3) +out+ (+ +in+ (* s #x4000)))
            (aref *y2r-unit* s) (cond ((= s 3) (* bpp 8 (+ 1 (r-below 2)))) (t (* 8 (y2r-sample-bytes) (+ 1 (r-below 2)))))
            (aref *y2r-gap* s) (* 4 (r-below 3))))
    (when (= *y2r-in* 4) (setf (aref *y2r-unit* 0) 16)))
  nil)

(defun r-clear () (dotimes (i 4096) (mem-write-out i (wrap 32 (* i #x9E3779B1)))) nil)

(defun mem-write-out (i v)
  (declare (type u32 i v))
  (dotimes (k 4) (wr8 (+ +out+ (* 4 i) k) (ldb (byte 8 (* 8 k)) v)))
  nil)

(dotimes (i #x10000) (wr8 (+ +in+ i) (logand (r-bits) #xFF)))

(let ((bad 0) (ran 0))
  (declare (type u32 bad ran))
  (dotimes (k r-states)
    (r-state)
    (when (= (y2r-check) 1)
      (setq ran (+ ran 1))
      (r-clear)
      (old-y2r-convert)
      (dotimes (i 4096) (setf (aref *r-hand* i) (rd32 (+ +out+ (* 4 i)))))
      (r-clear)
      (y2r-convert)
      (let ((differ 0))
        (declare (type u32 differ))
        (dotimes (i 4096)
          (unless (= (aref *r-hand* i) (rd32 (+ +out+ (* 4 i)))) (setq differ (+ differ 1))))
        (unless (= differ 0)
          (setq bad (+ bad 1))
          (when (< bad 5)
            (format t "state ~D: ~D words differ (in ~D out ~D rot ~D block ~D ~D x ~D)~%" k differ *y2r-in* *y2r-out*
                    *y2r-rotation* *y2r-block* *y2r-width* *y2r-lines*))))))
  (format t "y2r: ~D states, ~D converted, ~D differ~%" r-states ran bad))
