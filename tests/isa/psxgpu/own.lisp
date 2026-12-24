;;;; own.lisp - who has a part of VRAM (src/isa/psxgpu/own.lisp), without a card: the card's copy is a second array.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Random commands (any.lisp) go to a GPU whose card draws alone what it takes (the card: the same rules into the second
;;;; array; it refuses some parts) and to one that draws all on the processor. After each command every pixel of the side
;;;; that is ahead, and of both where neither is, is compared. Then the same with one fault planted in the copies: an
;;;; upload dropped, a read back dropped, a rectangle one row short, one 256 pixels off.

(in-package :isa.psxgpu)

(declaim (type prim *ref* *m*) (type (simple-array (unsigned-byte 16) (524288)) *card*))
(defparameter *ref* (make-prim))        ; all on the processor, no card
(defparameter *m* (make-prim))          ; the card draws alone
(defparameter *card* (make-array 524288 :element-type '(unsigned-byte 16) :initial-element 0))

(declaim (type u32 *fault* *planted* *uploads* *backs* *drawn* *refused* *dice*))
(defparameter *fault* 0)                ; 1 an upload dropped, 2 a read back dropped, 3 a row short, 4 256 pixels off
(defparameter *planted* 0)
(defparameter *uploads* 0)
(defparameter *backs* 0)
(defparameter *drawn* 0)
(defparameter *refused* 0)
(defparameter *dice* 1)

(defun own-dice (n)
  (declare (type u32 n))
  (setq *dice* (logand (+ (* *dice* 1103515245) 12345) #x7FFFFFFF))
  (mod (ash *dice* -12) n))

(defun own-differs (x y w h)
  "do the two copies differ in the rectangle"
  (declare (type u32 x y w h))
  (let ((found nil))
    (dotimes (j h)
      (dotimes (i w)
        (let ((at (+ (* 1024 (mod (+ y j) 512)) (mod (+ x i) 1024))))
          (unless (= (aref (gpu-vram *m*) at) (aref *card* at)) (setq found t)))))
    found))

(defun own-copy (to x y w h from-x)
  (declare (type u8 to) (type u32 x y w h from-x))
  (dotimes (j h)
    (dotimes (i w)
      (let ((at (+ (* 1024 (+ y j)) x i))
            (from (+ (* 1024 (+ y j)) (mod (+ from-x i) 1024))))
        (if (= to 2)
            (setf (aref *card* at) (aref (gpu-vram *m*) from))
            (setf (aref (gpu-vram *m*) at) (aref *card* from)))))))

(defun vram-card-move (to x y w h)
  (declare (type u8 to) (type u32 x y w h))
  (if (= to 2) (setq *uploads* (+ *uploads* 1)) (setq *backs* (+ *backs* 1)))
  ;; the fault goes into the first move where it changes what arrives; a rectangle a row short into each, as a command's own
  ;; pixels can cover the one row that was left
  (let ((here (and (or (= *planted* 0) (= *fault* 3))
                   (cond ((= *fault* 1) (and (= to 2) (own-differs x y w h)))
                         ((= *fault* 2) (and (= to 1) (own-differs x y w h)))
                         ((= *fault* 3) (own-differs x (+ y (- h 1)) w 1))
                         ((= *fault* 4) (own-differs x y w h))
                         (t nil)))))
    (if here
        (progn
          (setq *planted* 1)
          (cond ((= *fault* 3) (own-copy to x y w (- h 1) x))
                ((= *fault* 4) (own-copy to x y w h (mod (+ x 256) 1024)))))
        (own-copy to x y w h x)))
  nil)

(defun vram-card-draw (p command from to)
  (declare (type prim p) (type u32 command) (type s32 from to))
  (cond ((= (own-dice 4) 0) (setq *refused* (+ *refused* 1)) 2)
        (t (let ((mine (gpu-vram p)) (work (gpu-work p)) (pixels (gpu-pixels p)))
             (setf (gpu-vram p) *card*)
             (px-draw-part p command from to)
             (setf (gpu-vram p) mine (gpu-work p) work (gpu-pixels p) pixels)
             (setq *drawn* (+ *drawn* 1))
             1))))

(defun own-wrong ()
  "the pixels of an authoritative copy that are not the reference's, in all that the commands can write: the rows of the
   corner and of VRAM's lower edge, and the columns of the corner and of the right edge (a transfer of 0 rows is all 512)"
  (let ((n 0))
    (declare (type u32 n))
    (dotimes (ty 16)
      (dotimes (tx 32)
        (when (or (< ty 4) (>= ty 15) (< tx 4) (>= tx 28))
        (let ((owner (aref (core:gr-owner *vram-own*) (+ tx (* 32 ty)))))
          (declare (type u8 owner))
          (dotimes (j 32)
            (dotimes (i 32)
              (let* ((at (+ (* 1024 (+ (* 32 ty) j)) (* 32 tx) i))
                     (want (aref (gpu-vram *ref*) at)))
                (unless (and (or (= owner 2) (= (aref (gpu-vram *m*) at) want))
                             (or (= owner 1) (= (aref *card* at) want)))
                  (setq n (+ n 1))))))))))
    n))

(defun own-textured-rect (g)
  "a rectangle from a 4-bit page whose colour table lies in the corner that the primitives draw into"
  (declare (type prim g))
  (gp0-write g (logior #xE1000000 16))
  (gp0-write g (logior #x65000000 (any-below #x1000000)))
  (gp0-write g (any-vertex))
  (let ((uv (any-below 65536))) (gp0-write g (logior uv (ash (ash (any-below 64) 6) 16))))
  (gp0-write g (logior (+ 1 (any-below 30)) (ash (+ 1 (any-below 30)) 16)))
  nil)

(defun own-half-download (g)
  "a download read in two halves with a primitive between them"
  (declare (type prim g))
  (let ((x (any-below 40)) (y (any-below 30)) (sum 0))
    (declare (type u32 x y sum))
    (gp0-write g #xC0000000)
    (gp0-write g (logior x (ash y 16)))
    (gp0-write g (logior 16 (ash 8 16)))
    (dotimes (i 32) (setq sum (wrap 32 (+ (* sum 31) (gpu-read g)))))
    (any-primitive g)
    (dotimes (i 32) (setq sum (wrap 32 (+ (* sum 31) (gpu-read g)))))
    sum))

(defun own-command (g kind)
  "one command -> what the processor read, summed"
  (declare (type prim g) (type u32 kind))
  (setq *any-read* 0)
  (case kind
    (0 (any-environment g))
    ((1 2 3 4) (any-primitive g))
    (5 (any-block g))
    (6 (own-textured-rect g))
    (7 (setq *any-read* (own-half-download g)))
    ;; the picture that the processor hashes, and the one that the card shows
    (8 (let ((x (any-below 200)) (y (any-below 100)))
         (gpu-processor-reads g x y 64 48)
         (dotimes (j 48)
           (dotimes (i 64)
             (setq *any-read* (wrap 32 (+ (* *any-read* 31) (vram-ref g (+ x i) (+ y j)))))))))
    (t (when (> *vram-card* 0) (vram-display 2 (any-below 200) (any-below 100) 64 48))))
  *any-read*)

(defun own-run (commands fault)
  "-> the number of the first command after which a pixel is wrong, or what the processor read or the time taken differs;
   0 when none"
  (declare (type u32 commands fault))
  (setq *fault* fault *planted* 0 *uploads* 0 *backs* 0 *drawn* 0 *refused* 0 *dice* 9 *any-seed* 1234)
  (setq *ref* (make-prim) *m* (make-prim))
  (dotimes (i 524288)
    (let ((v (own-dice 65536)))
      (setf (aref (gpu-vram *ref*) i) v (aref (gpu-vram *m*) i) v (aref *card* i) v)))
  (vram-new)
  (dotimes (n commands)
    (setq *any-own* (if (= (own-dice 3) 0) 1 0))
    (let ((kind (if (< n 2) 0 (own-dice 10))) (seed *any-seed*) (dice *dice*) (read 0))
      (declare (type u32 kind seed dice read))
      (setq *vram-card* 0)
      (setq read (own-command *ref* kind))
      (setq *any-seed* seed *dice* dice *vram-card* 2)
      (unless (and (= (own-command *m* kind) read) (= (own-wrong) 0) (= (gpu-work *m*) (gpu-work *ref*)))
        (return-from own-run (+ n 1)))))
  0)

(defun own-say (what value)
  (host-write-string what) (host-write-udec value))

(defun main ()
  (let ((bad (own-run 80 0)))
    (declare (type u32 bad))
    (own-say "own: 80 commands, the first wrong one " bad)
    (own-say "; parts the card drew " *drawn*) (own-say ", refused " *refused*)
    (own-say "; uploads " *uploads*) (own-say ", read backs " *backs*)
    (host-newline))
  (dotimes (f 4)
    (let ((at (own-run 80 (+ f 1))))
      (declare (type u32 at))
      (own-say "fault " (+ f 1))
      (own-say ": planted " *planted*)
      (own-say ", found at command " at)
      (host-newline)))
  0)
