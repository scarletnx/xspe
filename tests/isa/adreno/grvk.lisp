;;;; grvk.lisp - tests/grv/kernels.lisp's kernels through grv to ir3 (src/isel/grvadreno.lisp), run on the guest Adreno and checked word by word against Lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The same kernels and data layout as gen 9's (tests/isa/i915/grvk.lisp): the data buffer is every binding's
;;;; (UAV 0 to 3 of bindless base 0 all its words), the parameter block at 100h, its offset the constant c[0] and
;;;; its words 0 to 6 c[1] to c[7]. Each kernel's program runs on src/isa/adreno/ir3exec.lisp's work groups of 64
;;;; fibers; kernel 3 (images) is refused by the back end, said. tests/isa/adreno/grvkdev.lisp runs them on a
;;;; device.

(in-package :present)

(defun agk-kernel (kernel)
  "KERNEL's graph lowered -> its instructions, or 0"
  (declare (type u32 kernel))
  (cond ((= kernel 1) (grvk-build1)) ((= kernel 2) (grvk-build2)) ((= kernel 3) (grvk-build3))
        ((= kernel 4) (grvk-build4)) (t (grvk-build5)))
  (isel::grvadreno-compile))

(declaim (type (simple-array (unsigned-byte 32) (64)) *agk-consts*))
(defvar *agk-consts* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))

(defun agk-consts (n d-div in out out2 last)
  "the parameter block's words, as constants: c[0] its offset, c[1 + k] its word k (the key, word 7, is loaded)"
  (dotimes (k 64) (setf (aref *agk-consts* k) 0))
  (setf (aref *agk-consts* 0) +grvk-block+
        (aref *agk-consts* 1) n (aref *agk-consts* 2) in (aref *agk-consts* 3) out (aref *agk-consts* 4) d-div
        (aref *agk-consts* 5) last (aref *agk-consts* 6) out2)
  nil)

(defun agk-step (kernel n d-div in out out2)
  "KERNEL over N lanes on the guest Adreno -> 1 when every word is Lisp's and the words after them untouched"
  (let* ((last 1000) (key #x00C0FFEE) (bad 0) (ninstr (agk-kernel kernel))
         (mem (make-array #x4000 :initial-element 0)) (bases (vector 0 0 0 0)))
    (when (= ninstr 0)
      (format t "grv: kernel ~D was not lowered, why ~D~@[ (kind ~A)~]~%" kernel isel::*grvadreno-why*
              (and (= isel::*grvadreno-why* 1)
                   (car (nth (max 0 (- isel::*grvadreno-why-kind* 1)) (isel::grv-kind-list)))))
      (return-from agk-step 0))
    (format t "grv: kernel ~D: ~D instructions, ~D registers, branch stack ~D~%" kernel ninstr isel::*ad-footprint*
            isel::*ad-stack*)
    (dotimes (i (if (>= kernel 4) (max n (+ last 1)) (+ last 1))) (setf (aref mem (+ (ash in -2) i)) (grvk-src i)))
    (let ((blk (list n in out d-div last out2 0 key)))
      (loop for v in blk for k from 0 do (setf (aref mem (+ (ash +grvk-block+ -2) k)) v)))
    (agk-consts n d-div in out out2 last)
    (when (= kernel 5) (setf (aref mem (ash d-div -2)) 0))
    (let ((code (make-array ninstr)))
      (dotimes (i ninstr) (setf (aref code i) (aref isel::*ad-code* i)))
      (dolist (d (isa.adreno::ir3-check-delays code ninstr))
        (format t "grv: word ~D reads word ~D's result ~D slots after it, not 6~%" (first d) (second d) (third d))
        (incf bad))
      (when (= (isa.adreno::ir3-exec code ninstr (ceiling n 64) 64 *agk-consts* mem bases) 0)
        (return-from agk-step 0)))
    (dotimes (w (+ n 16))
      (let ((got (aref mem (+ (ash out -2) w))) (got2 (aref mem (+ (ash out2 -2) w)))
            (want (if (< w n) (grvk-want kernel w d-div last key) 0))
            (want2 (if (< w n) (cond ((= kernel 2) (grvk-want 3 w d-div last key))
                                     ((= kernel 5) (grvk-want 6 w d-div last key))
                                     (t 0))
                       0)))
        (unless (and (= got want) (= got2 want2))
          (when (< bad 8) (format t "grv: lane ~D ~8,'0X ~8,'0X, Lisp's ~8,'0X ~8,'0X~%" w got got2 want want2))
          (incf bad))))
    (when (= kernel 5)
      (let ((c (aref mem (ash d-div -2))) (want (wrap 32 (floor (* n (+ n 1)) 2))))
        (unless (= c want) (format t "grv: the shared word ~8,'0X, Lisp's ~8,'0X~%" c want) (incf bad))))
    (format t "grv: kernel ~D over ~D lanes: ~D words unlike Lisp's~%" kernel n bad)
    (if (= bad 0) 1 0)))

(agk-step 1 37 5 #x1000 #x4000 #x8000)
(agk-step 1 200 7 #x1000 #x4000 #x8000)
(agk-step 2 37 3 #x1000 #x4000 #x8000)
(agk-step 2 150 4 #x1000 #x4000 #x8000)
(agk-step 3 (* 23 9) 23 #x1000 #x4000 #x8000)
(agk-step 4 37 1 #x1000 #x4000 #x8000)
(agk-step 5 37 #xC000 #x1000 #x4000 #x8000)
(agk-step 5 130 #xC000 #x1000 #x4000 #x8000)
