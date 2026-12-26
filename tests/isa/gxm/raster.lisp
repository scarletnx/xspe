;;;; raster.lisp - the rasterizer's instructions (src/isa/gxm/raster.lisp) against the same written by hand (before.lisp) on
;;;; random triangles and states (gxm_raster): the surface and the words around it, and the count of pixels.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.gxm)

(defconstant +j-surface+ #x10000)
(defconstant +j-fgxp+ #x21000)
(defconstant +j-words+ 512)

(declaim (type u64 *j-seed*))
(defparameter *j-seed* #x2545F4914F6CDD1D)
(defun j-bits ()
  (let ((x *j-seed*))
    (declare (type u64 x))
    (setq x (logxor x (wrap 64 (ash x 13))))
    (setq x (logxor x (ash x -7)))
    (setq x (logxor x (wrap 64 (ash x 17))))
    (setq *j-seed* x)
    (wrap 32 (ash x -20))))
(defun j-below (n) (declare (type u32 n)) (wrap 32 (mod (j-bits) n)))

(declaim (type (simple-array u32 (512)) *j-before* *j-hand*))
(defvar *j-before* (make-array 512 :element-type 'u32 :initial-element 0))
(defvar *j-hand* (make-array 512 :element-type 'u32 :initial-element 0))

(declaim (type u32 *j-pixels* *j-drew*))
(defvar *j-pixels* 0)
(defvar *j-drew* 0)

(defmacro j-code (k)
  "the Kth colour format, round"
  (let ((codes (loop for f in *texfmts*
                     when (and (<= #x15400 (tf-code f) #x154FF) (ref-pack-fields (tf-code f))) collect (tf-code f))))
    `(case (mod ,k ,(length codes)) ,@(loop for c in codes for i from 0 collect `(,i ,c)) (otherwise ,(first codes)))))

(defun j-coordinate ()
  "a corner's coordinate: about the surface, often on a pixel's centre or corner"
  (let ((v (- (float (j-below 24) 1.0) 4.0)))
    (declare (type single-float v))
    (f32-bits (case (j-below 4) (0 v) (1 (+ v 0.5)) (2 (+ v (/ (float (j-below 16) 1.0) 16.0)))
                (t (+ v (/ (float (j-below 1000) 1.0) 997.0)))))))

(defun j-unit () "0 to 1, and past it" (f32-bits (- (/ (float (j-below 1400) 1.0) 1000.0) 0.2)))

(defun j-state (g k)
  "state K: the corners and their colours, the raster, scissor, blend and mask"
  (declare (type sgx g) (type u32 k))
  (let ((vo *ref-vout*) (gfx (sgx-gfx g)))
    (dotimes (v 3)
      (let ((at (* +ref-vwords+ v)))
        (declare (type u32 at))
        (setf (aref vo at) (j-coordinate) (aref vo (+ at 1)) (j-coordinate)
              (aref vo (+ at 2)) (if (< (j-below 3) 2) #x3F800000 (j-unit)))
        (dotimes (c 4) (setf (aref vo (+ at 3 c)) (j-unit)))))
    (when (= (j-below 16) 0)   ; no area
      (setf (aref vo +ref-vwords+) (aref vo 0) (aref vo (+ +ref-vwords+ 1)) (aref vo 1)))
    (setf (gs raster cull-mode) (j-below 3) (gs raster front-face) (j-below 2)
          (gs scissor 0 x) (j-below 5) (gs scissor 0 y) (j-below 5)
          (gs scissor 0 width) (+ 6 (j-below 20)) (gs scissor 0 height) (+ 6 (j-below 20))
          (gs blend 0 enable) (if (< (j-below 4) 3) 1 0)
          (gs blend 0 color-op) (j-below 6) (gs blend 0 alpha-op) (j-below 6)
          (gs blend 0 src-color) (j-below 12) (gs blend 0 dst-color) (j-below 12)
          (gs blend 0 src-alpha) (j-below 12) (gs blend 0 dst-alpha) (j-below 12))
    (setf (sgx-blend-info g) (if (< (j-below 3) 2) 15 (j-below 16))
          (sgx-color-data g) +j-surface+ (sgx-color-stride g) 16
          (sgx-color-width g) (+ 8 (j-below 9)) (sgx-color-height g) (+ 8 (j-below 9))))
  nil)

(defun j-put (words) (loop for w in words for i from 0 do (isa.usse:sgx-dev-write32 (+ +j-fgxp+ (* 4 i)) w)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun j-move ()
    (multiple-value-bind (cost plan) (isel::usse-cover 'a '(a) :f32)
      (declare (ignore cost))
      (isel::usse-plan-words plan (list (cons 'a (list isa.usse:+b-pa+ 0))) (list isa.usse:+b-pa+ 0)))))

(j-put (isa.usse:gxp-image (j-move) :fragment 1 :inputs (list (list (logior #xA000 #x100000 (ash 3 22) #xF) (ash 3 4)))))
(setf (aref *ref-loc-at* 1) 0 (aref *ref-loc-n* 1) 4)

(defun j-run (g p states stop)
  "STATES random states, the hand's text against the instructions -> states that differ, of them up to the first when STOP
   is 1; *J-PIXELS* and *J-DREW* count what the hand's text drew"
  (declare (type sgx g) (type isa.usse:gxp p) (type u32 states stop))
  (let ((bad 0))
    (declare (type u32 bad))
    (setq *j-seed* #x2545F4914F6CDD1D *j-pixels* 0 *j-drew* 0)
    (dotimes (k states bad)
      (let* ((code (j-code k)) (bytes (ldb (byte 4 32) (ref-pack code 0 0 0 0))) (v1 +ref-vwords+) (v2 (* 2 +ref-vwords+)))
        (declare (type u32 code bytes))
        (j-state g k)
        (dotimes (i +j-words+) (setf (aref *j-before* i) (j-bits)))
        (dotimes (i +j-words+) (isa.usse:sgx-dev-write32 (+ +j-surface+ (* 4 i)) (aref *j-before* i)))
        (setq *ref-pixels* 0)
        (old-ref-triangle g p 0 v1 v2 code bytes)
        (let ((hand *ref-pixels*))
          (dotimes (i +j-words+) (setf (aref *j-hand* i) (isa.usse:sgx-dev-read32 (+ +j-surface+ (* 4 i)))))
          (dotimes (i +j-words+) (isa.usse:sgx-dev-write32 (+ +j-surface+ (* 4 i)) (aref *j-before* i)))
          (setq *ref-pixels* 0)
          (ref-state g bytes)
          (ref-triangle g p 0 v1 v2 code)
          (let ((differ (if (= hand *ref-pixels*) 0 1)))
            (declare (type u32 differ))
            (dotimes (i +j-words+)
              (unless (= (aref *j-hand* i) (isa.usse:sgx-dev-read32 (+ +j-surface+ (* 4 i))))
                (setq differ (+ differ 1))))
            (unless (= differ 0)
              (setq bad (+ bad 1))
              (when (= stop 1)
                (return-from j-run bad))
              (when (< bad 5)
                (format t "state ~D format ~X: ~D differ, ~D and ~D pixels~%" k code differ hand *ref-pixels*)))
            (setq *j-pixels* (+ *j-pixels* hand))
            (unless (= hand 0) (setq *j-drew* (+ *j-drew* 1)))))))))

(defun j-found (g p fault target)
  "1 when the states see FAULT at the instruction TARGET"
  (declare (type sgx g) (type isa.usse:gxp p) (type u32 fault) (type u64 target))
  (setq *j-fault* fault *j-target* target)
  (let ((n (j-run g p j-states 1)))
    (declare (type u32 n))
    (setq *j-fault* 0)
    (if (= n 0) 0 1)))

(defmacro j-targets ()
  "every instruction there is, as its executor and word: the format's ones once a format"
  (let ((codes (loop for f in *texfmts*
                     when (and (<= #x15400 (tf-code f) #x154FF) (ref-pack-fields (tf-code f))) collect (tf-code f))))
    (flet ((id (kind stage code) (logior (ash kind 48) (ash stage 32) code)))
      `(list ,(id 0 0 0) ,(id 0 1 0) ,(id 1 0 0) ,(id 2 0 0)
             ,@(loop for stage in '(1 3 4) append (loop for c in codes collect (id 2 stage c)))
             ,(id 2 5 0) ,(id 2 8 0) ,(id 2 9 0) ,(id 2 10 0) ,(id 2 11 0)))))

(let ((g (make-sgx)) (p (isa.usse:gxp-parse +j-fgxp+)))
  (ref-inputs p)
  (let ((bad (j-run g p j-states 0)))
    (declare (type u32 bad))
    (format t "gxm raster: ~D states, ~D drew, ~D pixels, ~D states differ~%" j-states *j-drew* *j-pixels* bad))
  ;; faults: 1 the instruction left out, 2 one value it writes bent
  (dolist (fault '(1 2))
    (let ((n 0) (found 0))
      (declare (type u32 n found))
      (dolist (target (j-targets))
        (setq n (+ n 1))
        (if (= (j-found g p fault target) 1)
            (setq found (+ found 1))
            (format t "not found: fault ~D of executor ~D stage ~D format ~X~%" fault (ldb (byte 8 48) target)
                    (ldb (byte 8 32) target) (ldb (byte 32 0) target))))
      (format t "gxm raster: ~A: ~D of ~D found~%" (if (= fault 1) "left out" "value bent") found n)))
  ;; the surface's place after the instruction that makes it: 3 256 bytes off, 4 half the memory off, 5 the right place of
  ;; another memory
  (let ((found 0))
    (declare (type u32 found))
    (dolist (fault '(3 4 5))
      (setq found (+ found (j-found g p fault (logior (ash 2 48) 0)))))
    (format t "gxm raster: wrong places: ~D of 3 found~%" found)))
