;; The size of the RSX's points: the register's (NV4097_SET_POINT_SIZE), or output 6 of the vertex program when bit 5 of
;; NV4097_SET_VERTEX_ATTRIB_OUTPUT_MASK is set and the program writes it. One point at (16, 16) of a 32 x 32 surface, of
;; the register's 8 or the program's 4: each line counts the texels that have the point's colour, and those of them that
;; lie in the square of that size. With the vulkan resolute (tests/present/gpu.cmake), so the pixels are the device's.
;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.ps3.present)

(defconstant +io+ #x10000000)           ; IO offset 0
(defconstant +control+ #x0FFFF000)
(defconstant +side+ 32)

(defmacro define-words (name form)
  (let ((words (eval form)))
    `(progn
       (declaim (type (simple-array (unsigned-byte 32) (,(length words))) ,name))
       (defparameter ,name (make-array ,(length words) :element-type '(unsigned-byte 32)
                                                       :initial-contents ',words)))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun point-vp-words ()
    "from slot 0 on: o[0] = v[0], o[1] = v[3]; from slot 2 on the same after o[6] = c[0]"
    (flet ((mov (dst isrc end)
             (isa.rsx::vp-assemble :vec 'isa.rsx::vmov :vres t :dst dst :isrc isrc :src0 (isa.rsx::vp-src-bits :input 0)
                                   :end end)))
      (loop for i in (list (mov 0 0 nil) (mov 1 3 t)
                           (isa.rsx::vp-assemble :vec 'isa.rsx::vmov :vres t :dst 6 :csrc 0
                                                 :src0 (isa.rsx::vp-src-bits :const 0))
                           (mov 0 0 nil) (mov 1 3 t))
            append (loop for k below 4 collect (ldb (byte 32 (* 32 (- 3 k))) i)))))

  (defun point (start mask)
    "the surface black, the point by the program at slot START with the output mask MASK, and a flip"
    `((NV4097_CLEAR_SURFACE #xF0)
      (NV4097_SET_TRANSFORM_PROGRAM_START ,start) (NV4097_SET_VERTEX_ATTRIB_OUTPUT_MASK ,mask)
      (NV4097_SET_BEGIN_END 1) (NV4097_DRAW_ARRAYS 0) (NV4097_SET_BEGIN_END 0)
      (GCM_FLIP_COMMAND 0)))

  (defparameter *point-source*
    `((NV4097_SET_CONTEXT_DMA_COLOR_A #xFEED0000)
      (NV4097_SET_SURFACE_COLOR_TARGET 1)
      (NV4097_SET_SURFACE_CLIP_HORIZONTAL ,(ash 32 16) ,(ash 32 16) #x108 128 0)
      (NV4097_SET_VIEWPORT_HORIZONTAL ,(ash 32 16) ,(ash 32 16))
      (NV4097_SET_VIEWPORT_OFFSET 16.0 16.0 0.5 0.0 16.0 16.0 0.5 0.0)
      (NV4097_SET_SCISSOR_HORIZONTAL ,(ash 32 16) ,(ash 32 16))
      (NV4097_SET_CLEAR_RECT_HORIZONTAL ,(ash 32 16) ,(ash 32 16))
      (NV4097_SET_COLOR_CLEAR_VALUE #xFF000000)
      (NV4097_SET_TRANSFORM_PROGRAM_LOAD 0)
      (NV4097_SET_TRANSFORM_PROGRAM ,@(subseq (point-vp-words) 0 8))
      (NV4097_SET_TRANSFORM_PROGRAM ,@(subseq (point-vp-words) 8 20))
      (NV4097_SET_TRANSFORM_CONSTANT_LOAD 0) (NV4097_SET_TRANSFORM_CONSTANT 4.0 0.0 0.0 0.0)
      (NV4097_SET_SHADER_PROGRAM #x20001)
      (NV4097_SET_SHADER_CONTROL #x40)
      (NV4097_SET_VERTEX_DATA_ARRAY_OFFSET #x80100000 0 0 #x80100100)
      (NV4097_SET_VERTEX_DATA_ARRAY_FORMAT #x1042 0 0 #x0444)
      (NV4097_SET_POINT_SIZE 8.0)
      ,@(point 0 3)
      step-1
      ,@(point 0 #x23)
      step-2
      ,@(point 2 #x23)
      step-3
      ,@(point 2 3)
      step-4
      (:jump step-4))))

(define-words *stream* (rsx-assemble #x1000 *point-source*))
(define-words *fragment-program*
  (isa.rsx::fp-memory-words
   (list (isa.rsx::fp-assemble 'isa.rsx::mov :dst 0 :attr 1 :src0 (isa.rsx::fp-src-bits :input 0) :end t))))
(define-words *point-steps* (let ((labels (rsx-assemble-labels #x1000 *point-source*)))
                              (loop for k from 1 to 4
                                    collect (cdr (assoc (format nil "STEP-~D" k) labels
                                                        :key #'symbol-name :test #'string=)))))

(declaim (type rsx *rsx*))
(defvar *rsx* (make-rsx))

(defmacro put-words (ea words)
  `(dotimes (i (length ,words)) (mem-write 32 (+ ,ea (* 4 i)) (aref ,words i))))

(defun point-step (k label side)
  "run to the end of step K (1 the first): how many texels have the colour, and how many of them in the middle's SIDE"
  (declare (type (unsigned-byte 32) k side))
  (let ((r *rsx*) (all 0) (in 0) (from (- 16 (floor side 2))))
    (declare (type (unsigned-byte 32) all in from))
    (mem-write 32 +control+ (aref *point-steps* (- k 1)))
    (rsx-run r 1000)
    (unless (= (rsx-status r) +rsx-idle+)
      (host-write-string "status ") (host-write-udec (rsx-status r)) (host-newline))
    (dotimes (y +side+)
      (dotimes (x +side+)
        (when (= (host-vkp-pixel x y) #xAABBCCFF)
          (setq all (+ all 1))
          (when (and (>= x from) (< x (+ from side)) (>= y from) (< y (+ from side))) (setq in (+ in 1))))))
    (host-write-string label) (host-write-string ": ") (host-write-udec all) (host-write-string " texels, ")
    (host-write-udec in) (host-write-string " of ") (host-write-udec (* side side)) (host-newline))
  nil)

(define-entry main "main" ()
  (let ((r *rsx*))
    (setf (rsx-io-base r) +io+ (rsx-io-size r) #x1000000 (rsx-control r) +control+ (rsx-label-base r) #x0FF00000
          (aref (rsx-display-width r) 0) +side+ (aref (rsx-display-height r) 0) +side+
          (aref (rsx-display-pitch r) 0) (* 4 +side+) (rsx-display-count r) 1)
    (dotimes (i 4)
      (mem-write 32 (+ +io+ #x100000 (* 4 i)) (if (= i 3) #x3F800000 0))   ; the middle
      (mem-write 32 (+ +io+ #x100100 (* 4 i)) #xAABBCCFF))                 ; the colour, R G B A
    (put-words #xC0020000 *fragment-program*)
    (put-words (+ +io+ #x1000) *stream*)
    (mem-write 32 (+ +control+ 4) #x1000)
    (when (/= (present-open +side+ +side+ 2) 0)
      (host-write-string "SKIP: no Vulkan device") (host-newline)
      (return-from main nil))
    (point-step 1 "no size in the mask, none written" 8)
    (point-step 2 "a size in the mask, none written" 8)
    (point-step 3 "a size in the mask, 4 written" 4)
    (point-step 4 "no size in the mask, 4 written" 8)
    (host-vkp-dump "present.ppm")
    (present-close)))
