;;;; rsxzpass.lisp - shared RSX ZPASS occlusion query scene for software and Vulkan tests (#5256).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; 32 x 32 target:
;;;;   - occluder: 16 x 16 red box at [8, 24) x [8, 24), z = 0.0 (depth 0.5)
;;;;   - front:     8 x 8 box at [12, 20) x [12, 20), z = -0.5 (depth 0.25 < 0.5) -> 64 samples
;;;;   - behind:    8 x 8 box at [12, 20) x [12, 20), z = +0.5 (depth 0.75 > 0.5) ->  0 samples
;;;;   - half:      8 x 8 box at [20, 28) x [12, 20), z = +0.5 (half behind, half clear) -> 32 samples
;;;; Batches 5 reports (front, behind, half, cumulative half+front=96, clear-only=0), copies them via
;;;; NV0039 to main memory, then exercises NV4097_SET_RENDER_ENABLE conditional rendering on real
;;;; behind (0 -> blue quad skipped) and front (64 -> green quad drawn) reports.

(defpackage :rsxzpass
  (:use :cl :core :isa.rsx)
  (:export #:+w+ #:+h+ #:+io+ #:+control+ #:+labels+ #:+report-local+ #:+report-copy+
           #:zpass-run #:zpass-stops #:zpass-fill #:zpass-drain #:zpass-report-time #:zpass-report-val #:zpass-report-pad))

(in-package :rsxzpass)

(defconstant +w+ 32)
(defconstant +h+ 32)
(defconstant +io+ #x10000000)
(defconstant +control+ #x0FFFF000)
(defconstant +labels+ #x0FF00000)
(defconstant +report-local+ (+ +labels+ #x1400))
(defconstant +report-copy+ (+ +io+ #x50000))

(defmacro define-words (name form)
  (let ((words (eval form)))
    `(progn
       (declaim (type (simple-array (unsigned-byte 32) (,(length words))) ,name))
       (defparameter ,name (make-array ,(length words) :element-type '(unsigned-byte 32)
                                                       :initial-contents ',words)))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun vp-words ()
    (loop for i in (list (isa.rsx::vp-assemble :vec 'isa.rsx::vmov :vres t :dst 0 :isrc 0
                                               :src0 (isa.rsx::vp-src-bits :input 0))
                         (isa.rsx::vp-assemble :vec 'isa.rsx::vmov :vres t :dst 1 :isrc 3
                                               :src0 (isa.rsx::vp-src-bits :input 0) :end t))
          append (loop for k below 4 collect (ldb (byte 32 (* 32 (- 3 k))) i))))

  (defun fp-words ()
    (isa.rsx::fp-memory-words (list (isa.rsx::fp-assemble 'isa.rsx::mov :dst 0 :attr 1
                                                          :src0 (isa.rsx::fp-src-bits :input 0) :end t))))

  (defun quad-verts (x0 y0 x1 y1 z)
    (mapcar #'f32-bits
            (list x0 y0 z 1.0  x1 y0 z 1.0  x1 y1 z 1.0
                  x0 y0 z 1.0  x1 y1 z 1.0  x0 y1 z 1.0)))

  (defun draw-tri (first count)
    `((NV4097_SET_BEGIN_END 5)
      (NV4097_DRAW_ARRAYS ,(logior first (ash (- count 1) 24)))
      (NV4097_SET_BEGIN_END 0)))

  (defparameter *scene-src*
    `(;; 32 x 32 A8R8G8B8 colour at local 0, Z24S8 depth at local #x10000 (pitch 128)
      (NV4097_SET_CONTEXT_DMA_COLOR_A #xFEED0000 #xFEED0000)
      (NV4097_SET_SURFACE_CLIP_HORIZONTAL ,(ash +w+ 16) ,(ash +h+ 16) #x148 ,(* 4 +w+) 0 #x10000)
      (NV4097_SET_SURFACE_PITCH_Z ,(* 4 +w+))
      (NV4097_SET_SURFACE_COLOR_TARGET 1)
      (NV4097_SET_VIEWPORT_HORIZONTAL ,(ash +w+ 16) ,(ash +h+ 16))
      (NV4097_SET_VIEWPORT_OFFSET 16.0 16.0 0.5 0.0 16.0 16.0 0.5 0.0)
      (NV4097_SET_SCISSOR_HORIZONTAL ,(ash +w+ 16) ,(ash +h+ 16))
      (NV4097_SET_COLOR_CLEAR_VALUE #xFF204080)
      (NV4097_SET_ZSTENCIL_CLEAR_VALUE #xFFFFFF00)
      (NV4097_SET_CLEAR_RECT_HORIZONTAL ,(ash +w+ 16) ,(ash +h+ 16))
      (NV4097_CLEAR_SURFACE #xF3)
      ;; programs and vertex streams (0: float4 pos, 3: ubyte4 colour)
      (NV4097_SET_TRANSFORM_PROGRAM_LOAD 0)
      (NV4097_SET_TRANSFORM_PROGRAM ,@(vp-words))
      (NV4097_SET_TRANSFORM_PROGRAM_START 0)
      (NV4097_SET_VERTEX_ATTRIB_OUTPUT_MASK 3)
      (NV4097_SET_SHADER_CONTROL #x40)
      (NV4097_SET_SHADER_PROGRAM #x20001)
      (NV4097_SET_VERTEX_DATA_ARRAY_OFFSET #x80100000 0 0 #x80101000)
      (NV4097_SET_VERTEX_DATA_ARRAY_FORMAT #x1042 0 0 #x0444)
      (NV4097_SET_CONTEXT_DMA_REPORT #x66626660)
      ;; 1. Draw occluder (verts 0..5): 16x16 red box at z=0.0 (depth 0.5), depth test+write on, ZPASS off
      (NV4097_SET_COLOR_MASK #x01010101)
      (NV4097_SET_DEPTH_TEST_ENABLE 1)
      (NV4097_SET_DEPTH_MASK 1)
      (NV4097_SET_DEPTH_FUNC #x201)
      (NV4097_SET_ZPASS_PIXEL_COUNT_ENABLE 0)
      ,@(draw-tri 0 6)
      ;; 2. Batched occlusion queries with colour/depth writes disabled (bounding-box style)
      (NV4097_SET_COLOR_MASK 0)
      (NV4097_SET_DEPTH_MASK 0)
      ;; Report +0x00: front box (verts 6..11, 8x8 at z=-0.5 -> depth 0.25 < 0.5) => 64
      (NV4097_CLEAR_REPORT_VALUE 1)
      (NV4097_SET_ZPASS_PIXEL_COUNT_ENABLE 1)
      ,@(draw-tri 6 6)
      (NV4097_SET_ZPASS_PIXEL_COUNT_ENABLE 0)
      (NV4097_GET_REPORT ,(logior (ash 1 24) #x00))
      ;; Report +0x10: behind box (verts 12..17, 8x8 at z=+0.5 -> depth 0.75 > 0.5) => 0
      (NV4097_CLEAR_REPORT_VALUE 1)
      (NV4097_SET_ZPASS_PIXEL_COUNT_ENABLE 1)
      ,@(draw-tri 12 6)
      (NV4097_SET_ZPASS_PIXEL_COUNT_ENABLE 0)
      (NV4097_GET_REPORT ,(logior (ash 1 24) #x10))
      ;; Report +0x20: half-occluded box (verts 18..23, 8x8 half behind occluder) => 32
      (NV4097_CLEAR_REPORT_VALUE 1)
      (NV4097_SET_ZPASS_PIXEL_COUNT_ENABLE 1)
      ,@(draw-tri 18 6)
      (NV4097_SET_ZPASS_PIXEL_COUNT_ENABLE 0)
      (NV4097_GET_REPORT ,(logior (ash 1 24) #x20))
      ;; Report +0x30: cumulative (NO clear before drawing front box again) => 32 + 64 = 96
      (NV4097_SET_ZPASS_PIXEL_COUNT_ENABLE 1)
      ,@(draw-tri 6 6)
      (NV4097_SET_ZPASS_PIXEL_COUNT_ENABLE 0)
      (NV4097_GET_REPORT ,(logior (ash 1 24) #x30))
      ;; Report +0x40: clear with no draw => 0
      (NV4097_CLEAR_REPORT_VALUE 1)
      (NV4097_GET_REPORT ,(logior (ash 1 24) #x40))
      ;; 3. Copy all 5 reports (80 bytes) via NV0039 from local report area to main memory (#x50000)
      (NV0039_SET_CONTEXT_DMA_BUFFER_IN #x66626660)
      (NV0039_SET_CONTEXT_DMA_BUFFER_OUT #xFEED0001)
      (NV0039_OFFSET_IN 0)
      (NV0039_OFFSET_OUT #x50000)
      (NV0039_PITCH_IN 80)
      (NV0039_PITCH_OUT 80)
      (NV0039_LINE_LENGTH_IN 80)
      (NV0039_LINE_COUNT 1)
      (NV0039_FORMAT #x0101)
      (NV0039_BUFFER_NOTIFY 0)
      ;; 4. Conditional rendering (SET_RENDER_ENABLE mode 2) directly on freshly queued reports:
      ;; Report +0x50: behind box => 0 -> conditional blue quad (verts 24..29 at [0,8)x[0,8)) MUST be skipped
      (NV4097_CLEAR_REPORT_VALUE 1)
      (NV4097_SET_ZPASS_PIXEL_COUNT_ENABLE 1)
      ,@(draw-tri 12 6)
      (NV4097_SET_ZPASS_PIXEL_COUNT_ENABLE 0)
      (NV4097_GET_REPORT ,(logior (ash 1 24) #x50))
      (NV4097_SET_COLOR_MASK #x01010101)
      (NV4097_SET_RENDER_ENABLE ,(logior (ash 2 24) #x50))
      ,@(draw-tri 24 6)
      ;; Report +0x60: front box => 64 -> conditional green quad (verts 30..35 at [24,32)x[24,32)) MUST draw
      (NV4097_SET_RENDER_ENABLE ,(ash 1 24))
      (NV4097_SET_COLOR_MASK 0)
      (NV4097_CLEAR_REPORT_VALUE 1)
      (NV4097_SET_ZPASS_PIXEL_COUNT_ENABLE 1)
      ,@(draw-tri 6 6)
      (NV4097_SET_ZPASS_PIXEL_COUNT_ENABLE 0)
      (NV4097_GET_REPORT ,(logior (ash 1 24) #x60))
      (NV4097_SET_COLOR_MASK #x01010101)
      (NV4097_SET_RENDER_ENABLE ,(logior (ash 2 24) #x60))
      ,@(draw-tri 30 6)
      (NV4097_SET_RENDER_ENABLE ,(ash 1 24))
      (GCM_FLIP_COMMAND 0)
      done
      (:jump done))))

(define-words *frame* (rsx-assemble #x1000 *scene-src*))
;; A fresh occluder and front box ending at the first GET_REPORT, with no copy, flip or predicate.
(define-words *front-burst*
  (rsx-assemble #x4000 (subseq *scene-src* 0 (1+ (position 'NV4097_GET_REPORT *scene-src* :key #'car)))))
(define-words *fp* (fp-words))
(define-words *positions*
  (append
   ;; 0..5: occluder [8,24) x [8,24), z = 0.0 (depth 0.5)
   (quad-verts -0.5 -0.5 0.5 0.5 0.0)
   ;; 6..11: front box [12,20) x [12,20), z = -0.5 (depth 0.25)
   (quad-verts -0.25 -0.25 0.25 0.25 -0.5)
   ;; 12..17: behind box [12,20) x [12,20), z = +0.5 (depth 0.75)
   (quad-verts -0.25 -0.25 0.25 0.25 0.5)
   ;; 18..23: half-occluded box [20,28) x [12,20), z = +0.5 (depth 0.75)
   (quad-verts 0.25 -0.25 0.75 0.25 0.5)
   ;; 24..29: conditional-skipped blue box [0,8) x [0,8), z = -0.5
   (quad-verts -1.0 -1.0 -0.5 -0.5 -0.5)
   ;; 30..35: conditional-drawn green box [24,32) x [24,32), z = -0.5
   (quad-verts 0.5 0.5 1.0 1.0 -0.5)))

(define-words *colours*
  (append
   (make-list 6 :initial-element #xFF0000FF)   ; occluder red
   (make-list 6 :initial-element #xFFFFFFFF)   ; front white (colour mask 0)
   (make-list 6 :initial-element #xFFFFFFFF)   ; behind white (colour mask 0)
   (make-list 6 :initial-element #xFFFFFFFF)   ; half white (colour mask 0)
   (make-list 6 :initial-element #x0000FFFF)   ; conditional skipped blue
   (make-list 6 :initial-element #x00FF00FF))) ; conditional drawn green

(defmacro scene-end () (cdr (assoc 'done (rsx-assemble-labels #x1000 *scene-src*))))

(declaim (type rsx *rsx*))
(defvar *rsx* (make-rsx))

(defun zpass-report-time (base idx)
  (declare (type u32 base idx))
  (mem-read 64 (wrap 32 (+ base (* 16 idx)))))

(defun zpass-report-val (base idx)
  (declare (type u32 base idx))
  (mem-read 32 (wrap 32 (+ base (* 16 idx) 8))))

(defun zpass-report-pad (base idx)
  (declare (type u32 base idx))
  (mem-read 32 (wrap 32 (+ base (* 16 idx) 12))))

(defun zpass-run ()
  "reset and execute the RSX ZPASS occlusion query scene -> RSX-DRAWS count"
  (let ((r *rsx*))
    (rsx-reset r)
    (setf (rsx-io-base r) +io+ (rsx-io-size r) #x1000000
          (rsx-control r) +control+ (rsx-label-base r) +labels+
          (aref (rsx-display-width r) 0) +w+ (aref (rsx-display-height r) 0) +h+
          (aref (rsx-display-pitch r) 0) (* 4 +w+) (rsx-display-count r) 1)
    ;; poison report and copy regions so stale bytes cannot pass accidentally
    (dotimes (i 28)
      (mem-write 32 (wrap 32 (+ +report-local+ (* 4 i))) #xAAAAAAAA))
    (dotimes (i 20)
      (mem-write 32 (wrap 32 (+ +report-copy+ (* 4 i))) #xBBBBBBBB))
    (dotimes (i (length *positions*))
      (mem-write 32 (wrap 32 (+ +io+ #x100000 (* 4 i))) (aref *positions* i)))
    (dotimes (i (length *colours*))
      (mem-write 32 (wrap 32 (+ +io+ #x101000 (* 4 i))) (aref *colours* i)))
    (dotimes (i (length *fp*))
      (mem-write 32 (wrap 32 (+ #xC0020000 (* 4 i))) (aref *fp* i)))
    (dotimes (i (length *frame*))
      (mem-write 32 (wrap 32 (+ +io+ #x1000 (* 4 i))) (aref *frame* i)))
    (mem-write 32 (+ +control+ 4) #x1000)
    (mem-write 32 +control+ (scene-end))
    (rsx-run r 2000)
    (rsx-draws r)))

(defun zpass-direct-p (status)
  "Read the report directly, without a GCM call or a second FIFO drain."
  (declare (type u8 status))
  (and (= (rsx-status *rsx*) status)
       (= *rsx-zpass-n* 0)
       (= (zpass-report-val +report-local+ 0) 64)
       (= (zpass-report-pad +report-local+ 0) 0)
       (> (zpass-report-time +report-local+ 0) 0)
       (< (zpass-report-time +report-local+ 0) (rsx-commands *rsx*))))

(defun zpass-stops ()
  "Exercise the real presenter on a fresh query, then re-report its count at three more FIFO boundaries."
  (let ((r *rsx*) (ok 0))
    (declare (type u32 ok))
    (dotimes (i (length *front-burst*))
      (mem-write 32 (wrap 32 (+ +io+ #x4000 (* 4 i))) (aref *front-burst* i)))
    (dotimes (i 4)
      (mem-write 64 +report-local+ 0)
      (mem-write 64 (+ +report-local+ 8) #xAAAAAAAAAAAAAAAA)
      (mem-write 32 (+ +labels+ #x40) 0)
      (let ((at #x4000) (budget 2000) (status +rsx-idle+))
        (declare (type u32 at budget) (type u8 status))
        (cond ((= i 0) (setq at (+ at (* 4 (length *front-burst*)))))
              ((= i 1)
               (setq at (rsx-emit-method1 r at #x1800 #x01000000)
                     at (rsx-emit-jump r at at) status +rsx-spin+))
              ((= i 2)
               (setq at (rsx-emit-method1 r at #x0060 #x66606660)
                     at (rsx-emit-method1 r at #x0064 #x40)
                     at (rsx-emit-method1 r at #x1800 #x01000000)
                     at (rsx-emit-method1 r at #x0068 1) status +rsx-blocked+))
              (t
               ;; Stop on budget immediately after TEXTURE_READ_SEMAPHORE_RELEASE: the label may wait for the card,
               ;; but it is never there before the report. The next run, dry after its NOP, tells both.
               (setq at (rsx-emit-method1 r at #x01A4 #x66606660)
                     at (rsx-emit-method1 r at #x1D6C #x40)
                     at (rsx-emit-method1 r at #x1800 #x01000000)
                     at (rsx-emit-method1 r at #x1D74 #x1234)
                     at (rsx-emit-nop r at) budget 4 status +rsx-limit+)))
        (mem-write 32 (+ +control+ 4) #x4000)
        (mem-write 32 +control+ at)
        (rsx-run r budget)
        (let ((ordered 1))
          (declare (type u8 ordered))
          (when (= i 3)
            (when (or (/= (rsx-status r) +rsx-limit+)
                      (and (= (mem-read 32 (+ +labels+ #x40)) #x1234) (/= (zpass-report-val +report-local+ 0) 64)))
              (setq ordered 0))
            (rsx-run r 2000)
            (setq status +rsx-idle+)
            (unless (= (mem-read 32 (+ +labels+ #x40)) #x1234) (setq ordered 0)))
          (when (and (= ordered 1) (zpass-direct-p status))
            (setq ok (logior ok (ash 1 i)))))))
    ok))

(defmacro front-report-index () (position 'NV4097_GET_REPORT *scene-src* :key #'car))

(defun zpass-fill ()
  "One report more than the queue holds, the last for the next FIFO budget -> 1: the queue is full and none is told (a
   card that was not asked for them yet); 2: told on the way (counts that are at hand)"
  (let ((r *rsx*) (at #x4000))
    (declare (type u32 at))
    (dotimes (i (length *front-burst*))
      (setq at (rsx-emit-word r at (aref *front-burst* i))))
    (dotimes (i +rsx-zpass-cap+)
      (setq at (rsx-emit-method1 r at #x1800 (+ #x01000000 (* 16 (+ i 1))))))
    (dotimes (i (+ 1 +rsx-zpass-cap+))
      (mem-write 64 (+ +report-local+ (* 16 i) 8) #xAAAAAAAAAAAAAAAA))
    (mem-write 32 (+ +control+ 4) #x4000)
    (mem-write 32 +control+ at)
    (rsx-run r (+ (front-report-index) +rsx-zpass-cap+))
    (cond ((/= (rsx-status r) +rsx-limit+) 0)
          ((= *rsx-zpass-n* +rsx-zpass-cap+) (if (= (zpass-report-val +report-local+ 0) #xAAAAAAAA) 1 0))
          ((and (<= *rsx-zpass-n* isa.rsx::+rsx-get-every+) (= (zpass-report-val +report-local+ 0) 64)) 2)
          (t 0))))

(defun zpass-drain ()
  "All reports survive queue rollover, including marks referring to a retired slot."
  (rsx-run *rsx* 1)
  (let ((prev 0))
    (declare (type u64 prev))
    (dotimes (i (+ 1 +rsx-zpass-cap+))
      (unless (and (= (zpass-report-val +report-local+ i) 64) (= (zpass-report-pad +report-local+ i) 0)
                   (> (zpass-report-time +report-local+ i) prev))
        (return-from zpass-drain 0))
      (setq prev (zpass-report-time +report-local+ i)))
    (if (and (= (rsx-status *rsx*) +rsx-idle+) (= *rsx-zpass-n* 0)) 1 0)))
