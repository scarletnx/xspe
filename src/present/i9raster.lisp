;;;; i9raster.lisp - compute rasterizer on the Intel i915/xe GPU host (XSPE_GPU=i915, cfl):
;;;; SIMD16 grvi915 pipelines, 2D GPGPU_WALKER dispatches, stateless A32 data BO bindings,
;;;; upload, readback, picture output, and FNV-1a RGB hashes.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Runs over i9frame.lisp's freebsd-drm device (*I9*), gpgpu.lisp's 2D compute batch builder
;;;; (I915-CS-RUN-2D), and grvi915.lisp's SAT-proved gen 9 SIMD16 EU compiler (*GRV-GROUP-LOG2* = 4).
;;;;
;;;; Stateless A32 data BO layout (*I9R-BO-DATA*, <= 16 MiB = +DRM-SLOT+):
;;;;   binding 0  local memory   [0 .. *I9R-MEM-BYTES*)       linear u32 words, row stride *SX-MEM-W*
;;;;   binding 1  parameter blk  [*I9R-UP-OFF* + param0 ..)   CURBE r1.0 = at, r1.1..r1.7 = words 0..6
;;;;   binding 2  picture output [*I9R-OUT-OFF* ..)           linear RGBA8 words, row stride :W
;;;;   binding 3  bulk upload    [*I9R-UP-OFF* + at + 1024..) bulk data words (UP K)

(in-package :present)

(defconstant +put-span-words+ 262144 "maximum u32 span words copied in one call (matching hosts.lisp)")
(defconstant +i9r-param-bytes+ 512 "parameter block alignment & size (matching raster.lisp)")
(defconstant +i9r-max-pipes+ 16 "maximum compiled grvi915 compute pipelines")
(defconstant +i9r-max-instrs+ 16384 "total compiled EU instructions across all pipelines")
(defconstant +i9r-rb-words+ 1048576 "4 MiB CPU readback staging buffer")
(defconstant +i9r-rb-bytes+ (* +i9r-rb-words+ 4))
(defconstant +i9r-slot-max+ #x1000000 "16 MiB max single i915-drm BO (+DRM-SLOT+)")

;; Configurable region sizes inside the single data BO (tests may shrink before PRESENT-RASTER-MEMORY)
(declaim (type u32 *i9r-up-bytes* *i9r-out-bytes*))
(defparameter *i9r-up-bytes*  #x400000 "4 MiB upload / parameter / bulk-data region in data BO")
(defparameter *i9r-out-bytes* #x400000 "4 MiB RGBA8 picture output region in data BO")

;;; ---- run-time state (Data-Oriented, zero dynamic allocation) -------------------------------------

(declaim (type u8 *i9r-open*)
         (type s32 *i9r-bo-state* *i9r-bo-data*)
         (type u32 *i9r-mem-w* *i9r-mem-h* *i9r-mem-bits* *i9r-mem-bytes*
               *i9r-up-off* *i9r-out-off* *i9r-up-pos* *i9r-out-w* *i9r-out-h*
               *i9r-npipes* *i9r-code-used*)
         (type u64 *i9r-dispatches* *i9r-uploads* *i9r-reads* *i9r-outputs*)
         (type (simple-array u64 (32768)) *i9r-code*)
         (type (simple-array u32 (16)) *i9r-pipe-off* *i9r-pipe-n*)
         (type (simple-array u32 (8)) *i9r-curbe*)
         (type (simple-array u32 (1048576)) *i9r-rb*))

(defparameter *i9r-open* 0)
(defparameter *i9r-bo-state* -1)
(defparameter *i9r-bo-data* -1)
(defparameter *i9r-mem-w* 0)
(defparameter *i9r-mem-h* 0)
(defparameter *i9r-mem-bits* 16)
(defparameter *i9r-mem-bytes* 0)
(defparameter *i9r-up-off* 0)
(defparameter *i9r-out-off* 0)
(defparameter *i9r-up-pos* 0)
(defparameter *i9r-out-w* 0)
(defparameter *i9r-out-h* 0)
(defparameter *i9r-npipes* 0)
(defparameter *i9r-code-used* 0)
(defparameter *i9r-dispatches* 0)
(defparameter *i9r-uploads* 0)
(defparameter *i9r-reads* 0)
(defparameter *i9r-outputs* 0)

(defvar *i9r-code* (make-array 32768 :element-type 'u64 :initial-element 0))
(defvar *i9r-pipe-off* (make-array 16 :element-type 'u32 :initial-element 0))
(defvar *i9r-pipe-n* (make-array 16 :element-type 'u32 :initial-element 0))
(defvar *i9r-curbe* (make-array 8 :element-type 'u32 :initial-element 0))
(defvar *i9r-rb* (make-array 1048576 :element-type 'u32 :initial-element 0))

;;; ---- memory and pipelines ------------------------------------------------------------------------

(defun i9r-align-up (v align)
  (declare (type u32 v align))
  (logand (+ v (- align 1)) (lognot (- align 1))))

(defun present-raster-int64-p ()
  "0: gen 9 grvi915 is 32-bit; guest-gs.lisp takes its 32-bit path"
  0)

(defun present-raster-memory (width height bits)
  "allocate state and data BOs on *I9* for WIDTH x HEIGHT x BITS (16 or 32, powers of two) -> 0 or negative"
  (declare (type u32 width height bits))
  (when (or (= *i9-open* 0) (= *i9-gpu* 0))
    (return-from present-raster-memory -1))
  (when (or (= width 0) (= height 0)
            (/= (logand width (- width 1)) 0)
            (/= (logand height (- height 1)) 0)
            (and (/= bits 16) (/= bits 32)))
    (return-from present-raster-memory -2))
  (let* ((mem-bytes (* width height 4))
         (up-off (i9r-align-up mem-bytes 4096))
         (up-sz (i9r-align-up *i9r-up-bytes* 4096))
         (out-off (+ up-off up-sz))
         (out-sz (i9r-align-up *i9r-out-bytes* 4096))
         (total (+ out-off out-sz)))
    (declare (type u32 mem-bytes up-off up-sz out-off out-sz total))
    (when (> total +i9r-slot-max+)
      (return-from present-raster-memory -2))
    (when (or (< *i9r-bo-state* 0) (>= *i9r-bo-state* (drm-nbos *i9*)))
      (setq *i9r-bo-state* (i915-drm-alloc *i9* #x10000)))
    (when (or (< *i9r-bo-data* 0) (>= *i9r-bo-data* (drm-nbos *i9*))
              (< (aref (isa.i915::drm-bytes *i9*) *i9r-bo-data*) total))
      (setq *i9r-bo-data* (i915-drm-alloc *i9* total)))
    (when (or (< *i9r-bo-state* 0) (< *i9r-bo-data* 0))
      (setq *i9r-open* 0)
      (return-from present-raster-memory -2))
    (let ((dm (aref (drm-map *i9*) *i9r-bo-data*))
          (nwords (ash mem-bytes -2)))
      (declare (type u32 dm nwords))
      (dotimes (i nwords)
        (host-dev-map-write32 dm (* i 4) 0)))
    (setq isel::*grv-group-log2* 4
          *sx-mem-w* width *sx-mem-h* height *sx-mem-bits* bits
          *i9r-mem-w* width *i9r-mem-h* height *i9r-mem-bits* bits
          *i9r-mem-bytes* mem-bytes *i9r-up-off* up-off *i9r-out-off* out-off
          *i9r-up-pos* 0 *i9r-out-w* 0 *i9r-out-h* 0
          *i9r-npipes* 0 *i9r-code-used* 0
          *i9r-dispatches* 0 *i9r-uploads* 0 *i9r-reads* 0 *i9r-outputs* 0
          *i9r-open* 1)
    (setf (aref isel::*be-binding-off* 0) 0
          (aref isel::*be-binding-off* 1) up-off
          (aref isel::*be-binding-off* 2) out-off
          (aref isel::*be-binding-off* 3) up-off)
    0))

(defun present-raster-module-failed (name)
  "say why shader NAME failed to compile on grv/grvi915"
  (declare (type string name))
  (host-write-string "gsvk: the ") (host-write-string name)
  (host-write-string " shader was not built: grv has ")
  (host-write-udec isel::*grv-n*) (host-write-string " nodes, why ")
  (host-write-udec isel::*grvi915-why*) (host-write-string ", kind ")
  (host-write-udec isel::*grvi915-why-kind*) (host-newline)
  nil)

(defun present-raster-module-pipeline ()
  "compile the current grv graph with grvi915-compile (SIMD16) and snapshot its EU code -> 1..16, or 0"
  (when (or (= *i9r-open* 0) (= *i9-gpu* 0) (>= *i9r-npipes* +i9r-max-pipes+))
    (return-from present-raster-module-pipeline 0))
  (setq isel::*grv-group-log2* 4)
  (setf (aref isel::*be-binding-off* 0) 0
        (aref isel::*be-binding-off* 1) *i9r-up-off*
        (aref isel::*be-binding-off* 2) *i9r-out-off*
        (aref isel::*be-binding-off* 3) *i9r-up-off*)
  (let ((ninstr (isel::grvi915-compile)))
    (declare (type u32 ninstr))
    (when (= ninstr 0)
      (host-write-string "present: i915 raster shader refused by grvi915 (why ")
      (host-write-udec isel::*grvi915-why*)
      (host-write-string ", kind ")
      (host-write-udec isel::*grvi915-why-kind*)
      (host-write-string ")") (host-newline)
      (return-from present-raster-module-pipeline 0))
    (when (> (+ *i9r-code-used* ninstr) +i9r-max-instrs+)
      (host-write-string "present: i915 shader instruction pool full") (host-newline)
      (return-from present-raster-module-pipeline 0))
    (let ((off *i9r-code-used*)
          (idx *i9r-npipes*))
      (declare (type u32 off idx))
      (dotimes (k ninstr)
        (setf (aref *i9r-code* (* 2 (+ off k))) (isa.i915::eu-code-lo k)
              (aref *i9r-code* (+ 1 (* 2 (+ off k)))) (isa.i915::eu-code-hi k)))
      (setf (aref *i9r-pipe-off* idx) off
            (aref *i9r-pipe-n* idx) ninstr)
      (setq *i9r-code-used* (+ off ninstr)
            *i9r-npipes* (+ idx 1))
      *i9r-npipes*)))

;;; ---- upload region (parameter blocks, bulk data, and direct puts) --------------------------------

(defun i9r-alloc-up (bytes align)
  "allocate BYTES aligned to ALIGN in the data BO upload region -> offset from *I9R-UP-OFF*, or #xFFFFFFFF"
  (declare (type u32 bytes align))
  (when (or (= *i9r-open* 0) (= *i9-gpu* 0) (> bytes *i9r-up-bytes*))
    (return-from i9r-alloc-up #xFFFFFFFF))
  (let ((at (i9r-align-up *i9r-up-pos* align)))
    (declare (type u32 at))
    (when (> (+ at bytes) *i9r-up-bytes*)
      (setq at 0))
    (setq *i9r-up-pos* (+ at bytes))
    at))

(defun present-raster-block ()
  "allocate one 512-byte parameter block in the upload region -> offset, or #xFFFFFFFF"
  (i9r-alloc-up +i9r-param-bytes+ +i9r-param-bytes+))

(defun present-raster-block-data (bytes)
  "allocate a 1024-byte parameter block followed by BYTES of bulk data -> offset, or #xFFFFFFFF"
  (declare (type u32 bytes))
  (let ((need (if (= bytes 0) +i9r-param-bytes+ (+ 1024 bytes))))
    (declare (type u32 need))
    (when (> (+ 1024 bytes) *i9r-up-bytes*)
      (return-from present-raster-block-data #xFFFFFFFF))
    (i9r-alloc-up need +i9r-param-bytes+)))

(defun present-raster-data-word (at)
  "u32 word index into binding 3 of the first bulk data word of block AT (at AT + 1024)"
  (declare (type u32 at))
  (ash (+ at 1024) -2))

(defun present-raster-put32 (at v)
  (declare (type u32 at v))
  (when (and (= *i9r-open* 1) (<= (+ at 4) *i9r-up-bytes*))
    (host-dev-map-write32 (aref (drm-map *i9*) *i9r-bo-data*) (+ *i9r-up-off* at) v))
  nil)

(defun present-raster-put16 (at v)
  (declare (type u32 at v))
  (when (and (= *i9r-open* 1) (<= (+ at 2) *i9r-up-bytes*))
    (let* ((dm (aref (drm-map *i9*) *i9r-bo-data*))
           (aligned (+ *i9r-up-off* (logand at #xFFFFFFFC)))
           (old (host-dev-map-read32 dm aligned))
           (val (if (= (logand at 2) 0)
                    (logior (logand old #xFFFF0000) (logand v #xFFFF))
                    (logior (logand old #x0000FFFF) (ash (logand v #xFFFF) 16)))))
      (declare (type u32 dm aligned old val))
      (host-dev-map-write32 dm aligned val)))
  nil)

(defun present-raster-put-words (at words from count)
  (declare (type u32 at from count) (type (simple-array u32 (256)) words))
  (when (= *i9r-open* 1)
    (let ((dm (aref (drm-map *i9*) *i9r-bo-data*)))
      (declare (type u32 dm))
      (dotimes (i count)
        (when (and (< (+ from i) 256) (<= (+ at (* i 4) 4) *i9r-up-bytes*))
          (host-dev-map-write32 dm (+ *i9r-up-off* at (* i 4)) (aref words (+ from i)))))))
  nil)

(defun present-raster-put-span (at words from count)
  (declare (type u32 at from count) (type (simple-array u32 (262144)) words))
  (when (= *i9r-open* 1)
    (let ((dm (aref (drm-map *i9*) *i9r-bo-data*)))
      (declare (type u32 dm))
      (dotimes (i count)
        (when (and (< (+ from i) 262144) (<= (+ at (* i 4) 4) *i9r-up-bytes*))
          (host-dev-map-write32 dm (+ *i9r-up-off* at (* i 4)) (aref words (+ from i)))))))
  nil)

(defun present-raster-put-span64 (at words from count)
  (declare (type u32 at from count) (type (simple-array u64 (524288)) words))
  (when (= *i9r-open* 1)
    (let ((dm (aref (drm-map *i9*) *i9r-bo-data*)))
      (declare (type u32 dm))
      (dotimes (i count)
        (when (and (< (+ from i) 524288) (<= (+ at (* i 8) 8) *i9r-up-bytes*))
          (let ((v (aref words (+ from i))))
            (declare (type u64 v))
            (host-dev-map-write32 dm (+ *i9r-up-off* at (* i 8)) (wrap 32 v))
            (host-dev-map-write32 dm (+ *i9r-up-off* at (* i 8) 4) (ldb (byte 32 32) v)))))))
  nil)

;;; ---- 2D SIMD16 compute dispatch (gpgpu.lisp's I915-CS-RUN-2D) ------------------------------------

(defun present-raster-dispatch (pipeline at w h)
  "execute compiled PIPELINE (1..*I9R-NPIPES*) over W x H invocations as a 2D SIMD16 GPGPU_WALKER -> 1 or 0"
  (declare (type u64 pipeline) (type u32 at w h))
  (when (or (= *i9r-open* 0) (= *i9-gpu* 0) (= pipeline 0) (> pipeline *i9r-npipes*) (= w 0) (= h 0))
    (return-from present-raster-dispatch 0))
  (let* ((idx (wrap 32 (- pipeline 1)))
         (off (aref *i9r-pipe-off* idx))
         (ninstr (aref *i9r-pipe-n* idx))
         (dm (aref (drm-map *i9*) *i9r-bo-data*))
         (gx (floor (+ w 15) 16)))
    (declare (type u32 idx off ninstr dm gx))
    ;; Write :w (word 3) and :h (word 4) into the parameter block
    (when (<= (+ at 20) *i9r-up-bytes*)
      (host-dev-map-write32 dm (+ *i9r-up-off* at 12) w)
      (host-dev-map-write32 dm (+ *i9r-up-off* at 16) h))
    ;; Load pipeline EU instructions into *EU-CODE*
    (dotimes (k ninstr)
      (setf (aref isa.i915::*eu-code* (* 2 k)) (aref *i9r-code* (* 2 (+ off k)))
            (aref isa.i915::*eu-code* (+ 1 (* 2 k))) (aref *i9r-code* (+ 1 (* 2 (+ off k))))))
    ;; Populate CURBE: r1.0 = at (byte offset in binding 1), r1.1..r1.7 = words 0..6
    (setf (aref *i9r-curbe* 0) at)
    (dotimes (k 7)
      (setf (aref *i9r-curbe* (+ 1 k))
            (if (<= (+ at (* k 4) 4) *i9r-up-bytes*)
                (host-dev-map-read32 dm (+ *i9r-up-off* at (* k 4)))
                0)))
    (isa.i915::i915-cs-no-surfaces)
    (if (= (isa.i915::i915-cs-run-2d *i9* 0 (wrap 8 *i9r-bo-state*) (wrap 8 *i9r-bo-data*)
                                     ninstr gx h *i9r-curbe* 1 #xFFFF)
           1)
        (progn
          (setq *i9r-dispatches* (+ *i9r-dispatches* 1))
          1)
        (i9-gpu-failed))))

;;; ---- local memory upload & readback --------------------------------------------------------------

(defun present-raster-upload-begin (w h)
  "reserve room for W x H elements in the upload region -> offset, or #xFFFFFFFF"
  (declare (type u32 w h))
  (i9r-alloc-up (* (if (= *i9r-mem-bits* 32) 4 2) w h) 16))

(defun present-raster-upload (x y w h at)
  "copy W x H elements from upload region offset AT into local memory (X, Y, W, H)"
  (declare (type u32 x y w h at))
  (when (and (= *i9r-open* 1) (= *i9-gpu* 1) (> w 0) (> h 0))
    (let ((dm (aref (drm-map *i9*) *i9r-bo-data*)))
      (declare (type u32 dm))
      (if (= *i9r-mem-bits* 16)
          (let ((off at))
            (declare (type u32 off))
            (dotimes (j h)
              (let ((row (* (+ y j) *i9r-mem-w*)))
                (declare (type u32 row))
                (dotimes (i w)
                  (let* ((word (host-dev-map-read32 dm (+ *i9r-up-off* (logand off #xFFFFFFFC))))
                         (hv (if (= (logand off 2) 0) (logand word #xFFFF) (ldb (byte 16 16) word)))
                         (dst (* (+ row x i) 4)))
                    (declare (type u32 word hv dst))
                    (when (< dst *i9r-mem-bytes*)
                      (host-dev-map-write32 dm dst hv))
                    (setq off (+ off 2)))))))
          (let ((off at))
            (declare (type u32 off))
            (dotimes (j h)
              (let ((row (* (+ y j) *i9r-mem-w*)))
                (declare (type u32 row))
                (dotimes (i w)
                  (let ((dst (* (+ row x i) 4)))
                    (declare (type u32 dst))
                    (when (and (< dst *i9r-mem-bytes*) (<= (+ off 4) *i9r-up-bytes*))
                      (host-dev-map-write32 dm dst (host-dev-map-read32 dm (+ *i9r-up-off* off))))
                    (setq off (+ off 4)))))))))
    (setq *i9r-uploads* (+ *i9r-uploads* 1)))
  nil)

(defun present-raster-read (x y w h)
  "copy rectangle (X, Y, W, H) from local memory into *I9R-RB* (packed 16-bit or 32-bit) -> 0 or -1"
  (declare (type u32 x y w h))
  (when (or (= *i9r-open* 0) (= *i9-gpu* 0) (= w 0) (= h 0))
    (return-from present-raster-read -1))
  (let ((bytes (* (if (= *i9r-mem-bits* 32) 4 2) w h))
        (dm (aref (drm-map *i9*) *i9r-bo-data*)))
    (declare (type u32 bytes dm))
    (when (> bytes +i9r-rb-bytes+)
      (return-from present-raster-read -1))
    (if (= *i9r-mem-bits* 16)
        (let ((off 0))
          (declare (type u32 off))
          (dotimes (j h)
            (let ((row (* (+ y j) *i9r-mem-w*)))
              (declare (type u32 row))
              (dotimes (i w)
                (let* ((src (* (+ row x i) 4))
                       (hv (if (< src *i9r-mem-bytes*) (logand (host-dev-map-read32 dm src) #xFFFF) 0))
                       (wi (ash off -2)))
                  (declare (type u32 src hv wi))
                  (if (= (logand off 2) 0)
                      (setf (aref *i9r-rb* wi) hv)
                      (setf (aref *i9r-rb* wi) (logior (aref *i9r-rb* wi) (ash hv 16))))
                  (setq off (+ off 2)))))))
        (let ((dst 0))
          (declare (type u32 dst))
          (dotimes (j h)
            (let ((row (* (+ y j) *i9r-mem-w*)))
              (declare (type u32 row))
              (dotimes (i w)
                (let ((src (* (+ row x i) 4)))
                  (declare (type u32 src))
                  (setf (aref *i9r-rb* dst) (if (< src *i9r-mem-bytes*) (host-dev-map-read32 dm src) 0))
                  (setq dst (+ dst 1))))))))
    (setq *i9r-reads* (+ *i9r-reads* 1))
    0))

(defun present-raster-get (at bytes)
  "read 2-byte or 4-byte little-endian value from *I9R-RB* at byte offset AT"
  (declare (type u32 at bytes))
  (when (or (= *i9r-open* 0) (> (+ at bytes) +i9r-rb-bytes+))
    (return-from present-raster-get 0))
  (let ((w (aref *i9r-rb* (ash at -2))))
    (declare (type u32 w))
    (if (= bytes 2)
        (if (= (logand at 2) 0) (logand w #xFFFF) (ldb (byte 16 16) w))
        w)))

;;; ---- picture output, frame presentation & FNV-1a RGB hashing -------------------------------------

(defun present-raster-output (w h)
  "prepare the W x H linear RGBA8 output region (binding 2) -> 1, or 0"
  (declare (type u32 w h))
  (when (or (= *i9r-open* 0) (= *i9-gpu* 0) (= w 0) (= h 0) (> (* w h 4) *i9r-out-bytes*))
    (return-from present-raster-output 0))
  (setq *i9r-out-w* w *i9r-out-h* h)
  1)

(defun present-raster-hash-rgb (image w h)
  "exact 64-bit FNV-1a RGB hash of W x H RGBA8 pixels in the output region"
  (declare (type u32 image w h))
  (when (or (= *i9r-open* 0) (= image 0) (= w 0) (= h 0) (> (* w h 4) *i9r-out-bytes*))
    (return-from present-raster-hash-rgb 0))
  (let ((dm (aref (drm-map *i9*) *i9r-bo-data*))
        (hash #xCBF29CE484222325))
    (declare (type u32 dm) (type u64 hash))
    (dotimes (i (* w h))
      (let* ((px (host-dev-map-read32 dm (+ *i9r-out-off* (* i 4))))
             (rgb (logior (ash (ldb (byte 8 0) px) 16)
                          (ash (ldb (byte 8 8) px) 8)
                          (ldb (byte 8 16) px))))
        (declare (type u32 px rgb))
        (setq hash (wrap 64 (* (logxor hash rgb) #x100000001B3)))))
    hash))

(defun present-raster-hash-later (image w h)
  (declare (type u32 image w h) (ignore image w h))
  -1)

(defun present-raster-hashes () 0)
(defun present-raster-hash-take () 0)
(defun present-raster-hashes-settle () nil)
(defun present-raster-flush () (setq *i9r-up-pos* 0) 1)

(defun present-frame-end (p image)
  "end the frame, reset upload cursor, and present IMAGE (0: black) to the screen"
  (declare (type present p) (type u32 image) (ignore p))
  (setq *i9r-up-pos* 0)
  (if (and (= *i9r-open* 1) (/= image 0) (> *i9r-out-w* 0) (> *i9r-out-h* 0)
           (= (present-picture *i9r-out-w* *i9r-out-h*) 1))
      (let ((dm (aref (drm-map *i9*) *i9r-bo-data*))
            (n (* *i9r-out-w* *i9r-out-h*)))
        (declare (type u32 dm n))
        (dotimes (i n)
          (present-picture-put i (host-dev-map-read32 dm (+ *i9r-out-off* (* i 4)))))
        (present-show)
        (setq *i9r-outputs* (+ *i9r-outputs* 1)))
      (present-show-black))
  nil)

(defun present-raster-status ()
  "print i915 rasterizer counts"
  (host-write-string "present: i915 raster: pipelines ") (host-write-udec *i9r-npipes*)
  (host-write-string ", dispatches ") (host-write-udec *i9r-dispatches*)
  (host-write-string ", uploads ") (host-write-udec *i9r-uploads*)
  (host-write-string ", reads ") (host-write-udec *i9r-reads*)
  (host-write-string ", outputs ") (host-write-udec *i9r-outputs*)
  (host-newline)
  nil)
