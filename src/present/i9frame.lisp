;;;; i9frame.lisp - the presenter where an Intel GPU is the GPU host (XSPE_GPU=i915): the GPU fills guest memory; pictures shown, shot.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The GPU is reached through the freebsd-drm host (src/isa/i915/drm.lisp): its render node only, no
;;;; mode setting, no register of the device written. Two buffers: the batch (buffer 0) and the fill
;;;; target (buffer 1), 16 MiB each. A fill is MI_STORE_DATA_IMM commands, a qword each (two pixels),
;;;; that write a value over the target's first pixels, run on the render engine and waited for (one
;;;; second at most a batch), then written back to guest memory row by row. A batch holds at most
;;;; *I9-BATCH-PIXELS* pixels: a larger fill is several batches, each waited for. A batch or a wait
;;;; that fails turns the GPU off for the run (said once, counted): no batch is submitted again.
;;;;
;;;; MI_STORE_DATA_IMM's qword form, from genxml ([MESAINTEL] gen90.xml): "Store Qword" set, and the
;;;; field "Immediate Data" (bits 96..159) whole, so the command is 5 dwords and its "DWord Length"
;;;; (the length less the bias 2) is 3; its "Address" (bits 34..79) a byte address, 8-aligned here.
;;;;
;;;; A picture a machine makes itself (a flip's display buffer) goes to the platform's screen as on the
;;;; SGX (sgframe.lisp; vdhosts.lisp: a window, or offscreen for --shot), at most 1920 x 1080.
;;;;
;;;;   (present-open w h mode)          -> 0, or negative (the screen's); the GPU opened, or said why not
;;;;   (present-i9-fill-guest ea pitch w h value)  W x H pixels (4 bytes) of value VALUE (the bytes of
;;;;                                    guest memory, little-endian) at EA, rows PITCH apart -> 1, or 0
;;;;   (present-picture w h) (present-picture-put i rgba) (present-show) (present-shot path)
;;;;
;;;; A machine's clears and draws are swraster.lisp's: a surface is in the CPU's memory (*SW-COLOR*) until it is
;;;; written back, so a clear is one store there and no batch.

(in-package :present)

(defconstant +i9-buffer-bytes+ #x1000000 "each buffer: 16 MiB")
(defconstant +i9-wc-read-factor+ (erratum-price (isa-model 'isa.i915::i915) :wc-read-factor 1)
  "CPU readback cost factor of a write-combined map over a cached map, derived from the model's errata rows")
(declaim (type u32 *i9-batch-pixels*))
(defparameter *i9-batch-pixels* 262144 "a batch's pixels at most: 131072 commands of 5 dwords, 2.5 MiB")

(declaim (type u8 *i9-gpu*)
         (type u64 *i9-fills* *i9-batches* *i9-pixels* *i9-failed*))
(defparameter *i9-gpu* 0 "1 while the device takes batches")
(defparameter *i9-fills* 0)
(defparameter *i9-batches* 0)
(defparameter *i9-pixels* 0)
(defparameter *i9-failed* 0)

(defvar *i9* (make-i915-drm))
(declaim (type i915-drm *i9*))

(declaim (notinline present-i9-raster-close))
(defun present-i9-raster-close ()
  "overridden by i9raster.lisp to settle in-flight ring slots, print raster counts, and reset state on close"
  nil)

(define-screen-frame i9
  :max-w 1920 :max-pixels 2073600
  :sw-zpass t :pair-summary t
  :raster-ring t
  :after-open ((setq *i9-gpu* (i9-gpu-open)))
  :before-close ((present-i9-raster-close)
                 (present-i9-status))
  :close-device ((i915-drm-close *i9*)
                 (setq *i9-gpu* 0)))

(defun i9-gpu-open ()
  "the device, a context, the batch and the target buffer -> 1, or 0 (said why)"
  (let ((d *i9*))
    (if (and (= (i915-drm-open d) 1) (= (i915-drm-check-chip d) 1) (= (i915-drm-context d) 1)
             (= (i915-drm-alloc d +i9-buffer-bytes+) 0) (= (i915-drm-alloc d +i9-buffer-bytes+) 1))
        (progn
          (host-write-string "present: on the i915 (freebsd-drm): device ")
          (host-write-hex (drm-chip d) 4)
          (host-write-string ", context ")
          (host-write-udec (drm-ctx d))
          (host-write-string "; the shared rasterizer, its fragment programs on the EU on gen 9")
          (host-newline)
          1)
        (progn
          (host-write-string "present: no i915 device: the CPU draws")
          (host-newline)
          (i915-drm-close d)
          0))))

(defun present-i9-gpu () "1 while the GPU takes batches" *i9-gpu*)

(defun i9-fill-batch (n value)
  "the batch in buffer 0 that writes VALUE over the target's first N pixels -> its dwords"
  (declare (type u32 n value))
  (let ((m (aref (drm-map *i9*) 0)) (dst (aref (drm-gpu *i9*) 1)) (at 0) (q (floor n 2)))
    (declare (type u32 m q) (type u64 dst at))
    (dotimes (k q)
      (let ((a (+ dst (* 8 k))))
        (declare (type u64 a))
        (host-dev-map-write32 m at (i915-dword :cmd "MI_STORE_DATA_IMM" 0 ("DWord Length" 3) ("Store Qword" 1)))
        (host-dev-map-write32 m (+ at 4) (ldb (byte 32 0) a))
        (host-dev-map-write32 m (+ at 8) (ldb (byte 32 32) a))
        (host-dev-map-write32 m (+ at 12) value)
        (host-dev-map-write32 m (+ at 16) value)
        (setq at (+ at 20))))
    (when (= (logand n 1) 1)
      (let ((a (+ dst (* 8 q))))
        (declare (type u64 a))
        (host-dev-map-write32 m at (i915-cmd-header "MI_STORE_DATA_IMM"))
        (host-dev-map-write32 m (+ at 4) (ldb (byte 32 0) a))
        (host-dev-map-write32 m (+ at 8) (ldb (byte 32 32) a))
        (host-dev-map-write32 m (+ at 12) value)
        (setq at (+ at 16))))
    (host-dev-map-write32 m at (i915-cmd-header "MI_BATCH_BUFFER_END"))
    (setq at (+ at 4))
    ;; a batch's length a multiple of 8 bytes
    (when (= (logand at 7) 4)
      (host-dev-map-write32 m at (i915-cmd-header "MI_NOOP"))
      (setq at (+ at 4)))
    (floor at 4)))

(defun i9-gpu-failed ()
  "the GPU turned off for the run"
  (setq *i9-gpu* 0 *i9-failed* (+ *i9-failed* 1))
  (host-write-string "present: the i915 batch failed: the GPU is off for the rest of the run")
  (host-newline)
  0)

(defun present-i9-fill-guest (ea pitch width height value)
  "WIDTH x HEIGHT pixels of 4 bytes, VALUE each (little-endian: its low byte first in memory), at guest EA,
   rows PITCH bytes apart, filled by the GPU and written back -> 1, or 0 (no GPU, or a failure)"
  (declare (type u32 ea pitch width height value))
  (when (or (= *i9-gpu* 0) (= width 0) (= height 0))
    (return-from present-i9-fill-guest 0))
  (when (> width *i9-batch-pixels*)
    (return-from present-i9-fill-guest 0))
  (i915-drm-uses-none *i9*)
  (i915-drm-uses *i9* 1 +drm-written+)
  (let ((rows (floor *i9-batch-pixels* width)) (y 0))
    (declare (type u32 rows y))
    (loop while (< y height)
          do (let* ((r (min rows (- height y))) (n (* r width)) (dwords (i9-fill-batch n value)))
               (declare (type u32 r n dwords))
               (setq *i9-batches* (+ *i9-batches* 1))
               (unless (and (= (i915-drm-exec *i9* 0 dwords (i915-kmd-const "I915_EXEC_RENDER")) 1)
                            (= (i915-drm-wait *i9* 0) 1))
                 (return-from present-i9-fill-guest (i9-gpu-failed)))
               (dotimes (k r)
                 (host-dev-map-to-guest (aref (drm-map *i9*) 1) (* k width 4) (wrap 32 (+ ea (* (+ y k) pitch)))
                                        (* width 4)))
               (setq y (+ y r)))))
  (setq *i9-fills* (+ *i9-fills* 1) *i9-pixels* (+ *i9-pixels* (* width height)))
  1)

(defun present-i9-status ()
  "the GPU's counts, a line"
  (host-write-string "present: i915: ")
  (host-write-string (if (= *i9-gpu* 1) "on" "off"))
  (host-write-string ", fills ") (host-write-udec *i9-fills*)
  (host-write-string ", batches ") (host-write-udec *i9-batches*)
  (host-write-string ", pixels ") (host-write-udec *i9-pixels*)
  (host-write-string ", failed ") (host-write-udec *i9-failed*)
  (host-write-string ", frames shown ") (host-write-udec *i9-frames*)
  (host-newline)
  nil)
