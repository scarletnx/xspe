;;;; show.lisp - the Switch's panel made by the graphics chip, by the display controller's own rules.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loaded by the binary only, after the presenter's pictures (XSPE_MACHINE_MAIN). The instructions are
;;;; src/isa/tegradc's, the rows src/dev/soc/tegra/dcrows.lisp's.

(in-package :sys.nx.bpmp)

;;; ---- what the GPU drew and memory has not ----------------------------------------------------------------
;; A render target stays in the host's image, its pages guarded (sys/nx/gpuwb), until somebody touches them. The display
;; is who does each frame: here it is served without the way through memory. BPMP-CARD-PLAN looks, before the picture is
;; begun, which of its pages are a target's, whole and in order, by their physical addresses: those the graphics chip
;; writes into the picture's place itself (TDC-CARD-COPIES, asked by the picture as it lays its pages out). A page that is
;; guarded and not in the plan is read here once, so that its target is written back before the picture is begun.

(declaim (type u32 *bpmp-card-n* *bpmp-card-missed* *bpmp-card-made* *bpmp-card-back*)
         (type (simple-array u32 (4)) *bpmp-card-first* *bpmp-card-pages* *bpmp-card-slot*))
(defparameter *bpmp-card-n* 0)          ; the plan's targets
(defvar *bpmp-card-first* (make-array 4 :element-type 'u32 :initial-element 0) "the picture's first copy that each makes")
(defvar *bpmp-card-pages* (make-array 4 :element-type 'u32 :initial-element 0) "and how many")
(defvar *bpmp-card-slot* (make-array 4 :element-type 'u32 :initial-element 0))
(defparameter *bpmp-card-missed* 0)     ; 1: one of them was not made after all, and the picture is made again from memory
(defparameter *bpmp-card-made* 0)       ; targets shown without the way through memory
(defparameter *bpmp-card-back* 0)       ; frames for which a target went through memory
(define-run-variables *bpmp-card-n* *bpmp-card-first* *bpmp-card-pages* *bpmp-card-slot* *bpmp-card-missed* *bpmp-card-made* *bpmp-card-back*)

(defmacro bpmp-card-pool () (find-symbol "*TDC-ROWS-POOL0*" "DEV.SOC.TEGRA"))
(defmacro bpmp-card-used () (find-symbol "*TDC-ROWS-USED0*" "DEV.SOC.TEGRA"))

(declaim (notinline bpmp-card-target))
(defun bpmp-card-target (c)
  "the target whose pages the picture's copies from C on are: planned -> how many copies, or 0. Here 0: cardshow.lisp, for the
   hosts whose graphics chip writes a target in the guest's layout where a picture reads it, defines it again"
  (declare (type u32 c) (ignore c))
  0)

(defun bpmp-card-plan (card)
  "the frame's windows are taken (TDC-ROWS-LATCH): what of them the graphics chip has, with CARD 1, and the rest in memory"
  (declare (type u32 card))
  (setq *bpmp-card-n* 0 *bpmp-card-missed* 0)
  (let ((c 0) (sum 0) (before (core:rtc-dirty-count present:*rtcache*)))
    (declare (type u32 c sum before))
    (loop while (< c (bpmp-card-used)) do
      (let ((n (if (and (= card 1) (> before 0)) (bpmp-card-target c) 0)))
        (declare (type u32 n))
        (when (= n 0)
          (setq sum (logxor sum (wmem-read 32 (aref (bpmp-card-pool) c) :le)) n 1))
        (setq c (+ c n))))
    (when (/= (core:rtc-dirty-count present:*rtcache*) before) (setq *bpmp-card-back* (wrap 32 (+ *bpmp-card-back* 1))))
    sum))

(present:define-pixel-picture bpmp-panel :nodes core::tegradc-dcp-nodes :rows dev.soc.tegra:tdc-rows)

(defun bpmp-show-rows ()
  "the latched rows as the frame -> 1, or 0"
  ;; a picture that is compared with the processor's is made of memory
  (bpmp-card-plan (if (= lib:*picture-check-due* 0) 1 0))
  (when (> *bpmp-card-n* 0)
    (let ((image (bpmp-panel-draw 0 0)))
      (declare (type u32 image))
      (when (and (/= image 0) (= *bpmp-card-missed* 0))
        (present:pixel-picture-show image (fb-height *dc*) (fb-width *dc*))
        (return-from bpmp-show-rows 1))
      (bpmp-card-plan 0)))
  (bpmp-panel))

(defun bpmp-show-card (d)
  "the DC's picture by the graphics chip, as the frame -> 1, or 0: this host or these windows are the processor's"
  (declare (type tegra-dc d))
  (dev.gpu.nvgpu::mx-gpuown-on-present)
  (if (and (= (present:pr-open present:*present*) 1) (present:pixel-raster-open))
      (progn
        (tdc-prepare d)
        (if (= (tdc-rows-latch d *mc*) 1) (bpmp-show-rows) 0))
      0))

(defun bpmp-show-say ()
  (when (or (/= *bpmp-card-made* 0) (/= *bpmp-card-back* 0))
    (say 0 "bpmp: the display took " (udec *bpmp-card-made*) " of the GPU's targets as they lay on the graphics chip; for "
         (udec *bpmp-card-back*) " frames one went through memory"))
  nil)
