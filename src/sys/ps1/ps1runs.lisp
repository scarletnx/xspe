;;;; ps1runs.lisp - generated CORE:CONCPLAN unit worker hooks and startup helpers for PS1.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.ps1)

(sched:define-unit-runs)
(define-unit-passplan)

(declaim (type u32 *ps1-pass-last-dom* *ps1-pass-switch-target*)
         (type u64 *ps1-pass-switch-credit*))
(defparameter *ps1-pass-last-dom* #xFFFFFFFF)
(defparameter *ps1-pass-switch-target* #xFFFFFFFF)
(defparameter *ps1-pass-switch-credit* 0)
(define-run-variables *ps1-pass-last-dom* *ps1-pass-switch-target* *ps1-pass-switch-credit*)

(defun ps1-pass-hysteresis-reset (&optional (dom #xFFFFFFFF))
  "Reset PS1-GPU domain-switch hysteresis state (optionally seeding *PS1-PASS-LAST-DOM* to DOM)."
  (declare (type u32 dom))
  (setq *ps1-pass-last-dom* dom
        *ps1-pass-switch-target* #xFFFFFFFF
        *ps1-pass-switch-credit* 0)
  nil)

(defun ps1-pass-roundtrip-cost ()
  "Declared host transfer cost of a 1 MiB VRAM round-trip (host->gpu + gpu->host) from the active
   pass-planner table: switching domain must pay back this transfer cost in sustained frame savings
   rather than flipping on a single low-readback or noisy frame."
  (let ((tbl (ps1-gpu-pass-ensure-init))
        (hmem +unit-pass-host-mem+)
        (gmem +unit-pass-gpu-mem+))
    (declare (type u32 hmem gmem))
    (if (and (< hmem +pp-rt-max-mems+) (< gmem +pp-rt-max-mems+))
        (pp-rt-sat-add (pp-rt-xfer-cost tbl hmem gmem +ps1-vram-bytes+)
                       (pp-rt-xfer-cost tbl gmem hmem +ps1-vram-bytes+))
        0)))

(defun ps1-pass-hysteresis-step (pixels readback-bytes)
  "Advance PS1-GPU pass-planner hysteresis on one completed frame (PIXELS, READBACK-BYTES).
   Returns 1 when sustained savings >= PS1-PASS-ROUNDTRIP-COST commit a domain switch (with
   *PS1-PASS-LAST-DOM* updated to the new domain), else 0."
  (declare (type u64 pixels readback-bytes))
  (if (and (/= +unit-pass-gpu-mask+ 0)
           (or (> pixels 0) (> readback-bytes 0)))
      (let* ((src-mem +unit-pass-host-mem+)
             (prev *ps1-pass-last-dom*)
             (dom (ps1-gpu-pass-pick pixels readback-bytes src-mem)))
        (declare (type u32 src-mem prev dom))
        (cond
          ((= prev #xFFFFFFFF)
           (setq *ps1-pass-last-dom* dom *ps1-pass-switch-target* #xFFFFFFFF *ps1-pass-switch-credit* 0)
           0)
          ((= dom prev)
           ;; Current domain won this frame: decay any accumulated credit toward switching away
           (when (and (/= *ps1-pass-switch-target* #xFFFFFFFF) (> *ps1-pass-switch-credit* 0))
             (let* ((c-cur (ps1-gpu-pass-domain-cost prev pixels readback-bytes src-mem))
                    (c-alt (ps1-gpu-pass-domain-cost *ps1-pass-switch-target* pixels readback-bytes src-mem))
                    (margin (if (> c-alt c-cur) (- c-alt c-cur) 0)))
               (declare (type u64 c-cur c-alt margin))
               (setq *ps1-pass-switch-credit*
                     (if (> *ps1-pass-switch-credit* margin) (- *ps1-pass-switch-credit* margin) 0))
               (when (= *ps1-pass-switch-credit* 0)
                 (setq *ps1-pass-switch-target* #xFFFFFFFF))))
           0)
          (t
           ;; Alternative domain DOM won this frame: accumulate net savings vs round-trip VRAM cost
           (let* ((c-prev (ps1-gpu-pass-domain-cost prev pixels readback-bytes src-mem))
                  (c-dom  (ps1-gpu-pass-domain-cost dom pixels readback-bytes src-mem))
                  (gain (if (> c-prev c-dom) (- c-prev c-dom) 0))
                  (thresh (ps1-pass-roundtrip-cost)))
             (declare (type u64 c-prev c-dom gain thresh))
             (unless (= *ps1-pass-switch-target* dom)
               (setq *ps1-pass-switch-target* dom *ps1-pass-switch-credit* 0))
             (setq *ps1-pass-switch-credit* (pp-rt-sat-add *ps1-pass-switch-credit* gain))
             (if (>= *ps1-pass-switch-credit* thresh)
                 (progn
                   (setq *ps1-pass-last-dom* dom
                         *ps1-pass-switch-target* #xFFFFFFFF
                         *ps1-pass-switch-credit* 0)
                   1)
                 0)))))
      0))

(defun ps1-units-start ()
  "select execution mode via CORE:CONCPLAN and start PS1-GPU / PS1-SPU worker threads when threaded wins"
  (ps1-gpu-thread-start)
  (ps1-spu-thread-start)
  nil)

(defun ps1-units-reset ()
  "drain and reset PS1 :STREAM unit rings"
  (units-rest)
  (setq *gpu-sh-dirty* 0)
  (ps1-gpu-stream-reset)
  (ps1-spu-stream-reset)
  nil)
