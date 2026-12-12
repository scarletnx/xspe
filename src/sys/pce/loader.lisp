;;;; loader.lisp - PC Engine / TurboGrafx-16 .pce HuCard ROM loader.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.pce)

(defun pce-load-bytes (base size)
  "Load a HuCard ROM from staging BASE (automatically stripping a 512-byte copier header if present)."
  (declare (type u32 base size))
  (let* ((hdr (if (and (> size 512) (= (mod size 8192) 512)) 512 0))
         (rom-sz (min (- size hdr) +rom-max+)))
    (declare (type u32 hdr rom-sz))
    (when (= rom-sz 0) (return-from pce-load-bytes fmt-e-format))
    (dotimes (i rom-sz)
      (mem-write 8 (+ +rom-base+ i) (mem-read 8 (+ base hdr i))))
    (setq *rom-size* rom-sz)
    fmt-ok))

(defun pce-load-file (path-arg)
  (declare (type u32 path-arg))
  (arg-file-load (size path-arg +stage-base+ 16 (+ +rom-max+ 512)) "pce" "the HuCard ROM"
    (pce-load-bytes +stage-base+ size)))
