;;;; runs.lisp - generated CORE:CONCPLAN unit worker hooks and lifecycle helpers for Dreamcast.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.dreamcast)

(sched:define-unit-runs)

(defun dc-units-start ()
  "Select execution mode via CORE:CONCPLAN and start DC-PVR / DC-AICA workers when threaded wins."
  (dc-pvr-thread-start)
  (dc-aica-thread-start)
  nil)

(defun dc-units-sync ()
  "Drain all staged and in-flight DC-PVR and DC-AICA work."
  (units-rest)
  (setq *dc-pvr-async-dirty* 0
        *dc-aica-async-dirty* 0)
  nil)

(defun dc-units-reset ()
  "Drain and reset DC-PVR and DC-AICA :STREAM unit rings."
  (dc-units-sync)
  (dc-pvr-stream-reset)
  (dc-aica-stream-reset)
  nil)
