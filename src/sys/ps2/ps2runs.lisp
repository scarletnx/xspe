;;;; ps2runs.lisp - generated CORE:CONCPLAN unit worker hooks and startup helpers for PS2.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.ps2)

(sched:define-unit-runs)

(defun ps2-units-start ()
  "select execution mode via CORE:CONCPLAN and start PS2-GS / PS2-SPU2 worker threads when threaded wins"
  (ps2-gs-thread-start)
  (ps2-spu2-thread-start)
  nil)

(defun ps2-units-reset ()
  "drain and reset PS2 :STREAM unit rings and GIF shadow state"
  (units-rest)
  (setq *ps2-gs-event-pending* 0 *gs-sh-dirty* 0)
  (ps2-gs-stream-reset)
  (ps2-spu2-stream-reset)
  nil)
