;;;; runs.lisp - generated CORE:CONCPLAN unit worker hooks and lifecycle helpers for Saturn.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.saturn)

(sched:define-unit-runs)

(defun saturn-units-start ()
  "Select execution mode via CORE:CONCPLAN and start SATURN-VDP / SATURN-SCSP workers when threaded wins."
  (saturn-vdp-thread-start)
  (saturn-scsp-thread-start)
  nil)

(defun saturn-units-sync ()
  "Drain all staged and in-flight SATURN-VDP and SATURN-SCSP work."
  (units-rest)
  (setq *vdp-async-dirty* 0
        *scsp-async-dirty* 0)
  nil)

(defun saturn-units-reset ()
  "Drain and reset SATURN-VDP and SATURN-SCSP :STREAM unit rings."
  (saturn-units-sync)
  (saturn-vdp-stream-reset)
  (saturn-scsp-stream-reset)
  nil)
