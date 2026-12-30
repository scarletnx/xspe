;;;; wordwait_unlocked.lisp - host-sched-signal and host-sched-broadcast trap without the machine lock.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sched)

(define-entry main "main" ()
  (host-sched-lock)
  (host-sched-signal 0)
  (host-sched-broadcast)
  (host-sched-unlock)
  (host-write-string "locked ok")
  (host-newline)
  (if (= (host-arg-byte 0 0) 98)       ; "broadcast"
      (host-sched-broadcast)
      (host-sched-signal 0))
  (host-write-string "FAIL: did not trap")
  (host-newline)
  nil)
