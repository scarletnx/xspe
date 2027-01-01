;; program R of tests/sys/ps3/lv2/lrwake.lisp lowered to C on host threads: an
;; SPU sleeps 2000 times until a PPU thread's stwcx. takes its reservation.
;; One store a sleep and no clock behind it: a wake that is lost leaves both
;; waiting, and no mark.
(in-package :sys.ps3.lv2)

(defvar *cpu* (make-ppu))
(declaim (type ppu *cpu*))

(defun os-unit-recheck (u)
  "without the clock of SPU-RECHECK-USEC: only the store ends the sleep"
  (declare (type (unsigned-byte 32) u))
  (if (and (< u spu-max) (spu-line-watch u) (spu-runnable-p u)) unit-recheck-ready 0))

(define-entry main "main" ()
  (show-word "the SPU's mark" (run-program-r *cpu* 2000 40000000000))
  (host-write-string "stop ")
  (host-write-dec *sched-stop*)
  (host-newline)
  (show-word "sleeps that a store ended" (if (> *spu-line-wakes* 0) 1 0)))
