;; program P of tests/sys/ps3/lv2/lrwake.lisp lowered to C on host threads: an SPU sleeps until another SPU's put, and
;; then its list of puts, takes its reservation, 2000 times each. One store a sleep and no clock behind it: a wake
;; that is lost, or that a put does not give, leaves the two waiting for each other, and no mark.
(in-package :sys.ps3.lv2)

(defvar *cpu* (make-ppu))
(declaim (type ppu *cpu*))

(defun os-unit-recheck (u)
  "without the clock of SPU-RECHECK-USEC: only the store ends the sleep"
  (declare (type (unsigned-byte 32) u))
  (if (and (< u spu-max) (spu-line-watch u) (spu-runnable-p u)) unit-recheck-ready 0))

(define-entry main "main" ()
  (dotimes (list 2)
    (host-write-string (if (= list 0) "a put: " "a list of puts: "))
    (show-word "the SPU's mark" (run-program-p *cpu* 2000 list 40000000000))
    (host-write-string "stop ")
    (host-write-dec *sched-stop*)
    (host-newline)
    (show-word "sleeps that a store ended" (if (> *spu-line-wakes* 0) 1 0))))
