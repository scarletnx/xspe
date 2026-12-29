;; program R of tests/sys/ps3/lv2/lrwake.lisp lowered to C on host threads: an
;; SPU waits 2000 times until a PPU thread's stwcx. takes its reservation.
;; It must reach its mark. First on a host that can't spin, so that each wait
;; is a sleep, and stores must have ended sleeps; then by this host's plan,
;; and waits must have ended in the turn (each count's value is the run's:
;; only that there were some is printed).
(in-package :sys.ps3.lv2)

(defvar *cpu* (make-ppu))
(declaim (type ppu *cpu*))

(define-entry main "main" ()
  (sched-conc-ensure-init)
  (let ((turn (ccrt-spin-turn-ns *sched-conc-table*)) (n 0))
    (declare (type (unsigned-byte 32) turn) (type (unsigned-byte 64) n))
    (setf (ccrt-spin-turn-ns *sched-conc-table*) 0)
    (show-word "the SPU's mark" (run-program-r *cpu* 2000 40000000000))
    (host-write-string "stop ")
    (host-write-dec *sched-stop*)
    (host-newline)
    (show-word "sleeps that a store ended" (if (> *spu-line-wakes* 0) 1 0))
    (dotimes (i spu-max) (setq n (+ n (aref *spu-lingers* i))))
    (show-word "waits in the turn" (if (> n 0) 1 0))
    (setf (ccrt-spin-turn-ns *sched-conc-table*) turn)
    (show-word "the SPU's mark" (run-program-r *cpu* 2000 40000000000))
    (setq n 0)
    (dotimes (i spu-max) (setq n (+ n (aref *spu-linger-ends* i))))
    (show-word "waits that ended in the turn" (if (> n 0) 1 0))))
