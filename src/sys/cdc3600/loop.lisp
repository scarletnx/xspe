;;;; loop.lisp - CDC 3600 reset, step (with concurrent 18-bit data channel ticks) and run loop.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.cdc3600)

(defun c3600-power-on (&optional (clear-core 1) (start 0) (keys 1) (bank 0))
  "reset the CDC 3600 processor, 262K core (if CLEAR-CORE=1), OB/IB banks, storage protect and data channels"
  (declare (type u8 clear-core keys bank) (type u32 start))
  (setq *insns* 0 *slices* 0 *insn-limit* 0 *slice-limit* 0 *c3600-stop* 0 *slice-done* 0)
  (when (= clear-core 1)
    (dotimes (i +mwords+)
      (mem-write 64 (* i 8) 0 :be)))
  (c3600-io-reset)
  (let ((cpu *cpu*)
        (b (logand bank 7)))
    (declare (type cdc48 cpu) (type u8 b))
    (setf (aref (isa.cdc48::cdc48-r cpu) 0) 0
          (aref (isa.cdc48::cdc48-r cpu) 1) 0)
    (dotimes (i 8) (setf (aref (cdc48-b cpu) i) 0))
    (setf (cdc48-ob cpu) b
          (cdc48-ib cpu) b
          (cdc48-protect cpu) 0
          (cdc48-bounds-lo cpu) 0
          (cdc48-bounds-hi cpu) +mwords+
          (cdc48-fault cpu) 0
          (cdc48-keys cpu) keys
          (cdc48-refused cpu) 0
          (cdc48-clock cpu) 0)
    (isa.cdc48::cdc3600-start cpu start))
  nil)

(defun c3600-step (cpu)
  "execute one 24-bit instruction half from bank IB and advance active 18-bit data channels"
  (declare (type cdc48 cpu))
  (isa.cdc48::cdc3600-step cpu)
  (setq *insns* (wrap 64 (+ *insns* 1)))
  (c3600-tick-channels)
  nil)

(defun c3600-run (max-steps)
  "run up to MAX-STEPS instructions until stop, fault, refusal, or limit -> steps executed"
  (declare (type u32 max-steps))
  (let ((cpu *cpu*) (n 0))
    (declare (type cdc48 cpu) (type u32 n))
    (setq *c3600-stop* 0 *slice-done* 0)
    (run-until-frame-end (*c3600-stop* *slice-done* *insns* *insn-limit* *slices* *slice-limit*)
        (cond ((/= (cdc48-exc cpu) 0)
               (setq *c3600-stop* 3)
               (return))
              ((/= (cdc48-stop cpu) +stop-run+)
               (setq *c3600-stop* 2)
               (return))
              ((>= n max-steps)
               (setq *slice-done* 1))
              (t
               (c3600-step cpu)
               (setq n (+ n 1)))))
    n))
