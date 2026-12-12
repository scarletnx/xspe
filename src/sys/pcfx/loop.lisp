;;;; loop.lisp - NEC PC-FX power-on reset, V810 IRQ delivery and run loop.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.pcfx)

(defun pcfx-reset ()
  "Reset PC-FX peripherals, video RAM, ICU, Timer and V810 CPU registers (preserving loaded RAM/BIOS)."
  (setq *cycles* 0 *insns* 0 *frames* 0 *scanline* 0 *line-cyc* 0 *pcfx-stop* 0 *frame-done* 0)
  (dotimes (i #x10000)
    (mem-write 8 (+ +vram0-base+ i) 0)
    (mem-write 8 (+ +vram1-base+ i) 0))
  (dotimes (i #x200)
    (mem-write 8 (+ +satb0-base+ i) 0)
    (mem-write 8 (+ +satb1-base+ i) 0))
  (dotimes (i #x1000)
    (mem-write 8 (+ +kram-base+ i) 0))
  (mem-reset)
  (vdc-reset)
  (let ((cpu *cpu*))
    (declare (type v810 cpu))
    (dotimes (i 32)
      (setf (aref (v810-r cpu) i) 0
            (aref (v810-sr cpu) i) 0))
    ;; V810 reset state ([V810UM] 3.3): PSW.ID=1, ECR=FFF0h, PC=*entry-pc*
    (setf (aref (v810-sr cpu) +sr-psw+) +psw-id+
          (aref (v810-sr cpu) +sr-ecr+) #x0000FFF0)
    (v810-reset-pc cpu *entry-pc*))
  nil)

(defun pcfx-power-on ()
  "Reset PC-FX hardware and start execution at *entry-pc*."
  (pcfx-reset)
  nil)

(defun pcfx-step (cpu)
  "Deliver pending ICU interrupts if enabled, execute one V810 step (or idle while HALTed), and tick clocks."
  (declare (type v810 cpu))
  (let ((lvl (pcfx-pending-irq-level)))
    (declare (type u8 lvl))
    (when (> lvl 0)
      (v810-interrupt cpu lvl)))
  (if (= (v810-exc cpu) +exc-halt+)
      (pcfx-tick-cycles 15)
      (progn
        (v810-step cpu)
        (setq *insns* (wrap 64 (+ *insns* 1)))
        (pcfx-tick-cycles 3)))
  nil)

(defun pcfx-run ()
  "Run until a frame ends or a limit/fault stops it."
  (let ((cpu *cpu*))
    (declare (type v810 cpu))
    (run-until-frame-end (*pcfx-stop* *frame-done* *insns* *insn-limit* *frames* *frame-limit*)
        (progn
          (pcfx-step cpu)
          (let ((exc (v810-exc cpu)))
            (declare (type u8 exc))
            (when (and (/= exc 0) (/= exc +exc-halt+))
              (setq *pcfx-stop* 2)
              (return)))))))
