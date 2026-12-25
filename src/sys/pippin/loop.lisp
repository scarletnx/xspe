;;;; loop.lisp - Apple Bandai Pippin scanline loop, TAOS/AWACS ticking & PPC603 run loop.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.pippin)

(defun scanline-event ()
  (with-machine-model (pippin)
    (let ((total-lines (model-value :lines-per-frame)))
      (declare (type u32 total-lines))
      (awacs-tick-line)
      (setq *scanline* (+ *scanline* 1))
      (when (>= *scanline* total-lines)
        (setq *scanline* 0
              *frames* (wrap 64 (+ *frames* 1))
              *frame-done* 1)
        (taos-irq-raise +irq-vblank+)
        (io-tick-frame)
        (pippin-frame))
      (sched-in ev-scanline +line-cycles+)))
  nil)

(defun run-event (slot)
  (declare (type u8 slot) (ignore slot))
  (scanline-event)
  nil)

(defun pippin-step (cpu)
  (declare (type ppu cpu))
  (when (/= (taos-irq-pending-p) 0)
    (ppc-interrupt cpu #x500))
  (ppu-step cpu)
  (setq *insns* (wrap 64 (+ *insns* 1)))
  (pip-cycles 1)
  (when (/= (ppu-exc cpu) 0)
    (ppc-take-exception cpu))
  nil)

(defun pippin-run ()
  "Run until a frame ends or a limit is reached."
  (let ((cpu *cpu*))
    (declare (type ppu cpu))
    (run-until-frame-end (*pip-stop* *frame-done* *insns* *insn-limit* *frames* *frame-limit*)
        (pippin-step cpu)))
  nil)
