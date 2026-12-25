;;;; cpu.lisp - SuperH R2D-PLUS / SHIX SH-4 run loop and diagnostics.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.r2d)

(defconstant +cpu-go+ 0)
(defconstant +cpu-stop+ 1)
(defconstant +cpu-off+ 2)

(defun say-cpu ()
  (let ((c *cpu*))
    (say 0 "r2d: pc " (hex (sh-pc c) 8) " sr " (hex (sh-sr c) 8) " vbr " (hex (sh-vbr c) 8)
         " r0 " (hex (aref (sh-r c) 0) 8) " r15 " (hex (aref (sh-r c) 15) 8)
         " expevt " (hex (sh-expevt c) 4) " intevt " (hex (sh-intevt c) 4)))
  nil)

(defun cpu-run (until)
  "Step SH-4 CPU up to *TICKS* UNTIL -> +CPU-GO+, +CPU-STOP+, or +CPU-OFF+."
  (declare (type u64 until))
  (loop
    (when (>= *ticks* until) (return +cpu-go+))
    (when (/= *powoff* 0)
      (say 1 "r2d: FPGA power-off requested")
      (return +cpu-off+))
    (let* ((stop (min until (+ *ticks* +slice+)))
           (n (wrap 32 (- stop *ticks*)))
           (ran (isa.sh::sh4-run *cpu* n)))
      (declare (type u64 stop) (type u32 n ran))
      (setq *ticks* (+ *ticks* (max 1 ran))
            *insns* (+ *insns* ran))
      (tmu-tick (max 1 ran))
      (when (>= (sh-stop *cpu*) 2)
        (sh-report-stop *cpu*)
        (say-cpu)
        (return +cpu-stop+)))))
