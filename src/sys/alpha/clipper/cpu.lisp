;;;; cpu.lisp - Alpha Clipper EV67 run loop and diagnostics.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.clipper)

(defconstant +cpu-go+ 0)
(defconstant +cpu-stop+ 1)
(defconstant +cpu-halt+ 2)

(declaim (type u32 *intrs*))
(defparameter *intrs* 0)

(defun say-cpu ()
  (let ((c *cpu*))
    (say 0 "clipper: pc " (hex (alpha-pc c) 16) " palbr " (hex (alpha-palbr c) 16)
         " ps " (hex (alpha-ps c) 2) " ipl " (udec (alpha-ipl c))
         " r0 " (hex (aref (alpha-r c) 0) 16) " sp " (hex (aref (alpha-r c) 30) 16)))
  nil)

(defun cpu-run (until)
  "Step EV67 CPU up to *TICKS* UNTIL -> +CPU-GO+, +CPU-STOP+, or +CPU-HALT+."
  (declare (type u64 until))
  (loop
    (when (>= *ticks* until) (return +cpu-go+))
    (let* ((stop (min until (+ *ticks* +slice+)))
           (n (wrap 32 (- stop *ticks*)))
           (ran (if (= *pal-loaded* 1)
                    (isa.alpha::ev67-run-sys *cpu* n)
                    (isa.alpha::ev67-run *cpu* n))))
      (declare (type u64 stop) (type u32 n ran))
      (setq *ticks* (+ *ticks* (max 1 ran))
            *insns* (+ *insns* ran))
      (timers-sync)
      (when (>= (alpha-stop *cpu*) 2)
        (say 0 "clipper: EV67 stopped (stop=" (udec (alpha-stop *cpu*)) " refused=" (udec (alpha-refused *cpu*))
             ") at pc " (hex (alpha-pc *cpu*) 16))
        (say-cpu)
        (return +cpu-stop+))
      (when (and (= *pal-loaded* 0) (/= (alpha-exc *cpu*) 0))
        (if (and (= (alpha-exc *cpu*) +exc-call-pal+) (= (alpha-palfn *cpu*) 0))
            (progn
              (say 1 "clipper: CALL_PAL HALT at pc " (hex (alpha-pc *cpu*) 16))
              (return +cpu-halt+))
            (progn
              (say 0 "clipper: unhandled exception " (udec (alpha-exc *cpu*))
                   " (palfn=" (hex (alpha-palfn *cpu*) 2) ") without PALcode image (--bios) at pc "
                   (hex (alpha-pc *cpu*) 16))
              (say-cpu)
              (return +cpu-stop+)))))))
