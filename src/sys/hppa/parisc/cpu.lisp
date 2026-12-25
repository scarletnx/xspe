;;;; cpu.lisp - HP PA-RISC (B160L hppa32 / C3700 hppa64) run loop and interval timer.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.parisc)

(defconstant +cpu-go+ 0)
(defconstant +cpu-stop+ 1)
(defconstant +cpu-halt+ 2)

(declaim (type u32 *intrs*))
(defparameter *intrs* 0)

(defun say-cpu ()
  (let ((c *cpu*))
    (say 0 "parisc: iaoq " (hex (hppa-iaoq-f c) 16) "/" (hex (hppa-iaoq-b c) 16)
         " psw " (hex (hppa-psw c) 8)
         " r26 " (hex (aref (hppa-gr c) 26) 16) " sp " (hex (aref (hppa-gr c) 30) 16)))
  nil)

(defun cpu-run (until)
  "Step PA-RISC CPU (hppa32 on b160l, hppa64 on c3700) up to *TICKS* UNTIL."
  (declare (type u64 until))
  (with-machine-model (parisc)
    (loop
      (when (>= *ticks* until) (return +cpu-go+))
      (let* ((stop (min until (+ *ticks* +slice+)))
             (n (wrap 32 (- stop *ticks*)))
             (ran (feature-case
                    (:pa20 (isa.hppa::hppa64-run *cpu* n))
                    (t (isa.hppa::hppa32-run *cpu* n)))))
        (declare (type u64 stop) (type u32 n ran))
        (setq *ticks* (+ *ticks* (max 1 ran))
              *insns* (+ *insns* ran))
        ;; Advance PA-RISC CR16 Interval Timer
        (setf (aref (hppa-cr *cpu*) +cr-it+) (wrap 64 (+ (aref (hppa-cr *cpu*) +cr-it+) (max 1 ran))))
        (let ((st (hppa-stop *cpu*)))
          (declare (type u8 st))
          (cond
            ((= st 1)
             (say 1 "parisc: firmware HALT at " (hex (hppa-iaoq-f *cpu*) 16))
             (return +cpu-halt+))
            ((= st 2)
             (say 1 "parisc: firmware RESET")
             (parisc-reset))
            ((>= st 3)
             (say 0 "parisc: CPU refused (code " (udec (hppa-refused *cpu*)) ") at " (hex (hppa-iaoq-f *cpu*) 16))
             (say-cpu)
             (return +cpu-stop+))))
        (when (/= (hppa-exc *cpu*) 0)
          (say 0 "parisc: unhandled exception " (udec (hppa-exc *cpu*)) " at " (hex (hppa-iaoq-f *cpu*) 16))
          (say-cpu)
          (return +cpu-stop+))))))
