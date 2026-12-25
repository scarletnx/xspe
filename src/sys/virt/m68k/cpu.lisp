;;;; cpu.lisp - m68k Virt MC68040 CPU boot and execution loop.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.virt.m68k)

(defun m68k-virt-boot ()
  (m68k-virt-reset)
  (let ((sp (- *ram-size* #x1000)))
    (declare (type u32 sp))
    ;; Reset vectors at 0x00000000: initial SSP and initial PC
    (when (= (mem-read 32 4 :be) 0)
      (mem-write 32 0 sp :be)
      (mem-write 32 4 *entry* :be))
    (m68k-reset *cpu* *entry* sp))
  (setq *insns* 0 *cycles* 0 *ticks* 0)
  nil)

(defun m68k-virt-run-slice (budget)
  (declare (type u32 budget))
  (let ((c *cpu*))
    (dotimes (i budget)
      (when (/= *stop-why* +stop-none+) (return))
      (isa.m68k::m68040-step c)
      (setq *insns* (+ *insns* 1) *cycles* (+ *cycles* 1) *ticks* (+ *ticks* 1))
      (when (= (logand *ticks* #xFFFF) 0)
        (goldfish-rtc-tick *rtc* 1000000)
        (m68k-sync-irqs))
      (let ((st (m68k-stop c)))
        (declare (type u8 st))
        (cond
          ((= st 0) nil)
          ((= st 1) nil) ; STOP waiting for interrupt
          ((= st 2)
           (say 0 "virt-m68k: MC68040 double bus fault at pc " (hex (m68k-pc c) 8))
           (setq *stop-why* +stop-fault+))
          (t
           (say 0 "virt-m68k: MC68040 stopped (" (udec st) ") at pc " (hex (m68k-pc c) 8))
           (setq *stop-why* +stop-fault+))))))
  (when (= *stop-why* +stop-reset+)
    (m68k-virt-boot))
  *stop-why*)
