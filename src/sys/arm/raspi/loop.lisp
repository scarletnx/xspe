;;;; loop.lisp - Raspberry Pi reset, A32/A64 stepping, system timer, and frame runner.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.arm.raspi)

(defconstant +slice-insns+ 400000)

(defun raspi-pc ()
  (with-machine-model (raspi)
    (feature-case
      (:a64 (isa.a64:a64-pc *cpu64*))
      (t (isa.a32:arm-pc *cpu32*)))))

(defun raspi-reset ()
  (gic-reset *gic*)
  (pl011-reset *uart0*)
  (gpio-reset *gpio*)
  (sdhci-attach *sdhci*)
  (sdhci-reset *sdhci* 1)
  (dev-reset *systmr*)
  (dev-reset *ic*)
  (dev-reset *aux*)
  (dev-reset *local*)
  (setq *insns* 0 *frames* 0 *cycles* 0 *stop* 0
        *mbox-resp* 0 *mbox-full* 0
        *mu-ier* 0 *mu-lcr* 0 *mu-mcr* 0 *mu-cntl* 3 *mu-baud* 0
        *st-cs* 0 *st-c0* 0 *st-c1* 0 *st-c2* 0 *st-c3* 0
        *ic-en1* 0 *ic-en2* 0 *ic-enb* 0 *ic-p1* 0 *ic-p2* 0 *ic-pb* 0)
  (with-machine-model (raspi)
    (feature-case
      (:a64
       (setf (isa.a64:a64-mpidr *cpu64*) #x80000000
             (isa.a64:a64-rvbar *cpu64*) *entry*
             (isa.a64:a64-irq *cpu64*) 0
             (isa.a64:a64-fiq *cpu64*) 0)
       (isa.a64:a64-reset *cpu64*))
      (t
       (dotimes (i 32) (setf (aref (isa.a32:arm-cp15 *cpu32*) i) 0))
       (setf (aref (isa.a32:arm-cp15 *cpu32*) isa.a32:+cp15-control+) #x00C50078
             (isa.a32:arm-vbase *cpu32*) 0
             (isa.a32:arm-halted *cpu32*) 0
             (isa.a32:arm-irq-line *cpu32*) 0
             (isa.a32:arm-fiq-line *cpu32*) 0)
       (isa.a32:arm-reset *cpu32*)
       (setf (isa.a32:arm-pc *cpu32*) (wrap 32 *entry*)
             (isa.a32:arm-npc *cpu32*) (wrap 32 *entry*)
             (isa.a32:arm-exc *cpu32*) 0))))
  nil)

(defun raspi-check-systmr (old-lo new-lo)
  (declare (type u32 old-lo new-lo))
  (when (and (/= *st-c1* 0) (< old-lo *st-c1*) (>= new-lo *st-c1*))
    (setq *st-cs* (logior *st-cs* 2)))
  (when (and (/= *st-c3* 0) (< old-lo *st-c3*) (>= new-lo *st-c3*))
    (setq *st-cs* (logior *st-cs* 8)))
  nil)

(defun raspi-step ()
  (with-machine-model (raspi)
    (feature-case
      (:a64
       (isa.a64:a64-step *cpu64*)
       (when (/= (isa.a64:a64-exc *cpu64*) 0)
         (say 0 "raspi: A64 refusal " (udec (isa.a64:a64-refused *cpu64*))
              " at " (hex (isa.a64:a64-pc *cpu64*) 16))
         (setq *stop* 2)))
      (t
       (isa.a32:arm-step *cpu32*)
       (unless (= (isa.a32:arm-exc *cpu32*) 0)
         (when (= (isa.a32:arm-take-exception *cpu32*) 0)
           (say 0 "raspi: unpredictable instruction at " (hex (isa.a32:arm-pc *cpu32*) 8))
           (setq *stop* 2))))))
  (setq *insns* (+ *insns* 1)
        *cycles* (+ *cycles* 1))
  nil)

(defun raspi-run-frame (max-insns)
  (declare (type u64 max-insns))
  (let ((budget +slice-insns+))
    (declare (type u32 budget))
    (when (and (> max-insns 0) (< max-insns budget))
      (setq budget (wrap 32 max-insns)))
    (dotimes (i budget)
      (when (/= *stop* 0) (return))
      (raspi-step)
      (when (= (logand i #x3FF) #x3FF)
        (let ((new-lo (ldb (byte 32 0) *cycles*)))
          (declare (type u32 new-lo))
          (raspi-check-systmr (wrap 32 (- new-lo 1024)) new-lo)
          (raspi-sync-irqs))))
    (raspi-sync-irqs)
    (setq *frames* (+ *frames* 1)))
  nil)
