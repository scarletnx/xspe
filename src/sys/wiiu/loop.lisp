;;;; loop.lisp - Wii U reset, Cafe OS HLE syscall dispatch and Espresso run loop.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wiiu)

(defconstant +exc-syscall-code+ 4)

(defun vsync-event ()
  "Periodic 60 Hz TV VSync event: updates VBL count, schedules next VSync and runs frame hook."
  (latte-raise-vsync)
  (sched-in ev-vsync +frame-cycles+)
  (setq *frames* (+ *frames* 1))
  (wiiu-frame)
  (when (and (> *frame-limit* 0) (>= *frames* *frame-limit*))
    (setq *wiiu-stop* 1))
  nil)

(defun run-event (slot)
  (declare (type u8 slot))
  (case slot
    (0 (vsync-event))
    (t (dec-event)))
  nil)

(defun wiiu-reset ()
  "Power-on reset of all three Espresso cores, Latte/Hollywood MMIO, bus, Cafe OS HLE and scheduler."
  (setq *now* 0 *insns* 0 *frames* 0 *wiiu-stop* 0 *exit-code* 0 *dec-pending* 0)
  (sched-reset)
  (bus-reset)
  (latte-reset)
  (cafe-reset)
  (init-espresso-core *core0* 0)
  (init-espresso-core *core1* 1)
  (init-espresso-core *core2* 2)
  (wiiu-select-core 1)
  (sched-in ev-vsync +frame-cycles+)
  nil)

(defun wiiu-take-interrupt (cpu)
  "Deliver pending external (Latte) or decrementer interrupt when MSR[EE] is set -> 1, else 0."
  (declare (type ppu cpu))
  (cond ((= (ldb (byte 1 15) (ppu-msr cpu)) 0) 0)
        ((and (/= (latte-irq-pending-p) 0) (/= (wiiu-read32 #x00000500) 0))
         (ppc-interrupt cpu #x500))
        ((and (= *dec-pending* 1) (/= (wiiu-read32 #x00000900) 0))
         (setq *dec-pending* 0)
         (ppc-interrupt cpu #x900))
        (t 0)))

(defun wiiu-handle-exception (cpu)
  "Handle Espresso exception: intercept Cafe OS HLE thunks on +exc-syscall+, else deliver vector."
  (declare (type ppu cpu))
  (let ((exc (ppu-exc cpu))
        (pc (wrap 32 (ppu-pc cpu))))
    (declare (type u8 exc) (type u32 pc))
    (cond ((= exc 0) nil)
          ((and (= exc +exc-syscall-code+)
                (>= pc +hle-thunk-base+)
                (< pc (+ +hle-thunk-base+ +hle-thunk-size+)))
           (let ((id (ash (- pc +hle-thunk-base+) -3)))
             (declare (type u32 id))
             (setf (ppu-exc cpu) 0
                   (ppu-pc cpu) (wrap 32 (+ pc 4))
                   (ppu-npc cpu) (wrap 32 (+ pc 4)))
             (cafe-dispatch cpu id)))
          ((and (= exc +exc-syscall-code+)
                (= (wiiu-read32 #x00000C00) 0))
           ;; Direct HLE syscall convention: r0 holds Cafe OS function ID
           (let ((id (wrap 32 (aref (ppu-gpr cpu) 0))))
             (declare (type u32 id))
             (setf (ppu-exc cpu) 0
                   (ppu-pc cpu) (wrap 32 (+ pc 4))
                   (ppu-npc cpu) (wrap 32 (+ pc 4)))
             (cafe-dispatch cpu id)))
          (t
           (ppc-take-exception cpu))))
  nil)

(defun wiiu-run ()
  "Run Espresso until *frame-limit*, *insn-limit*, guest exit (*wiiu-stop*=2) or fault (*wiiu-stop*=3)."
  (let ((cpi *cpi*))
    (declare (type u32 cpi))
    (loop
      (when (/= *wiiu-stop* 0) (return))
      (let ((cpu (cur-cpu)))
        (declare (type ppu cpu))
        (when (= (wiiu-take-interrupt cpu) 0)
          (ppu-step cpu)
          (wiiu-handle-exception cpu))
        (setq *insns* (+ *insns* 1)
              *now* (+ *now* cpi))
        (when (and (> *insn-limit* 0) (>= *insns* *insn-limit*))
          (setq *wiiu-stop* 1))
        (when (>= *now* *next-event*)
          (run-events)))))
  nil)
