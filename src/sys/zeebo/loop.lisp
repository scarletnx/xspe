;;;; loop.lisp - Zeebo ARM11 reset, BREW boot, step and 60 Hz frame loop.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.zeebo)

(defun zeebo-reset ()
  (sched-reset)
  (hw-reset)
  (bus-reset)
  (brew-reset)
  (dotimes (i 16) (setf (aref (arm-r *cpu*) i) 0))
  (setf (arm-pc *cpu*) +code-base+
        (arm-cpsr *cpu*) #x10                ; User mode, ARM state
        (arm-exc *cpu*) 0
        (arm-fpscr *cpu*) #x03C00000)
  (setq *entry-pc* +code-base+ *image-fmt* 0 *image-size* 0)
  nil)

(defun zeebo-boot ()
  "Install BREW vtables/trampolines and enter the loaded module with R0 = pIShell, R1 = classId."
  (brew-install-tables)
  (dotimes (i 16) (setf (aref (arm-r *cpu*) i) 0))
  (let* ((thumb (if (logbitp 0 *entry-pc*) 1 0))
         (pc (logand *entry-pc* #xFFFFFFFE)))
    (declare (type u8 thumb) (type u32 pc))
    (setf (aref (arm-r *cpu*) 0) +ishell-ptr+
          (aref (arm-r *cpu*) 1) *brew-class-id*
          (aref (arm-r *cpu*) 13) +stack-top+
          (aref (arm-r *cpu*) 14) (emit-trampoline 60 #x15) ; LR -> CloseApplet(0)
          (arm-pc *cpu*) pc
          (arm-cpsr *cpu*) (if (= thumb 1) #x30 #x10)
          (arm-exc *cpu*) 0))
  nil)

(defun zeebo-step ()
  "Execute one ARM11 instruction and dispatch any BREW SWI/SVC. Returns 0=ok, 2=exit, 3=fault."
  (when (/= *zeebo-stop* 0)
    (return-from zeebo-step *zeebo-stop*))
  (let ((pc (arm-pc *cpu*))
        (thumb (logbitp 5 (arm-cpsr *cpu*))))
    (declare (type u32 pc))
    (setf (arm-exc *cpu*) 0)
    (arm-step *cpu*)
    (setq *insns* (+ *insns* 1) *ticks* (+ *ticks* 1))
    (let ((exc (arm-exc *cpu*)))
      (declare (type u32 exc))
      (cond
        ((= exc 0) *zeebo-stop*)
        ;; SVC / SWI (+exc-syscall+ = 3)
        ((= exc 3)
         (let ((imm (if thumb
                        (zb-read8 pc)
                        (logand (zb-read32 pc) #xFFFFFF))))
           (declare (type u32 imm))
           (setf (arm-pc *cpu*) (wrap 32 (+ pc (if thumb 2 4)))
                 (arm-exc *cpu*) 0)
           (brew-svc *cpu* imm)
           *zeebo-stop*))
        (t
         (say 0 "zeebo: cpu exception " (udec exc) " at pc=" (hex pc 8))
         (setq *zeebo-stop* 3)
         3)))))

(defun zeebo-run-frame ()
  (let ((target *next-vblank*)
        (before-frames *frames*))
    (declare (type u64 target before-frames))
    (loop while (and (< *ticks* target) (= *zeebo-stop* 0)) do
      (when (and (> *insn-limit* 0) (>= *insns* *insn-limit*))
        (setq *zeebo-stop* 1)
        (return))
      (when (>= (zeebo-step) 2)
        (return)))
    (setq *next-vblank* (+ target +frame-ticks+))
    (when (and (= *frames* before-frames) (/= *zeebo-stop* 3))
      (setq *frames* (+ *frames* 1) *vblanks* (+ *vblanks* 1))
      (zeebo-present-frame)))
  *zeebo-stop*)

(defun zeebo-run ()
  (loop while (= *zeebo-stop* 0) do
    (when (and (> *frame-limit* 0) (>= *frames* *frame-limit*))
      (setq *zeebo-stop* 1)
      (return))
    (zeebo-run-frame))
  *zeebo-stop*)
