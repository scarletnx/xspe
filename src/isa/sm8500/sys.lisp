;;;; sys.lisp - Sharp SM8500 stack push/pop (8/16-bit SP) and vectored IRQ delivery.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Stack operations honour SYS bit 6 (8-bit SP in internal RAM page 0 vs 16-bit
;;;; full SP) [MAME sm8500.cpp]. Interrupts use IE0/IR0 (vectors 0..7) and
;;;; IE1/IR1 (vectors 8..15), gated by PS1 bit 0 (I: global interrupt enable).

(in-package :isa.sm8500)

;;; ---- Stack Operations --------------------------------------------------------------------------

(defun sm8500-push8 (cpu v)
  (declare (type sm8500 cpu) (type u8 v))
  (let ((sp (sm8500-sp cpu)))
    (declare (type u16 sp))
    (if (logbitp 6 (sm8500-sys cpu))
        (let ((spl (wrap 8 (- sp 1))))
          (declare (type u8 spl))
          (setf (sm8500-sp cpu) (logior (logand sp #xFF00) spl))
          (sm8500-wr8 spl v))
        (let ((nsp (wrap 16 (- sp 1))))
          (declare (type u16 nsp))
          (setf (sm8500-sp cpu) nsp)
          (sm8500-wr8 nsp v))))
  nil)

(defun sm8500-pop8 (cpu)
  (declare (type sm8500 cpu))
  (let ((sp (sm8500-sp cpu)))
    (declare (type u16 sp))
    (if (logbitp 6 (sm8500-sys cpu))
        (let* ((spl (wrap 8 sp))
               (v (sm8500-rd8 spl)))
          (declare (type u8 spl v))
          (setf (sm8500-sp cpu) (logior (logand sp #xFF00) (wrap 8 (+ spl 1))))
          v)
        (let ((v (sm8500-rd8 sp)))
          (declare (type u8 v))
          (setf (sm8500-sp cpu) (wrap 16 (+ sp 1)))
          v))))

(defun sm8500-push16 (cpu v)
  "Push 16-bit big-endian value V (low byte pushed first, high byte on top)."
  (declare (type sm8500 cpu) (type u16 v))
  (sm8500-push8 cpu (wrap 8 v))
  (sm8500-push8 cpu (wrap 8 (ash v -8)))
  nil)

(defun sm8500-pop16 (cpu)
  "Pop 16-bit big-endian value (high byte popped first, low byte second)."
  (declare (type sm8500 cpu))
  (let* ((hi (sm8500-pop8 cpu))
         (lo (sm8500-pop8 cpu)))
    (declare (type u8 hi lo))
    (logior (ash hi 8) lo)))

;;; ---- Interrupt Lines & Vectored Delivery -------------------------------------------------------

(defun sm8500-raise-irq (cpu irq)
  "Assert interrupt request line IRQ (0..7 -> IR0, 8..15 -> IR1)."
  (declare (type sm8500 cpu) (type u8 irq))
  (if (< irq 8)
      (setf (sm8500-ir0 cpu) (logior (sm8500-ir0 cpu) (wrap 8 (ash 1 irq))))
      (setf (sm8500-ir1 cpu) (logior (sm8500-ir1 cpu) (wrap 8 (ash 1 (- irq 8))))))
  nil)

(defun sm8500-clear-irq (cpu irq)
  "Clear interrupt request line IRQ (0..7 -> IR0, 8..15 -> IR1)."
  (declare (type sm8500 cpu) (type u8 irq))
  (if (< irq 8)
      (setf (sm8500-ir0 cpu) (logandc2 (sm8500-ir0 cpu) (wrap 8 (ash 1 irq))))
      (setf (sm8500-ir1 cpu) (logandc2 (sm8500-ir1 cpu) (wrap 8 (ash 1 (- irq 8))))))
  nil)

(defun sm8500-take-irq (cpu irq)
  "Deliver vectored interrupt IRQ: wake HALT/STOP, push PC & PS1, clear I, jump to vector [MAME]."
  (declare (type sm8500 cpu) (type u8 irq))
  (setf (sm8500-halt cpu) +halt-run+)
  (sm8500-clear-irq cpu irq)
  (sm8500-push16 cpu (sm8500-pc cpu))
  (sm8500-push8 cpu (sm8500-ps1 cpu))
  (setf (sm8500-ps1 cpu) (logandc2 (sm8500-ps1 cpu) +flag-i+))
  ;; Interrupt vector table at 1000h + (irq * 2) on SM8521 / 0002h + (irq * 2) *(unverified)*
  (let* ((vaddr (wrap 16 (+ #x1002 (* irq 2))))
         (target (sm8500-rd16 vaddr)))
    (declare (type u16 vaddr target))
    (setf (sm8500-pc cpu) target
          (sm8500-npc cpu) target))
  (sm8500-add-cycles cpu 14)
  nil)

(defun sm8500-check-irqs (cpu)
  "Poll IE0/IR0 and IE1/IR1 when PS1.I = 1; returns 1 if an interrupt was taken."
  (declare (type sm8500 cpu))
  (when (= (logand (sm8500-ps1 cpu) +flag-i+) 0)
    (return-from sm8500-check-irqs 0))
  (let ((p0 (logand (sm8500-ie0 cpu) (sm8500-ir0 cpu)))
        (p1 (logand (sm8500-ie1 cpu) (sm8500-ir1 cpu))))
    (declare (type u8 p0 p1))
    (when (/= p0 0)
      (dotimes (i 8)
        (when (logbitp i p0)
          (sm8500-take-irq cpu i)
          (return-from sm8500-check-irqs 1))))
    (when (/= p1 0)
      (dotimes (i 8)
        (when (logbitp i p1)
          (sm8500-take-irq cpu (+ i 8))
          (return-from sm8500-check-irqs 1)))))
  0)
