;;;; arm9_wake.lisp - an ARM9 that waits for an interrupt wakes while the ARM11 runs in blocks.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.ctr.lle)

(declaim (type u32 *fail* *blocks*))
(defparameter *fail* 0)
(defparameter *blocks* 0 "the blocks of more than one instruction that ran")

(defun lle-arm11-block (cpu budget)
  "in the recompiler's place: a block of up to three instructions, as a loop that polls is"
  (declare (type arm cpu) (type u32 budget))
  (let ((n (min budget 3)))
    (declare (type u32 n))
    (dotimes (i n) (arm-step cpu))
    (when (> n 1) (setq *blocks* (+ *blocks* 1)))
    n))

(defun check (what got want)
  (declare (type u32 what got want))
  (unless (= got want)
    (say 0 "FAIL " (udec what) ": " (udec got) ", not " (udec want))
    (setq *fail* (+ *fail* 1)))
  nil)

(defun run-arm9-wake ()
  (lle-reset)
  (dotimes (i 64) (lle-write32 0 (+ #x20000000 (* 4 i)) #xE1A00000)) ; the ARM11: MOV R0,R0
  (lle-write32 0 #x20000100 #xEAFFFFBE)                              ; and back to the first
  (setf (arm-pc *arm11-0*) #x20000000
        (arm-pc *arm9*) #x20001000
        (arm-halted *arm9*) 1)
  (dotimes (i 20) (lle-step))
  (check 1 (arm-halted *arm9*) 1)                                    ; nothing asked: it sleeps on
  (check 2 (if (> *blocks* 0) 1 0) 1)                                ; and the ARM11 runs in blocks
  (setq *irq9-ie* 1)
  (lle-irq9 0)
  (dotimes (i 4) (lle-step))
  (check 3 (arm-halted *arm9*) 0)
  (say 0 "ctr_lle_arm9_wake: " (udec *fail*) " failures")
  *fail*)

(unless (= (run-arm9-wake) 0)
  (error "ctr_lle_arm9_wake failed"))
