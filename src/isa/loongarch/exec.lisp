;;;; exec.lisp - LoongArch decoder, executor, single-step and run loop.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; LA-STEP is one instruction and 1 tick of the stable counter. In a user-level
;;;; build an exception stays in LOONGARCH-EXC for the caller, with the pc after
;;;; the instruction. In a system build the CPU takes it, or a pending interrupt,
;;;; itself (exc.lisp), and an idle CPU only counts.

(in-package :isa.loongarch)

(defun la-illegal (cpu insn)
  (declare (type loongarch cpu) (type (unsigned-byte 32) insn) (ignore insn))
  (with-isa (loongarch) (block la-sem (raise :illegal))))

(define-decoder la-decode loongarch)
(define-executor la-exec loongarch :illegal la-illegal)
(define-index-executor la-exec-index loongarch :illegal la-illegal)

(defmacro define-la-step ()
  (if *la-sys-on*
      '(defun la-step (cpu)
         "Take a pending interrupt, or execute one instruction and take its exception."
         (declare (type loongarch cpu))
         (cond ((la-irq-p cpu)
                (setf (loongarch-halted cpu) 0)
                (la-enter cpu +exc-int+))
               ((and (= (loongarch-halted cpu) 1) (= (la-irq-pending cpu) 0)) nil)
               (t (setf (loongarch-halted cpu) 0)
                  (let* ((pc (loongarch-pc cpu)) (word (la-fetch cpu pc)))
                    (declare (type (unsigned-byte 64) pc) (type (unsigned-byte 32) word))
                    (when (= (loongarch-exc cpu) +exc-none+)
                      (setf (loongarch-insn cpu) word
                            (loongarch-npc cpu) (wrap 64 (+ pc 4)))
                      (la-exec cpu word))
                    (let ((exc (loongarch-exc cpu)))
                      (declare (type (unsigned-byte 32) exc))
                      (cond ((= exc +exc-none+) (setf (loongarch-pc cpu) (loongarch-npc cpu)))
                            ((= exc +exc-idle+)
                             (setf (loongarch-exc cpu) +exc-none+
                                   (loongarch-halted cpu) 1
                                   (loongarch-pc cpu) (loongarch-npc cpu)))
                            (t (la-enter cpu exc)))))))
         (la-clock cpu 1)
         nil)
      '(defun la-step (cpu)
         "Fetch, decode and execute one 32-bit little-endian LoongArch instruction at PC."
         (declare (type loongarch cpu))
         (with-isa (loongarch)
           (let* ((pc (loongarch-pc cpu))
                  (word (mem 32 pc)))
             (setf (loongarch-npc cpu) (la-addr (+ pc 4)))
             (la-exec cpu word)
             (setf (loongarch-pc cpu) (loongarch-npc cpu))
             (setf (loongarch-timer cpu) (wrap 64 (+ (loongarch-timer cpu) 1)))
             nil)))))

(define-la-step)

;; a system build's CPU runs on through its exceptions: a machine calls LA-STEP
(define-isa-run-loop la-run :state loongarch :step la-step :while (= (loongarch-exc cpu) +exc-none+))
