;;;; spuclock.lisp - SPU blocks that ask for the time or the events, where the clock is the system's.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The kit has LV2 (ppclv2.lisp), so the clock is LV2's (src/rec/spu.lisp, *SPU-REC-CLOCK*): here a count of the times
;;;; that it was read. It says the same in a run of blocks as after it, so a loop that polls it stays in one run once its
;;;; links are there, as does one that changes the event mask with interrupts off. With them on, the block that lets a
;;;; waiting event through is the run's last: the handler gets the SPU after it, as in the interpreter.
(in-package :rec)

(defun lv2-syscall (cpu) (declare (type ppu cpu) (ignore cpu)) nil)
(defun hle-trap (cpu index) (declare (type ppu cpu) (ignore cpu index)) nil)

(declaim (type u64 *ticks*))
(defparameter *ticks* 0 "the system's clock: a tick each time that it is read")
(defun isa.spu:spu-timebase (cpu)
  (declare (type isa.spu:spu cpu) (ignore cpu))
  (setq *ticks* (wrap 64 (+ *ticks* 1))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun sublis-spu (x)
    (cond ((and x (symbolp x) (not (keywordp x))) (intern (symbol-name x) :isa.spu))
          ((consp x) (cons (sublis-spu (car x)) (sublis-spu (cdr x))))
          (t x))))

(defparameter *ref* (isa.spu:make-spu))
(defparameter *rec* (isa.spu:make-spu))

(defmacro put-program (origin &rest program)
  (let ((w (isa.spu:spu-assemble (sublis-spu program) :origin origin)))
    `(progn ,@(loop for x in w for k from 0
                    append `((isa.spu:spu-ls-store *ref* ,(+ origin (* 4 k)) 4 ,x)
                             (isa.spu:spu-ls-store *rec* ,(+ origin (* 4 k)) 4 ,x)))
            (lcode-wrote 0 ,origin ,(* 4 (length w))))))

(defun run-case (label pc events)
  "the program at PC with EVENTS waiting, by the interpreter and by blocks, each from the clock's tick 0"
  (declare (type u32 pc events))
  (isa.spu:spu-start *ref* pc)
  (isa.spu:spu-start *rec* pc)
  (setf (isa.spu:spu-event-stat *ref*) events (isa.spu:spu-event-stat *rec*) events
        (isa.spu:spu-event-mask *ref*) 0 (isa.spu:spu-event-mask *rec*) 0
        (isa.spu:spu-ie *ref*) 0 (isa.spu:spu-ie *rec*) 0)
  (let ((e0 (lcode-entered)) (rref 0) (rrec 0))
    (declare (type u64 e0 rref rrec))
    (setq *ticks* 0)
    (setq rref (isa.spu:spu-run *ref* 1000))
    (setq *ticks* 0)
    (setq rrec (spu-rec-run *rec* 0 1000))
    (host-write-string label)
    (host-write-string ": ran ") (host-write-udec rrec)
    (host-write-string " r4 ") (host-write-udec (ldb (byte 32 96) (aref (isa.spu:spu-gpr *rec*) 4)))
    (host-write-string " entered ") (host-write-udec (- (lcode-entered) e0))
    (host-write-string (if (and (= rref rrec) (spu-mirror-same *rec* *ref*)) " same" " DIFF"))
    (host-newline))
  nil)

(define-entry main "main" ()
  (lcode-wrote 0 0 #x40000)
  ;; the handler
  (put-program 0 (ai 4 4 100) (stop #x10))
  ;; the decrementer from 20, read until it is 5
  (put-program #x100
    (il 4 0) (il 2 20) (wrch 7 2)
    poll
    (rdch 5 8) (ai 4 4 1) (cgti 6 5 5) (brnz 6 poll)
    (stop #x11))
  (run-case "the decrementer, first" #x100 0)
  (run-case "the decrementer" #x100 0)
  ;; five turns of the mask, the event acknowledged and counted, interrupts off
  (put-program #x200
    (il 4 0) (il 3 5) (il 1 2)
    turn
    (wrch 1 1) (rchcnt 5 0) (a 4 4 5) (wrch 2 1) (rchcnt 5 0) (a 4 4 5)
    (ai 3 3 -1) (brnz 3 turn)
    (stop #x12))
  (run-case "the events, first" #x200 2)
  (run-case "the events" #x200 2)
  ;; interrupts on, the mask then lets a waiting event through: the handler before the next instruction
  (put-program #x300
    (il 4 0) (il 1 2) (ila 6 on) (bi 6 :rb 16)
    on
    (wrch 1 1) (ai 4 4 1) (ai 4 4 1)
    (stop #x13))
  (run-case "interrupts on, no event" #x300 0)
  (run-case "interrupts on, no event, again" #x300 0)
  (run-case "interrupts on, an event" #x300 2)
  0)

#-ctil (main)
