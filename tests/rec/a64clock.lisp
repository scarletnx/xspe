;;;; a64clock.lisp - A64 MRS CNTPCT_EL0 / CNTVCT_EL0 native x86-64 lowering and differential test.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Verifies:
;;;;   1. MRS Xd, CNTPCT_EL0 and MRS Xd, CNTVCT_EL0 lower natively through DEFCALL A64-READ-COUNTER
;;;;      with zero interpreter fallbacks on MRS, invoking the redefined A64-COUNTER hook directly;
;;;;   2. MRS XZR, CNTPCT_EL0 and MRS XZR, CNTVCT_EL0 (Rt=31) are native no-ops that leave SP (X31)
;;;;      untouched and do not advance the counter;
;;;;   3. A clock-polling loop (MRS + CMP + B.LO) executes natively with zero MRS fallbacks and
;;;;      matches A64-RUN bit-for-bit;
;;;;   4. the call is told how many instructions its run has done before it (DEFCALL's :PLACE), over links and inside a
;;;;      block, and the interpreter says 0.

(in-package :rec)

(defconstant +org+ #x8000000)
(defconstant +brk-0+ #xD4200000)

(declaim (type a64 *a* *b*) (type u64 *mock-ticks*))
(defvar *a* (make-a64))
(defvar *b* (make-a64))
(defparameter *mock-ticks* 0)

;; Redefine the machine's A64-COUNTER hook: both interpreter and native A64-READ-COUNTER must call this.
(defun isa.a64::a64-counter (cpu)
  (declare (type a64 cpu) (ignore cpu))
  (setq *mock-ticks* (wrap 64 (+ *mock-ticks* 7)))
  *mock-ticks*)

;; the places that reads were told, in their order
(declaim (type (simple-array u32 (64)) *places*) (type u32 *nplaces*))
(defparameter *places* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *nplaces* 0)
(defun isa.a64::a64-counter-after (cpu steps)
  (declare (type a64 cpu) (type u32 steps))
  (when (< *nplaces* 64)
    (setf (aref *places* *nplaces*) steps)
    (setq *nplaces* (+ *nplaces* 1)))
  (isa.a64::a64-counter cpu))

(defun load-insn (off word)
  (declare (type u32 off word))
  (wmem-write 32 (+ +org+ off) word)
  nil)

(defun init-cpu (cpu)
  (declare (type a64 cpu))
  (dotimes (i 32) (setf (aref (a64-x cpu) i) 0))
  (setf (aref (a64-x cpu) 31) #x0000001312345670
        (a64-nzcv cpu) 0
        (a64-pc cpu) +org+
        (a64-npc cpu) 0
        (a64-exc cpu) 0)
  nil)

(defun regs-same-p ()
  (let ((ok (and (= (a64-pc *a*) (a64-pc *b*))
                 (= (a64-nzcv *a*) (a64-nzcv *b*))
                 (= (a64-exc *a*) (a64-exc *b*)))))
    (dotimes (i 32)
      (unless (= (aref (a64-x *a*) i) (aref (a64-x *b*) i))
        (setq ok nil)))
    ok))

(defun test-reads ()
  (rec-reset)
  (setq *rec-native* 0 *rec-fallback* 0)
  ;; mrs x0, cntpct_el0; mrs x1, cntvct_el0; mrs xzr, cntpct_el0; mrs xzr, cntvct_el0;
  ;; mrs x2, cntpct_el0; brk #0
  (load-insn 0  #xD53BE020)
  (load-insn 4  #xD53BE041)
  (load-insn 8  #xD53BE03F)
  (load-insn 12 #xD53BE05F)
  (load-insn 16 #xD53BE022)
  (load-insn 20 +brk-0+)
  (init-cpu *a*)
  (setq *mock-ticks* 100)
  (let ((na (a64-run *a* #xFFFFFFFFFFFFFFFF 20))
        (ta *mock-ticks*))
    (declare (type u32 na) (type u64 ta))
    (init-cpu *b*)
    (setq *mock-ticks* 100)
    (let ((nb (rec-run *b* #xFFFFFFFFFFFFFFFF 20))
          (tb *mock-ticks*))
      (declare (type u32 nb) (type u64 tb))
      (let ((ok (and (= na nb) (= ta tb) (= ta 121) (regs-same-p)
                     (= (aref (a64-x *b*) 0) 107)
                     (= (aref (a64-x *b*) 1) 114)
                     (= (aref (a64-x *b*) 2) 121)
                     (= (aref (a64-x *b*) 31) #x0000001312345670)
                     (= *rec-native* 5) (= *rec-fallback* 1))))
        (host-write-string "clock reads + xzr: ")
        (host-write-string (if ok "OK" "FAIL"))
        (host-newline)
        (if ok 1 0)))))

(defun test-loop ()
  (rec-reset)
  (setq *rec-native* 0 *rec-fallback* 0)
  ;; loop: mrs x0, cntpct_el0; add x3, x3, #1; subs xzr, x0, x1; b.lo -12; brk #0
  (load-insn 0  #xD53BE020)
  (load-insn 4  #x91000463)
  (load-insn 8  #xEB01001F)
  (load-insn 12 #x54FFFFA3)
  (load-insn 16 +brk-0+)
  (init-cpu *a*)
  (setf (aref (a64-x *a*) 1) 200)
  (setq *mock-ticks* 100)
  (let ((na (a64-run *a* #xFFFFFFFFFFFFFFFF 500))
        (ta *mock-ticks*))
    (declare (type u32 na) (type u64 ta))
    (init-cpu *b*)
    (setf (aref (a64-x *b*) 1) 200)
    (setq *mock-ticks* 100)
    (let ((nb (rec-run *b* #xFFFFFFFFFFFFFFFF 500))
          (tb *mock-ticks*))
      (declare (type u32 nb) (type u64 tb))
      (let ((ok (and (= na nb) (= ta tb) (regs-same-p)
                     (= (aref (a64-x *b*) 3) 15)
                     (= *rec-native* 4) (= *rec-fallback* 1))))
        (host-write-string "clock loop native: ")
        (host-write-string (if ok "OK" "FAIL"))
        (host-newline)
        (if ok 1 0)))))

(defun test-places ()
  (rec-reset)
  ;; loop: add x3, x3, #1; mrs x0, cntpct_el0; add x3, x3, #1; mrs x2, cntvct_el0; subs xzr, x0, x1; b.lo -20; brk #0
  (load-insn 0  #x91000463)
  (load-insn 4  #xD53BE020)
  (load-insn 8  #x91000463)
  (load-insn 12 #xD53BE042)
  (load-insn 16 #xEB01001F)
  (load-insn 20 #x54FFFF63)
  (load-insn 24 +brk-0+)
  (init-cpu *a*)
  (setf (aref (a64-x *a*) 1) 400)
  (setq *mock-ticks* 100 *nplaces* 0)
  (a64-run *a* #xFFFFFFFFFFFFFFFF 500)
  (let ((ok (= *nplaces* 44)) (linked 0))
    (declare (type u32 linked))
    (dotimes (i *nplaces*) (unless (= (aref *places* i) 0) (setq ok nil)))
    (init-cpu *b*)
    (setf (aref (a64-x *b*) 1) 400)
    (setq *mock-ticks* 100 *nplaces* 0)
    (rec-run *b* #xFFFFFFFFFFFFFFFF 500)
    (unless (and (= *nplaces* 44) (regs-same-p)) (setq ok nil))
    ;; the second read of a turn comes 2 after the first, and that of the next turn 6 after it, or 1 in a new run
    (loop for i from 0 below *nplaces* by 2 do
      (let ((at (aref *places* i)))
        (declare (type u32 at))
        (unless (= (aref *places* (+ i 1)) (+ at 2)) (setq ok nil))
        (cond ((= at 1) nil)
              ((and (> i 0) (= at (+ (aref *places* (- i 2)) 6))) (setq linked (+ linked 1)))
              (t (setq ok nil)))))
    (host-write-string "a read is told its place in the run: ")
    (host-write-string (if (and ok (> linked 10)) "OK" "FAIL"))
    (host-newline)
    (if (and ok (> linked 10)) 1 0)))

(define-entry main "main" ()
  (host-wmem-reserve 39)
  (let ((ok (+ (test-reads) (test-loop) (test-places))))
    (declare (type u32 ok))
    (if (= ok 3)
        (progn (host-write-string "PASS") (host-newline) 0)
        (progn (host-write-string "FAIL") (host-newline) 1))))

#-ctil (main)
