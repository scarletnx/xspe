;;;; clockwait.lisp - Horizon deterministic wait-turn proving for A64 CNTPCT_EL0 / CNTVCT_EL0 spin loops.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Verifies that OS-WAIT-TRY (src/os/horizon/kernel/waits.lisp, core/waitturn.lisp) counts remaining
;;;; turns in deterministic slices bit-for-bit identically to *IDLE-SKIP* = 0 across:
;;;;   1. Tight CNTPCT_EL0 deadline spin loop (mrs + cmp + b.lo + xzr no-op);
;;;;   2. CNTVCT_EL0 + yield + dmb ish + RAM-flag poll loop woken by a second sleeping thread.

(in-package :os.horizon.kernel)

(defconstant +code+ #x08000000)
(defconstant +code2+ #x08001000)
(defconstant +data+ #x08002000)
(defconstant +stk0+ #x08010000)
(defconstant +stk1+ #x08020000)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defun put-words (base words)
  (loop for w in words for i from 0 do (ww32 (+ base (* i 4)) w)))

(defmacro a64w (name &rest fields)
  (apply #'isa-encode 'isa.a64::a64 name
         (loop for (k v) on fields by #'cddr append (list k (eval v)))))

(defun snap-slot (slot)
  (let ((c (aref *k-cpu* slot)))
    (list (loop for i below 32 collect (aref (a64-x c) i))
          (a64-nzcv c) (a64-pc c) (a64-exc c)
          (clock-steps) (wr64 +data+) (wr64 (+ +data+ 8)))))

;;; ---- 1. Tight CNTPCT_EL0 deadline spin loop (+ MRS XZR, CNTPCT_EL0 no-op) --------------------------

(defun run-cntpct-spin (skip-p)
  (kernel-reset)
  (setq *idle-skip* (if skip-p 1 0))
  (vm-alloc-map +code+ #x3000)
  (vm-alloc-map (- +stk0+ #x4000) #x4000)
  (ww64 +data+ 0)
  (ww64 (+ +data+ 8) 0)
  ;; arg x0 = target ticks (25000 ticks @ 19.2 MHz ~= 1302 us ~= 130200 steps ~= 13 slices)
  ;;   mov x1, x0
  ;; loop:
  ;;   mrs xzr, cntpct_el0        ; XZR no-op: SP untouched
  ;;   mrs x0, cntpct_el0
  ;;   subs xzr, x0, x1
  ;;   b.lo loop
  ;;   movz x2, #42
  ;;   str x2, [x4]               ; *data = 42 (via +data+ in x4)
  ;;   svc #7                     ; ExitProcess
  (put-words +code+
    (list (a64w isa.a64::orr-log-shift-64 :rd 1 :rn 31 :rm 0 :shift 0 :imm6 0)
          (a64w isa.a64::mrs-cntpct-el0 :rt 31)
          (a64w isa.a64::mrs-cntpct-el0 :rt 0)
          (a64w isa.a64::subs-addsub-shift-64 :rd 31 :rn 0 :rm 1 :shift 0 :imm6 0)
          (a64w isa.a64::b-cond :cond 3 :imm19 (ldb (byte 19 0) -3))
          (a64w isa.a64::movz-64 :rd 2 :imm16 42 :hw 0)
          (a64w isa.a64::movz-64 :rd 4 :imm16 #x2000 :hw 0)
          (a64w isa.a64::movk-64 :rd 4 :imm16 #x0800 :hw 1)
          (a64w isa.a64::str-64-uimm :rt 2 :rn 4 :imm12 0)
          (a64w isa.a64::svc :imm16 #x07)))
  (kernel-boot +code+ 25000 +stk0+ 44 0)
  (let ((ran (kernel-run 500000)))
    (list ran *sched-stop* (snap-slot 0) *idle-skips* *idle-insns*)))

;;; ---- 2. CNTVCT_EL0 + yield + dmb + RAM-flag poll loop woken by a sleeping thread -------------------

(defun run-cntvct-ram-poll (skip-p)
  (kernel-reset)
  (setq *idle-skip* (if skip-p 1 0))
  (vm-alloc-map +code+ #x3000)
  (vm-alloc-map (- +stk0+ #x4000) #x4000)
  (vm-alloc-map (- +stk1+ #x4000) #x4000)
  (ww64 +data+ 0)
  (ww64 (+ +data+ 8) 0)
  ;; Thread 0: polls RAM flag at +data+ and reads CNTVCT_EL0 + yield + dmb ish until flag != 0, then stores tick at +data+8 and ExitProcess.
  (put-words +code+
    (list (a64w isa.a64::movz-64 :rd 4 :imm16 #x2000 :hw 0)
          (a64w isa.a64::movk-64 :rd 4 :imm16 #x0800 :hw 1)
          ;; loop (offset 8):
          (a64w isa.a64::mrs-cntvct-el0 :rt 5)
          (a64w isa.a64::yield)
          (a64w isa.a64::dmb :crm #b1011)
          (a64w isa.a64::ldr-64-uimm :rt 2 :rn 4 :imm12 0)
          (a64w isa.a64::cbz-64 :rt 2 :imm19 (ldb (byte 19 0) -4))
          (a64w isa.a64::str-64-uimm :rt 5 :rn 4 :imm12 1)
          (a64w isa.a64::svc :imm16 #x07)))
  ;; Thread 1 (higher priority 40, core 1): SleepThread(500000 ns = 500 us), then set *data = 99 and ExitThread.
  (put-words +code2+
    (list (a64w isa.a64::movz-64 :rd 0 :imm16 #xA120 :hw 0)
          (a64w isa.a64::movk-64 :rd 0 :imm16 #x0007 :hw 1)
          (a64w isa.a64::svc :imm16 #x0B)
          (a64w isa.a64::movz-64 :rd 4 :imm16 #x2000 :hw 0)
          (a64w isa.a64::movk-64 :rd 4 :imm16 #x0800 :hw 1)
          (a64w isa.a64::movz-64 :rd 2 :imm16 99 :hw 0)
          (a64w isa.a64::str-64-uimm :rt 2 :rn 4 :imm12 0)
          (a64w isa.a64::svc :imm16 #x0A)))
  (kernel-boot +code+ 0 +stk0+ 44 0)
  (let ((s1 (thread-new +code2+ 0 +stk1+ 40 1)))
    (thread-start s1))
  (let ((ran (kernel-run 500000)))
    (list ran *sched-stop* (snap-slot 0) *idle-skips* *idle-insns*)))

(let ((fast (run-cntpct-spin t))
      (slow (run-cntpct-spin nil)))
  (check "cntpct spin: identical state and step count" (subseq fast 0 3) (subseq slow 0 3))
  (check "cntpct spin: exited cleanly with *data=42 and SP kept"
         (list (second fast) (nth 5 (third fast)) (nth 31 (first (third fast))))
         (list sched-stop-exit 42 +stk0+))
  (check "cntpct spin: wait-turn counted turns"
         (list (> (fourth fast) 5) (> (fifth fast) 80000) (= (fourth slow) 0))
         '(t t t)))

(let ((fast (run-cntvct-ram-poll t))
      (slow (run-cntvct-ram-poll nil)))
  (check "cntvct+ram poll: identical state and step count" (subseq fast 0 3) (subseq slow 0 3))
  (check "cntvct+ram poll: woken by sleeping thread"
         (list (second fast) (nth 5 (third fast)) (> (nth 6 (third fast)) 0))
         (list sched-stop-exit 99 t))
  (check "cntvct+ram poll: wait-turn counted turns"
         (list (> (fourth fast) 2) (> (fifth fast) 30000) (= (fourth slow) 0))
         '(t t t)))

(format t "PASS~%")
