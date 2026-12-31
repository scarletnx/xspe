;;;; ccplex_wait.lisp - CCPLEX A57 wait-turn proving for CNTPCT_EL0 / CNTVCT_EL0 spin loops + CNTKCTL_EL1 traps.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.nx.ccplex)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+ #xFFFFFFFF)
(defconstant +sysctr+ #x700F0000)
(defconstant +prog+ #x40010000)
(defconstant +vec+ #x40011000)

(defun w32 (pa v) (soc-write32 pa v +all+))

(defmacro a64w (name &rest fields)
  (apply #'isa-encode 'isa.a64::a64 name
         (loop for (k v) on fields by #'cddr append (list k (eval v)))))

(defun boot-core0 (entry words &key (el 1) (cntkctl 0) (cntvoff 0) (rate 4))
  (setq *fmt-verbose* 0)
  (soc-reset)
  (ccplex-reset)
  (setq *ccplex-rate* rate)
  (w32 +sysctr+ 1)
  (loop for w in words for i from 0 do (w32 (+ entry (* i 4)) w))
  ;; Power on core 0 and release from reset at ENTRY
  (dolist (p '(0 15 14)) (w32 #x7000E430 (logior #x100 p)))
  (w32 #x60007040 1)
  (w32 #x6000C230 entry)
  (w32 #x6000C234 0)
  (w32 #x60006454 (logior 1 (ash 1 16) (ash 1 29)))
  ;; One step releases core 0, then place it at requested EL/state
  (ccplex-step)
  (let ((c (aref *ccplex* 0)))
    (setf (aref (a64-sr c) isa.a64::+sr-scr-el3+) #x401
          (aref (a64-sr c) isa.a64::+sr-hcr-el2+) (ash 1 31)
          (aref (a64-sr c) isa.a64::+sr-vbar-el1+) +vec+
          (aref (a64-sr c) isa.a64::+sr-cntkctl-el1+) cntkctl
          (aref (a64-sr c) isa.a64::+sr-cntvoff-el2+) cntvoff
          (a64-pc c) entry (a64-npc c) entry
          (a64-exc c) 0 (a64-wait c) 0
          (aref *ccplex-insns* 0) 0)
    (dotimes (i 32) (setf (aref (a64-x c) i) 0))
    (isa.a64::a64-set-pstate c (case el (0 #x3C0) (1 #x3C5) (t #x3CD)))
    (setf (aref (a64-x c) 31) #x40020000)
    (isa.a64::a64-tlb-flush c)
    c))

(defun snap-core0 ()
  (let ((c (aref *ccplex* 0)))
    (list (loop for i below 32 collect (aref (a64-x c) i))
          (a64-nzcv c) (a64-pc c) (a64-el c) (a64-wait c) (a64-exc c)
          (aref (a64-sr c) isa.a64::+sr-esr-el1+)
          (aref *ccplex-insns* 0) *soc-us* (soc-counter))))

;;; ---- 1. EL1 CNTPCT_EL0 polling loop ---------------------------------------------------------------

(defun run-el1-cntpct (skip-p)
  (let* ((prog (list (a64w isa.a64::movz-64 :rd 1 :imm16 200 :hw 0)
                     ;; loop (offset 4):
                     (a64w isa.a64::mrs-cntpct-el0 :rt 31)
                     (a64w isa.a64::mrs-cntpct-el0 :rt 0)
                     (a64w isa.a64::subs-addsub-shift-64 :rd 31 :rn 0 :rm 1 :shift 0 :imm6 0)
                     (a64w isa.a64::b-cond :cond 3 :imm19 (ldb (byte 19 0) -3))
                     (a64w isa.a64::movz-64 :rd 2 :imm16 77 :hw 0)
                     (a64w isa.a64::hint :crm 0 :op2 3)))
         (c (boot-core0 +prog+ prog :el 1 :rate 4)))
    (declare (ignore c))
    (setq *ccplex-idle-skip* (if skip-p 1 0))
    (dotimes (u 20)
      (ccplex-run (* 32 *ccplex-rate*))
      (soc-advance 1))
    (list (snap-core0) *ccplex-wait-skips* *ccplex-wait-insns*)))

;;; ---- 2. EL0 CNTVCT_EL0 polling loop with CNTKCTL_EL1.EL0VCTEN=1 and CNTVOFF_EL2=50 ----------------

(defun run-el0-cntvct (skip-p)
  (let* ((prog (list (a64w isa.a64::movz-64 :rd 1 :imm16 150 :hw 0)
                     ;; loop (offset 4):
                     (a64w isa.a64::mrs-cntvct-el0 :rt 0)
                     (a64w isa.a64::subs-addsub-shift-64 :rd 31 :rn 0 :rm 1 :shift 0 :imm6 0)
                     (a64w isa.a64::b-cond :cond 3 :imm19 (ldb (byte 19 0) -2))
                     (a64w isa.a64::movz-64 :rd 2 :imm16 88 :hw 0)
                     (a64w isa.a64::b-uncond :imm26 0)))
         (c (boot-core0 +prog+ prog :el 0 :cntkctl 2 :cntvoff 50 :rate 4)))
    (declare (ignore c))
    (setq *ccplex-idle-skip* (if skip-p 1 0))
    (dotimes (u 15)
      (ccplex-run (* 32 *ccplex-rate*))
      (soc-advance 1))
    (list (snap-core0) *ccplex-wait-skips* *ccplex-wait-insns*)))

;;; ---- 3. EL0 CNTPCT_EL0 with CNTKCTL_EL1=0 must trap to EL1 (EC #x18) and never skip ---------------

(defun run-el0-trap (skip-p)
  (let* ((prog (list (a64w isa.a64::mrs-cntpct-el0 :rt 0)
                     (a64w isa.a64::b-uncond :imm26 0)))
         (c (boot-core0 +prog+ prog :el 0 :cntkctl 0 :rate 4)))
    (declare (ignore c))
    ;; Place a WFI at the EL1 sync-from-lower-A64 vector (+vec+ + #x400)
    (w32 (+ +vec+ #x400) (a64w isa.a64::hint :crm 0 :op2 3))
    (setq *ccplex-idle-skip* (if skip-p 1 0))
    (ccplex-run 32)
    (list (snap-core0) *ccplex-wait-skips* *ccplex-wait-insns*)))

(let ((fast (run-el1-cntpct t))
      (slow (run-el1-cntpct nil)))
  (check "el1 cntpct spin: identical state" (first fast) (first slow))
  (check "el1 cntpct spin: exited loop with x2=77, SP kept, WFI"
         (list (nth 2 (first (first fast))) (nth 31 (first (first fast))) (nth 4 (first fast)))
         '(77 #x40020000 1))
  (check "el1 cntpct spin: wait-turn counted turns"
         (list (> (second fast) 3) (> (third fast) 500) (= (second slow) 0))
         '(t t t)))

(let ((fast (run-el0-cntvct t))
      (slow (run-el0-cntvct nil)))
  (check "el0 cntvct spin: identical state" (first fast) (first slow))
  (check "el0 cntvct spin: exited loop with x2=88 after cntvoff"
         (nth 2 (first (first fast))) 88)
  (check "el0 cntvct spin: wait-turn counted turns"
         (list (> (second fast) 3) (> (third fast) 500) (= (second slow) 0))
         '(t t t)))

(let ((fast (run-el0-trap t))
      (slow (run-el0-trap nil)))
  (check "el0 cntpct trap: identical state" (first fast) (first slow))
  (check "el0 cntpct trap: trapped to EL1 with EC #x18 and 0 skips"
         (list (nth 3 (first fast)) (ldb (byte 6 26) (nth 6 (first fast))) (second fast))
         '(1 #x18 0)))

(format t "PASS~%")
