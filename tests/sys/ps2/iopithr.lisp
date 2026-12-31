;;;; iopithr.lisp - tests of IOP thread scheduling from interrupts, ready-queue rotation, per-thread I_CTRL, DelayThread minimum wait and thbase error codes, run by an IRX.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Five IRX scenarios (irx.lisp) covering:
;;;;  - P1a: iRotateThreadReadyQueue(40) inside an interrupt handler does not
;;;;    context-switch inside the handler; the handler finishes, *IOP-IN-INTR*
;;;;    returns to 0, IOP-INTR-END switches to the other same-priority thread,
;;;;    and a second interrupt rotates back;
;;;;  - P1b: iChangeThreadPriority inside an interrupt handler (raising a
;;;;    ready thread above the interrupted one, then lowering the interrupted
;;;;    thread below the ready one) completes the handler cleanly and switches
;;;;    at IOP-INTR-END;
;;;;  - P2: RotateThreadReadyQueue on a priority other than the caller's moves
;;;;    that queue's head to its tail without switching away from the caller;
;;;;  - P3: I_CTRL is saved and restored per thread (and on when idling):
;;;;    CpuSuspendIntr followed by DelayThread(200) wakes on the timer while
;;;;    preserving I_CTRL=0 for that thread; CpuSuspendIntr followed by
;;;;    WaitSema lets another thread run with I_CTRL=1 and receive an
;;;;    interrupt that signals the semaphore;
;;;;  - P4: DelayThread below 100 us waits at least the 100 us minimum (3686
;;;;    cycles), matching SetAlarm;
;;;;  - P5: KE_ILLEGAL_CONTEXT for non-i forms in an interrupt and i- forms
;;;;    outside one, KE_ILLEGAL_THID for iChangeThreadPriority with id 0, and
;;;;    KE_ILLEGAL_PRIORITY for RotateThreadReadyQueue / iRotateThreadReadyQueue
;;;;    above 126.

(in-package :sys.ps2)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defun iop-ram (a) (ram-read32 (+ +iop-flat+ a)))

(defun logc (ch) (list (list 'addiu 4 0 (char-code ch)) '(:call logc)))

(defparameter *ithr-imports*
  '((:import "intrman" #x0102 (4 RegisterIntrHandler) (6 EnableIntr) (17 CpuSuspendIntr) (18 CpuResumeIntr))
    (:import "thbase" #x0101 (4 CreateThread) (6 StartThread) (14 ChangeThreadPriority) (15 iChangeThreadPriority)
             (16 RotateThreadReadyQueue) (17 iRotateThreadReadyQueue) (20 GetThreadId) (33 DelayThread)
             (34 GetSystemTime))
    (:import "thsemap" #x0101 (4 CreateSema) (6 SignalSema) (7 iSignalSema) (8 WaitSema))))

(defun run-irx (items)
  (stage-reset)
  (iop-cpu-reset)
  (iop-kernel-reset)
  (setq *kern-log* 0)
  (multiple-value-bind (words relocs labels) (irx-assemble items)
    (let* ((v (make-irx words #() (* 4 (length words)) relocs "testI" #x0101))
           (id (iop-load-module #x100000 (put-file v #x100000)))
           (base (aref *iop-mod-base* 0)))
      (declare (ignorable id))
      (mem-write 8 #x180010 109) (mem-write 8 #x180011 0)
      (iop-start-module 1 #x180010 1 0 0)
      (values base labels))))

;; ---- P1a: iRotateThreadReadyQueue(40) inside an interrupt handler
(defparameter *p1-rotate-items*
  `(start
    (addiu 29 29 -32) (sw 31 28 29)
    (addiu 4 0 0) (addiu 5 0 40) (:call ChangeThreadPriority)
    (:call GetThreadId) (:store 2 t1)
    (:la 4 param2) (:call CreateThread) (:store 2 t2)
    (:load 4 t2) (addiu 5 0 0) (:call StartThread)
    (addiu 4 0 9) (addiu 5 0 1) (:la 6 h) (addiu 7 0 0) (:call RegisterIntrHandler)
    (addiu 4 0 9) (:call EnableIntr)
    l1 (:load 8 n1) (addiu 8 8 1) (:store 8 n1) (beq 0 0 l1) (sll 0 0 0)
    ent2 (:load 8 n2) (addiu 8 8 1) (:store 8 n2) (beq 0 0 ent2) (sll 0 0 0)
    h (addiu 29 29 -24) (sw 31 20 29)
    (:load 8 hin) (addiu 8 8 1) (:store 8 hin)
    (addiu 4 0 40) (:call iRotateThreadReadyQueue) (:store 2 r-irot)
    (:load 8 hout) (addiu 8 8 1) (:store 8 hout)
    (lw 31 20 29) (addiu 29 29 24) (jr 31) (addiu 2 0 1)
    ,@*ithr-imports*
    param2 #x02000000 0 (:ptr ent2) #x400 40
    t1 0 t2 0 n1 0 n2 0 hin 0 hout 0 r-irot -1))

;; ---- P1b: iChangeThreadPriority inside an interrupt handler (raise T2, then lower T2)
(defparameter *p1-change-items*
  `(start
    (addiu 29 29 -32) (sw 31 28 29)
    (addiu 4 0 0) (addiu 5 0 40) (:call ChangeThreadPriority)
    (:call GetThreadId) (:store 2 t1)
    (:la 4 param2) (:call CreateThread) (:store 2 t2)
    (:load 4 t2) (addiu 5 0 0) (:call StartThread)
    (addiu 4 0 9) (addiu 5 0 1) (:la 6 h) (addiu 7 0 0) (:call RegisterIntrHandler)
    (addiu 4 0 9) (:call EnableIntr)
    l1 (:load 8 n1) (addiu 8 8 1) (:store 8 n1) (beq 0 0 l1) (sll 0 0 0)
    ent2 (:load 8 n2) (addiu 8 8 1) (:store 8 n2) (beq 0 0 ent2) (sll 0 0 0)
    h (addiu 29 29 -24) (sw 31 20 29)
    (:load 8 hin) (addiu 8 8 1) (:store 8 hin)
    (addiu 9 0 1) (bne 8 9 h2) (sll 0 0 0)
    (:load 4 t2) (addiu 5 0 30) (:call iChangeThreadPriority) (:store 2 r-ichg1)
    (beq 0 0 hdone) (sll 0 0 0)
    h2
    (:load 4 t2) (addiu 5 0 50) (:call iChangeThreadPriority) (:store 2 r-ichg2)
    hdone
    (:load 8 hout) (addiu 8 8 1) (:store 8 hout)
    (lw 31 20 29) (addiu 29 29 24) (jr 31) (addiu 2 0 1)
    ,@*ithr-imports*
    param2 #x02000000 0 (:ptr ent2) #x400 40
    t1 0 t2 0 n1 0 n2 0 hin 0 hout 0 r-ichg1 -1 r-ichg2 -1))

;; ---- P2: RotateThreadReadyQueue on another priority (30 rotates 40 where T2, T3 wait)
(defparameter *p2-rotate-other-items*
  `(start
    (addiu 29 29 -32) (sw 31 28 29)
    (addiu 4 0 0) (addiu 5 0 30) (:call ChangeThreadPriority)
    (:la 4 param2) (:call CreateThread) (addu 4 2 0) (addiu 5 0 0) (:call StartThread)
    (:la 4 param3) (:call CreateThread) (addu 4 2 0) (addiu 5 0 0) (:call StartThread)
    (addiu 4 0 40) (:call RotateThreadReadyQueue) (:store 2 r-rot40)
    (addiu 4 0 50) (:call RotateThreadReadyQueue) (:store 2 r-rot50)
    ,@(logc #\S)
    (lw 31 28 29) (addiu 29 29 32) (jr 31) (addiu 2 0 0)
    ent2 (addiu 29 29 -24) (sw 31 20 29) ,@(logc #\2) (lw 31 20 29) (addiu 29 29 24) (jr 31) (sll 0 0 0)
    ent3 (addiu 29 29 -24) (sw 31 20 29) ,@(logc #\3) (lw 31 20 29) (addiu 29 29 24) (jr 31) (sll 0 0 0)
    logc (:load 8 logpos) (:la 9 logbuf) (addu 9 9 8) (sb 4 0 9) (addiu 8 8 1) (:store 8 logpos) (jr 31) (sll 0 0 0)
    ,@*ithr-imports*
    param2 #x02000000 0 (:ptr ent2) #x400 40
    param3 #x02000000 0 (:ptr ent3) #x400 40
    r-rot40 -1 r-rot50 -1 logpos 0 logbuf 0 0))

;; ---- P3a: CpuSuspendIntr + DelayThread(200) wakes while preserving thread's I_CTRL=0
(defparameter *p3-delay-items*
  `(start
    (addiu 29 29 -32) (sw 31 28 29)
    (:la 4 st1) (:call CpuSuspendIntr) (:store 2 r-susp1)
    (addiu 4 0 200) (:call DelayThread) (:store 2 r-delay)
    ;; still masked for this thread until CpuResumeIntr
    (:la 4 st2) (:call CpuSuspendIntr) (:store 2 r-susp2)
    (:load 4 st1) (:call CpuResumeIntr)
    (addiu 8 0 1) (:store 8 done)
    (lw 31 28 29) (addiu 29 29 32) (jr 31) (addiu 2 0 0)
    ,@*ithr-imports*
    st1 -1 st2 -1 r-susp1 -1 r-delay -1 r-susp2 -1 done 0))

;; ---- P3b: CpuSuspendIntr + WaitSema lets another thread run with I_CTRL=1 and receive IRQ
(defparameter *p3-sema-items*
  `(start
    (addiu 29 29 -32) (sw 31 28 29)
    (:la 4 semp) (:call CreateSema) (:store 2 semid)
    (addiu 4 0 9) (addiu 5 0 1) (:la 6 h) (addiu 7 0 0) (:call RegisterIntrHandler)
    (addiu 4 0 9) (:call EnableIntr)
    (:la 4 paramB) (:call CreateThread) (addu 4 2 0) (addiu 5 0 0) (:call StartThread)
    (:la 4 stA) (:call CpuSuspendIntr)
    (:load 4 semid) (:call WaitSema) (:store 2 r-wait)
    (:la 4 stA2) (:call CpuSuspendIntr) (:store 2 r-suspA2)
    (:load 4 stA) (:call CpuResumeIntr)
    (addiu 8 0 1) (:store 8 doneA)
    (lw 31 28 29) (addiu 29 29 32) (jr 31) (addiu 2 0 0)
    entB (addiu 29 29 -24) (sw 31 20 29)
    spinB (:load 8 bcount) (addiu 8 8 1) (:store 8 bcount)
    (:load 9 hfired) (beq 9 0 spinB) (sll 0 0 0)
    (lw 31 20 29) (addiu 29 29 24) (jr 31) (sll 0 0 0)
    h (addiu 29 29 -24) (sw 31 20 29)
    (addiu 8 0 1) (:store 8 hfired)
    (:load 4 semid) (:call iSignalSema)
    (lw 31 20 29) (addiu 29 29 24) (jr 31) (addiu 2 0 1)
    ,@*ithr-imports*
    semp 0 0 0 1
    paramB #x02000000 0 (:ptr entB) #x400 20
    semid 0 stA -1 stA2 -1 r-wait -1 r-suspA2 -1 doneA 0 bcount 0 hfired 0))

;; ---- P4 + P5: DelayThread < 100 us minimum wait, and error codes from thread and interrupt
(defparameter *p4-p5-items*
  `(start
    (addiu 29 29 -32) (sw 31 28 29)
    (:call GetThreadId) (:store 2 tid)
    ;; P4: DelayThread(10) and DelayThread(0) each wait at least 100 us (3686 cycles)
    (:la 4 t0) (:call GetSystemTime)
    (addiu 4 0 10) (:call DelayThread) (:store 2 r-d10)
    (:la 4 t1) (:call GetSystemTime)
    (addiu 4 0 0) (:call DelayThread) (:store 2 r-d0)
    (:la 4 t2) (:call GetSystemTime)
    ;; P5 from thread context
    (:load 4 tid) (addiu 5 0 40) (:call iChangeThreadPriority) (:store 2 r-ichg-thr)
    (addiu 4 0 40) (:call iRotateThreadReadyQueue) (:store 2 r-irot-thr)
    (addiu 4 0 127) (:call RotateThreadReadyQueue) (:store 2 r-rot-127)
    (addiu 4 0 -1) (:call RotateThreadReadyQueue) (:store 2 r-rot-neg)
    ;; P5 from interrupt context
    (addiu 4 0 9) (addiu 5 0 1) (:la 6 h) (addiu 7 0 0) (:call RegisterIntrHandler)
    (addiu 4 0 9) (:call EnableIntr)
    spin (:load 8 hran) (beq 8 0 spin) (sll 0 0 0)
    (lw 31 28 29) (addiu 29 29 32) (jr 31) (addiu 2 0 0)
    h (addiu 29 29 -24) (sw 31 20 29)
    (:load 4 tid) (addiu 5 0 40) (:call ChangeThreadPriority) (:store 2 r-chg-intr)
    (addiu 4 0 40) (:call RotateThreadReadyQueue) (:store 2 r-rot-intr)
    (addiu 4 0 0) (addiu 5 0 40) (:call iChangeThreadPriority) (:store 2 r-ichg-id0)
    (addiu 4 0 127) (:call iRotateThreadReadyQueue) (:store 2 r-irot-127)
    (addiu 8 0 1) (:store 8 hran)
    (lw 31 20 29) (addiu 29 29 24) (jr 31) (addiu 2 0 1)
    ,@*ithr-imports*
    tid 0 t0 0 0 t1 0 0 t2 0 0 r-d10 -1 r-d0 -1
    r-ichg-thr 0 r-irot-thr 0 r-rot-127 0 r-rot-neg 0
    r-chg-intr 0 r-rot-intr 0 r-ichg-id0 0 r-irot-127 0 hran 0))

(defun iopithr-main ()
  ;; ---- P1a: iRotateThreadReadyQueue in an interrupt handler
  (multiple-value-bind (base labels) (run-irx *p1-rotate-items*)
    (flet ((at (l) (iop-ram (+ base (irx-label labels l)))))
      (iop-run 3000)
      (check "P1a before irq: T1 runs, T2 has not run" (list (> (at 'n1) 0) (at 'n2)) '(t 0))
      (iop-intc-raise 9)
      (iop-run 50000)
      (let ((n1a (at 'n1)) (n2a (at 'n2)))
        (check "P1a after 1st irq: handler completes, *iop-in-intr* 0, T2 runs"
               (list (at 'r-irot) (at 'hin) (at 'hout) *iop-in-intr* *iop-cont-depth* (> n2a 0) (= *iop-cur* (at 't2)))
               '(0 1 1 0 0 t t))
        (iop-intc-raise 9)
        (iop-run 50000)
        (check "P1a after 2nd irq: handler runs again, T1 resumes"
               (list (at 'hin) (at 'hout) *iop-in-intr* *iop-cont-depth* (> (at 'n1) n1a) (= (at 'n2) n2a) (= *iop-cur* (at 't1)))
               '(2 2 0 0 t t t)))))

  ;; ---- P1b: iChangeThreadPriority in an interrupt handler
  (multiple-value-bind (base labels) (run-irx *p1-change-items*)
    (flet ((at (l) (iop-ram (+ base (irx-label labels l)))))
      (iop-run 3000)
      (iop-intc-raise 9)
      (iop-run 50000)
      (let ((n1a (at 'n1)) (n2a (at 'n2)))
        (check "P1b after 1st irq: iChange(T2,30) completes handler and switches to T2"
               (list (at 'r-ichg1) (at 'hin) (at 'hout) *iop-in-intr* *iop-cont-depth* (> n2a 0) (= *iop-cur* (at 't2)))
               '(0 1 1 0 0 t t))
        (iop-intc-raise 9)
        (iop-run 50000)
        (check "P1b after 2nd irq: iChange(T2,50) lowers running T2 and switches to T1"
               (list (at 'r-ichg2) (at 'hin) (at 'hout) *iop-in-intr* *iop-cont-depth* (> (at 'n1) n1a) (= (at 'n2) n2a) (= *iop-cur* (at 't1)))
               '(0 2 2 0 0 t t t)))))

  ;; ---- P2: RotateThreadReadyQueue on another priority
  (multiple-value-bind (base labels) (run-irx *p2-rotate-other-items*)
    (flet ((at (l) (iop-ram (+ base (irx-label labels l))))
           (text-at (l n) (coerce (loop for i below n collect (code-char (ram-read8 (+ +iop-flat+ base (irx-label labels l) i))))
                                  'string)))
      (iop-run 50000)
      (check "P2: RotateThreadReadyQueue(40) from prio 30 rotates queue 40 so T3 runs before T2 (S32)"
             (list (at 'r-rot40) (at 'r-rot50) (text-at 'logbuf (at 'logpos)))
             '(0 0 "S32"))))

  ;; ---- P3a: CpuSuspendIntr + DelayThread(200)
  (multiple-value-bind (base labels) (run-irx *p3-delay-items*)
    (flet ((at (l) (iop-ram (+ base (irx-label labels l)))))
      (iop-run 100000)
      (check "P3a: CpuSuspendIntr + DelayThread(200) wakes on timer, keeps I_CTRL=0 for thread, idle has I_CTRL=1"
             (list (at 'r-susp1) (at 'st1) (at 'r-delay) (at 'r-susp2) (at 'st2) (at 'done) *iop-ictrl* *iop-idle*)
             (list 0 1 0 (wrap 32 +ke-cpudi+) 0 1 1 1))))

  ;; ---- P3b: CpuSuspendIntr + WaitSema across another thread
  (multiple-value-bind (base labels) (run-irx *p3-sema-items*)
    (flet ((at (l) (iop-ram (+ base (irx-label labels l)))))
      (iop-run 3000)
      (check "P3b while A waits: B runs with I_CTRL=1" (list (> (at 'bcount) 0) *iop-ictrl*) '(t 1))
      (iop-intc-raise 9)
      (iop-run 10000)
      (check "P3b after irq signals sema: A wakes with its saved I_CTRL=0 and finishes"
             (list (at 'hfired) (at 'r-wait) (at 'r-suspA2) (at 'stA2) (at 'doneA) *iop-ictrl* *iop-idle*)
             (list 1 0 (wrap 32 +ke-cpudi+) 0 1 1 1))))

  ;; ---- P4 + P5: DelayThread minimum wait and error codes
  (multiple-value-bind (base labels) (run-irx *p4-p5-items*)
    (flet ((adr (l) (+ base (irx-label labels l)))
           (at (l) (iop-ram (+ base (irx-label labels l)))))
      (flet ((time-at (l) (logior (iop-ram (adr l)) (ash (iop-ram (+ (adr l) 4)) 32))))
        (iop-run 50000)
        (iop-intc-raise 9)
        (iop-run 10000)
        (let ((d10 (- (time-at 't1) (time-at 't0)))
              (d0 (- (time-at 't2) (time-at 't1))))
          (check "P4: DelayThread(10) and DelayThread(0) each wait at least 100 us (3686 cycles)"
                 (list (at 'r-d10) (at 'r-d0) (<= +iop-min-wait+ d10 3800) (<= +iop-min-wait+ d0 3800))
                 '(0 0 t t)))
        (check "P5 from thread: iChange/iRotate KE_ILLEGAL_CONTEXT; Rotate(127/-1) KE_ILLEGAL_PRIORITY"
               (list (at 'r-ichg-thr) (at 'r-irot-thr) (at 'r-rot-127) (at 'r-rot-neg))
               (mapcar (lambda (e) (wrap 32 e)) (list +ke-illegal-context+ +ke-illegal-context+
                                                      +ke-illegal-priority+ +ke-illegal-priority+)))
        (check "P5 from interrupt: Change/Rotate KE_ILLEGAL_CONTEXT; iChange(0) KE_ILLEGAL_THID; iRotate(127) KE_ILLEGAL_PRIORITY"
               (list (at 'hran) (at 'r-chg-intr) (at 'r-rot-intr) (at 'r-ichg-id0) (at 'r-irot-127))
               (list 1 (wrap 32 +ke-illegal-context+) (wrap 32 +ke-illegal-context+)
                     (wrap 32 +ke-illegal-thid+) (wrap 32 +ke-illegal-priority+))))))
  nil)

(iopithr-main)
