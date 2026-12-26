;;;; cpu.lisp - the CPU: Orbis's thunks on the shared x86-64 CPU (src/sys/x64), the main thread.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The CPU is the shared x86-64 area's (src/sys/x64/cpu.lisp, SYS.X64):
;;;; one x86 state (*CPU*), interpreted; CPU-RUN, the thunks (+THUNK-BASE+'s
;;;; range, params.lisp), GUEST-CALL with four integer arguments in the
;;;; System V registers (*X64-ABI* :sysv-x86-64, package.lisp). Here: what is
;;;; Orbis's: THUNK-CALL, SYS.X64's hook (an HLE function by its index,
;;;; hle.lisp, or an unknown import, RAX 0; SYS.X64 then returns as RET
;;;; would), the HLE's hooks, and the main thread.
;;;;
;;;; The main thread's stack is at the top of +STACK-BASE+'s first slot; its
;;;; thread control block at +TCB-BASE+, FS pointing at it, its first word
;;;; pointing at itself, the static TLS block of the start-up modules below
;;;; it, each module's image copied in and the rest zeroed: TLS variant II of
;;;; Drepper's "ELF Handling For Thread-Local Storage" [DREPPER-TLS], which
;;;; x86-64 uses.

(in-package :os.orbis)

;; the HLE/MLE hooks (hle/hle.lisp and hle/syscall.lisp define them again in hle/mle modes): a call
;; of an HLE thunk, a raw x86-64 SYSCALL (0F 05) instruction, a function's name, the run loop's tick
;; (hle/thread.lisp: a thread's time slice); the counts of TODO, unknown and raw syscall calls.
;; A call that sets RIP itself (it switched threads, or returns elsewhere) sets SYS.X64's *CPU-RIP-SET*.
(declaim (type u32 *hle-todo-calls* *hle-unknown-calls*) (type u64 *orbis-syscalls*))
(defparameter *hle-todo-calls* 0)
(defparameter *hle-unknown-calls* 0)
(defparameter *orbis-syscalls* 0)
(declaim (notinline hle-call hle-name hle-tick thread-say-all sched-timer-next sched-timer-due orbis-syscall-enter))
(defun hle-call (cpu index)
  (declare (type isa.x86:x86 cpu) (type u32 index) (ignorable cpu index))
  nil)
(defun hle-name (index)
  (declare (type u32 index) (ignorable index))
  nil)
(defun orbis-syscall-enter (cpu)
  "raw x86-64 SYSCALL (0F 05) entry: hle/syscall.lisp defines it in hle/mle modes; in lle stops"
  (declare (type isa.x86:x86 cpu))
  (say 0 "orbis: raw SYSCALL #" (udec (aref (isa.x86:x86-gprs cpu) 0)) " at " (hex (isa.x86:x86-rip cpu) 8)
       " with no kernel service layer")
  (setq *cpu-stopped* 1 *exit-code* 1)
  nil)
(defun hle-tick ()
  "called by the machine's run loop between runs of the CPU"
  nil)
(defun thread-say-all ()
  "at a run's end: the threads (the HLE's thread.lisp)"
  nil)
;; the scheduler's timer hooks (thread.lisp calls them; a machine's area that keeps time of its own, a
;; display's vblank, defines them again): the guest time (*cpu-insns*) of its next deadline, 0 when
;; none; and its deadline has come (*cpu-insns* reached it): do what is due (wake the threads waiting
;; for it). When every thread waits, the idle clock jumps to the earliest of the threads' deadlines and
;; this one
(defun sched-timer-next ()
  "the next guest time the machine's timer needs, 0 when none"
  0)
(defun sched-timer-due ()
  "the machine's timer deadline has come"
  nil)

(defconstant +main-stack-size+ #x800000)

(defun tls-setup (tcb)
  "the thread control block at TCB: its self pointer, the static TLS images below it"
  (declare (type u64 tcb))
  (mem-write 64 tcb tcb :le)
  (dotimes (m *mod-count*)
    (when (/= (aref *mod-tls-memsz* m) 0)
      (let ((blk (- tcb (aref *mod-tls-offset* m))))
        (guest-zero (wrap 32 blk) (aref *mod-tls-memsz* m))
        (guest-move (wrap 32 blk) (wrap 32 (aref *mod-tls-image* m)) (aref *mod-tls-filesz* m))))))

(defun cpu-reset ()
  (let ((c *cpu*))
    (cpu-clear)
    (setq *orbis-syscalls* 0)
    ;; the main thread: its stack, its TCB and static TLS (an 8 MiB stack; the TCB a page above the
    ;; static TLS block's size)
    (setf (gpr 4) (+ +stack-base+ +main-stack-size+ -64))
    (let ((tcb (+ +tcb-base+ (page-up (+ *tls-static-size* 64) #x1000))))
      (tls-setup tcb)
      (setf (isa.x86:x86-fsbase c) tcb))))

;; SYS.X64's hook: a thunk below +UNK-THUNKS+ is an HLE function's (by its index), one above an unknown
;; import's (RAX 0); the return is SYS.X64's (THUNK-ENTER)
(defun thunk-call (pc)
  "the guest called the thunk at PC: the HLE function or the unknown import"
  (declare (type u64 pc))
  (let ((k (floor (- pc +thunk-base+) 16)) (c *cpu*))
    (cond ((< k (floor +unk-thunks+ 16)) (hle-call c (wrap 32 k)))
          (t (let ((j (- k (floor +unk-thunks+ 16))))
               (when (< j +unk-max+)
                 (setq *hle-unknown-calls* (+ *hle-unknown-calls* 1))
                 (setf (aref *unk-calls* j) (wrap 64 (+ (aref *unk-calls* j) 1)))
                 ;; its first call (every call at --log 3), with the first four integer arguments
                 (when (or (= (aref *unk-calls* j) 1) (>= *fmt-verbose* 3))
                   (say 1 "hle: unknown " (text (wrap 32 (aref *unk-name* j)) 11) " ("
                        (text (wrap 32 (aref *mod-name* (aref *unk-module* j))) (aref *mod-namelen* (aref *unk-module* j)))
                        ") from " (hex (mem-read 64 (gpr 4) :le) 8)
                        " (" (hex (gpr 7) 1) ", " (hex (gpr 6) 1) ", " (hex (gpr 2) 1) ", " (hex (gpr 1) 1) ")"))
                 (setf (gpr 0) 0)))))
    nil))

(defun orbis-cpu-run (n)
  "run at most N instructions on *CPU*, intercepting HLE thunks and raw x86-64 SYSCALL (0F 05)
   instructions for MLE kernel dispatch -> +CPU-GO+, +CPU-RETURNED+ or +CPU-STOP+"
  (declare (type u64 n))
  (let ((c *cpu*) (k 0) (r +cpu-go+))
    (declare (type u64 k) (type u32 r))
    (loop while (and (< k n) (= r +cpu-go+))
          do (let ((pc (isa.x86:x86-rip c)))
               (cond
                 ((and (>= pc +thunk-base+) (< pc (+ +thunk-base+ +thunk-size+)))
                  (if (= pc +return-thunk+)
                      (setq r +cpu-returned+)
                      (progn
                        (thunk-call pc)
                        (cond ((= *cpu-rip-set* 1) (setq *cpu-rip-set* 0))
                              ((= *cpu-stopped* 1) (setq r +cpu-stop+))
                              (t (setf (isa.x86:x86-rip c) (cpu-pop)))))))
                 ((and (= (mem-read 8 pc) #x0F) (= (mem-read 8 (+ pc 1)) #x05))
                  (setf (aref sys.x64::*cpu-trail* (wrap 4 sys.x64::*cpu-trail-n*)) pc
                        sys.x64::*cpu-trail-n* (wrap 32 (+ sys.x64::*cpu-trail-n* 1)))
                  (setq k (+ k 1) *orbis-syscalls* (wrap 64 (+ *orbis-syscalls* 1)))
                  (orbis-syscall-enter c)
                  (cond ((= *cpu-rip-set* 1) (setq *cpu-rip-set* 0))
                        ((= *cpu-stopped* 1) (setq r +cpu-stop+))
                        (t (setf (isa.x86:x86-rip c) (wrap 64 (+ pc 2))))))
                 (t
                  (let ((s (isa.x86:x86-step c)))
                    (setf (aref sys.x64::*cpu-trail* (wrap 4 sys.x64::*cpu-trail-n*)) pc
                          sys.x64::*cpu-trail-n* (wrap 32 (+ sys.x64::*cpu-trail-n* 1)))
                    (setq k (+ k 1))
                    (unless (or (= s isa.x86:+x86-ok+)
                                (and (= s isa.x86:+x86-fault+) (= (sys.x64:cpu-fault) 1)))
                      (say-stop s)
                      (when (= *exit-code* 0)
                        (setq *exit-code* (if (/= (isa.x86:x86-fault c) 0) (isa.x86:x86-fault c) 1)))
                      (setq *cpu-stopped* 1 r +cpu-stop+)))))))
    (setq *cpu-insns* (+ *cpu-insns* k))
    r))

;; override sys.x64's notinline GUEST-CALL so guest module DT_INIT/init_array/callbacks can issue raw SYSCALL
(defun guest-call (addr a0 a1 a2 a3)
  (declare (type u64 addr a0 a1 a2 a3))
  (let* ((c *cpu*) (saved-rip (isa.x86:x86-rip c)) (saved-rsp (gpr 4)) (r +cpu-go+))
    (declare (type u32 r))
    (setq *cpu-nested* (+ *cpu-nested* 1))
    (setf (gpr 7) a0 (gpr 6) a1 (gpr 2) a2 (gpr 1) a3)
    (setf (gpr 4) (wrap 64 (logand (gpr 4) (lognot 15))))
    (cpu-push +return-thunk+)
    (setf (isa.x86:x86-rip c) addr)
    (loop while (= r +cpu-go+) do (setq r (orbis-cpu-run 1000000)))
    (when (= r +cpu-returned+)
      (setf (isa.x86:x86-rip c) saved-rip (gpr 4) saved-rsp))
    (setq *cpu-nested* (- *cpu-nested* 1))
    (gpr 0)))
