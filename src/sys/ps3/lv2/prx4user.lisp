;;;; prx4user.lisp - sysPrxForUser: TLS, lwmutex, threads, process, time, libc bits.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; sysPrxForUser is the user-space half of LV2 that every PPU executable
;;;; imports. Its functions run in the caller's thread and enter the kernel
;;;; (the DEFLV2 bodies of lv2.lisp) where the real library makes a syscall.

;;; ---- TLS -------------------------------------------------------------------------
;;;; A thread's TLS block: a 0x30-byte system area, then the TLS image
;;;; (PT_TLS file bytes), then zeros up to the PT_TLS memory size. r13 points
;;;; 0x7000 bytes past the start of the image. Blocks come from one 256 KiB
;;;; area (up to 64 of them) or, beyond it, from the HLE arena.

(in-package :sys.ps3.lv2)

(defconstant tls-system-area #x30)
(defconstant tls-r13-bias #x7000)
(defconstant tls-area-size #x40000)

(declaim (type (unsigned-byte 32) *tls-image* *tls-file* *tls-zero* *tls-size* *tls-area* *tls-max*)
         (type (simple-array (unsigned-byte 8) (128)) *tls-map*))
(defparameter *tls-image* 0)   ; guest address of the TLS image
(defparameter *tls-file* 0)    ; bytes of the image
(defparameter *tls-zero* 0)    ; zero-filled bytes after it
(defparameter *tls-size* 0)    ; bytes per thread, system area included
(defparameter *tls-area* 0)    ; first block of the area
(defparameter *tls-max* 0)     ; blocks in the area
(defparameter *tls-map* (make-array 128 :element-type '(unsigned-byte 8) :initial-element 0))

(defun tls-reset ()
  (setq *tls-image* 0 *tls-file* 0 *tls-zero* 0 *tls-size* 0 *tls-area* 0 *tls-max* 0)
  (dotimes (i 128) (setf (aref *tls-map* i) 0)))

(defun tls-alloc ()
  "a fresh TLS block for a thread: -> the address of its system area"
  (let ((addr 0))
    (declare (type (unsigned-byte 32) addr))
    (dotimes (i *tls-max*)
      (when (and (= addr 0) (= (aref *tls-map* i) 0))
        (setf (aref *tls-map* i) 1)
        (setq addr (+ *tls-area* (* i *tls-size*)))))
    (when (= addr 0)
      (setq addr (hle-alloc *tls-size* 16)))
    (when (/= addr 0)
      (guest-fill addr tls-system-area 0)
      (guest-copy (+ addr tls-system-area) *tls-image* *tls-file*)
      (guest-fill (+ addr tls-system-area *tls-file*) *tls-zero* 0))
    addr))

(defun tls-r13 (block)
  (declare (type (unsigned-byte 32) block))
  (if (= block 0) 0 (+ block tls-system-area tls-r13-bias)))

(defun tls-free (r13)
  "give back the TLS block of a thread whose r13 was R13"
  (declare (type (unsigned-byte 64) r13))
  (when (>= r13 (+ tls-system-area tls-r13-bias))
    (let ((block (- r13 tls-system-area tls-r13-bias)))
      (if (and (>= block *tls-area*) (> *tls-size* 0)
               (< (- block *tls-area*) (* *tls-max* *tls-size*))
               (= (mod (- block *tls-area*) *tls-size*) 0))
          (setf (aref *tls-map* (floor (- block *tls-area*) *tls-size*)) 0)
          (arena-free *sys-arena* (ldb (byte 32 0) block))))))

(defhle "sysPrxForUser" "sys_initialize_tls"
    ((main-thread-id u64) (tls-seg-addr u32) (tls-seg-size u32) (tls-mem-size u32))
  (:returns void)
  ;; a second call (r13 already set) does nothing
  (when (= (hle-gpr cpu 13) 0)
    (setq *tls-image* tls-seg-addr
          *tls-file* tls-seg-size
          *tls-zero* (wrap 32 (- tls-mem-size tls-seg-size))
          *tls-size* (+ tls-mem-size tls-system-area))
    (setq *tls-area* (hle-alloc tls-area-size #x10000))
    (setq *tls-max* (if (= *tls-area* 0) 0 (min 128 (floor tls-area-size *tls-size*))))
    (setf (hle-gpr cpu 13) (tls-r13 (tls-alloc)))
    ;; TODO: the atexit lwmutex and the SPU printf callbacks
    nil))

(defhle-todo "sysPrxForUser" "__tls_get_addr")

;;; ---- time and process ---------------------------------------------------------------

(defhle "sysPrxForUser" "sys_time_get_system_time" ()
  (:returns u64)
  (:lock :weak)
  (clock-now))

;; the game's C library ran its atexit handlers before calling this; the
;; scheduler ends every thread when it sees the process stop
(defhle "sysPrxForUser" "sys_process_exit" ((status s32))
  (:returns void)
  (hle-process-exit status))

(defhle "sysPrxForUser" "sys_process_is_stack" ((p u32))
  (:lock :weak)
  (if (= (ash p -28) #xD) 1 0))

;; Handlers around an exitspawn (a process replacing itself with another
;; executable). Spawning is not supported, so there is nothing to run them
;; for: registering one does nothing.
(defhle "sysPrxForUser" "_sys_process_atexitspawn" ()
  (:returns void)
  nil)

(defhle "sysPrxForUser" "_sys_process_at_Exitspawn" ()
  (:returns void)
  nil)

(defhle "sysPrxForUser" "sys_prx_exitspawn_with_level" ()
  (:returns void)
  nil)

;; exitspawn ends this process; the executable it names is not started, and said with its arguments (the array at ARGV
;; of 32-bit addresses, 0 at its end; the new program has PATH before them)
(defun hle-exitspawn (path argv)
  (declare (type u32 path argv))
  (host-write-string "hle: exitspawn of ")
  (unless (= path 0) (lib:say-on 0 (text path (guest-strnlen path 1024))))
  (unless (= argv 0)
    (dotimes (i 64)
      (let ((a (mem-read 32 (+ argv (* 4 i)))))
        (when (= a 0) (return))
        (lib:say-on 0 " [" (text a (guest-strnlen a 1024)) "]"))))
  (host-write-string ": another executable is not supported, the process exits")
  (host-newline)
  (hle-process-exit 0))

(defhle "sysPrxForUser" "sys_game_process_exitspawn"
    ((path u32) (argv u32) (envp u32) (data u32) (size u32) (prio u32) (flags u64))
  (:returns void)
  (hle-exitspawn path argv))

(defhle "sysPrxForUser" "sys_game_process_exitspawn2"
    ((path u32) (argv u32) (envp u32) (data u32) (size u32) (prio u32) (flags u64))
  (:returns void)
  (hle-exitspawn path argv))

(defhle "sysPrxForUser" "sys_process_spawn"
    ((pid u32) (prio u32) (flags u64) (stack u32) (stack-size u32) (mem-id u32) (sfo u32) (dbg u32))
  (call-lv2 "_sys_process_spawn" cpu pid prio flags stack stack-size mem-id sfo dbg))

;; Process, game, interrupt and RSX-audio wrappers exported by sysPrxForUser
;; ([RPCS3] Modules/sysPrxForUser.cpp, [CHONKYPS3], facts only).
(defhle "sysPrxForUser" "sys_process_get_paramsfo" ((buf u32))
  (call-lv2 "_sys_process_get_paramsfo" cpu buf))

(defhle "sysPrxForUser" "sys_game_get_temperature" ((sel u32) (temperature u32))
  (call-lv2 "sys_game_get_temperature" cpu sel temperature))

(defhle "sysPrxForUser" "sys_game_get_system_sw_version" ()
  (:returns u64)
  (call-lv2 "_sys_game_get_system_sw_version" cpu))

(defhle "sysPrxForUser" "sys_game_watchdog_start" ((timeout s32))
  (call-lv2 "_sys_game_watchdog_start" cpu timeout))

(defhle "sysPrxForUser" "sys_game_watchdog_stop" ()
  (call-lv2 "_sys_game_watchdog_stop" cpu))

(defhle "sysPrxForUser" "sys_game_watchdog_clear" ()
  (call-lv2 "_sys_game_watchdog_clear" cpu))

(defhle "sysPrxForUser" "sys_game_board_storage_read" ((buf u32) (status u32))
  (call-lv2 "_sys_game_board_storage_read" cpu buf status))

(defhle "sysPrxForUser" "sys_game_board_storage_write" ((buf u32) (status u32))
  (call-lv2 "_sys_game_board_storage_write" cpu buf status))

(defhle "sysPrxForUser" "sys_game_get_rtc_status" ((status u32))
  (call-lv2 "_sys_game_get_rtc_status" cpu status))

(defhle "sysPrxForUser" "sys_interrupt_thread_disestablish" ((ih u32))
  (let ((w (prx-scratch)))
    (mem-write 64 w 0)
    (let ((r (call-lv2 "_sys_interrupt_thread_disestablish" cpu ih w)))
      (when (and (= r cell_ok) (/= (mem-read 64 w) 0))
        (tls-free (mem-read 64 w)))
      r)))

(defhle "sysPrxForUser" "sys_rsxaudio_initialize" ((handle u32))
  (call-lv2 "sys_rsxaudio_initialize" cpu handle))
(defhle "sysPrxForUser" "sys_rsxaudio_finalize" ((handle u32))
  (call-lv2 "sys_rsxaudio_finalize" cpu handle))
(defhle "sysPrxForUser" "sys_rsxaudio_import_shared_memory" ((handle u32) (addr u32))
  (call-lv2 "sys_rsxaudio_import_shared_memory" cpu handle addr))
(defhle "sysPrxForUser" "sys_rsxaudio_unimport_shared_memory" ((handle u32) (addr u32))
  (call-lv2 "sys_rsxaudio_unimport_shared_memory" cpu handle addr))
(defhle "sysPrxForUser" "sys_rsxaudio_create_connection" ((handle u32))
  (call-lv2 "sys_rsxaudio_create_connection" cpu handle))
(defhle "sysPrxForUser" "sys_rsxaudio_close_connection" ((handle u32))
  (call-lv2 "sys_rsxaudio_close_connection" cpu handle))
(defhle "sysPrxForUser" "sys_rsxaudio_prepare_process" ((handle u32))
  (call-lv2 "sys_rsxaudio_prepare_process" cpu handle))
(defhle "sysPrxForUser" "sys_rsxaudio_start_process" ((handle u32))
  (call-lv2 "sys_rsxaudio_start_process" cpu handle))
(defhle "sysPrxForUser" "sys_rsxaudio_stop_process" ((handle u32))
  (call-lv2 "sys_rsxaudio_stop_process" cpu handle))

;; SPU printf server attach/detach hooks (_initialize/_finalize are in spu.lisp).
(defun prx-say-spu-printf ()
  (unless (logbitp 2 *sys-heap-said*)
    (setq *sys-heap-said* (logior *sys-heap-said* 4))
    (lib:say 0 "lv2: _sys_spu_printf_attach/detach: SPU printf server forwarding is not modelled (answered CELL_OK)")))

(defhle "sysPrxForUser" "_sys_spu_printf_attach_group" ((group u32))
  (declare (ignorable group))
  (prx-say-spu-printf)
  cell_ok)
(defhle "sysPrxForUser" "_sys_spu_printf_detach_group" ((group u32))
  (declare (ignorable group))
  (prx-say-spu-printf)
  cell_ok)
(defhle "sysPrxForUser" "_sys_spu_printf_attach_thread" ((thread u32))
  (declare (ignorable thread))
  (prx-say-spu-printf)
  cell_ok)
(defhle "sysPrxForUser" "_sys_spu_printf_detach_thread" ((thread u32))
  (declare (ignorable thread))
  (prx-say-spu-printf)
  cell_ok)

;;; ---- lwmutex -------------------------------------------------------------------------
;;;; The 24-byte sys_lwmutex_t (sync.lisp) lives in guest memory; an
;;;; uncontended lock never enters the kernel. A contended one waits on the
;;;; kernel object named by sleep_queue, counted in the waiter field; the
;;;; last unlock hands the lwmutex to the first waiter (LWMUTEX-PASS).
;;;;
;;;; So lock, trylock and unlock are (:lock :weak) (abi.lisp): on host threads,
;;;; in a build that weakens the machine lock, they run without it, changing
;;;; owner and waiter by compare-and-swap (sync.lisp, lwmutex-swap), and take
;;;; it (STRONGLY) only to sleep or to hand the lwmutex over. The calling
;;;; thread is PPU-THREAD-SELF-ID there, not *THR-CURRENT*, the lock holder's.

(defhle "sysPrxForUser" "sys_lwmutex_create" ((lwmutex u32) (attr u32))
  (let ((recursive (guest-ref sys-lwmutex-attribute recursive attr))
        (protocol (guest-ref sys-lwmutex-attribute protocol attr)))
    (cond ((not (or (= recursive sys_sync_recursive) (= recursive sys_sync_not_recursive))) cell_einval)
          ((not (or (= protocol sys_sync_fifo) (= protocol sys_sync_retry) (= protocol sys_sync_priority)))
           cell_einval)
          (t
           (let ((r (call-lv2 "_sys_lwmutex_create" cpu
                              (+ lwmutex (guest-offset sys-lwmutex sleep-queue))
                              protocol lwmutex #x80000001
                              (guest-ref sys-lwmutex-attribute name attr))))
             (when (= r cell_ok)
               (guest-set sys-lwmutex owner lwmutex lwmutex-free)
               (guest-set sys-lwmutex waiter lwmutex 0)
               (guest-set sys-lwmutex attribute lwmutex (logior recursive protocol))
               (guest-set sys-lwmutex recursive-count lwmutex 0))
             r)))))

(defun lwmutex-take-held (lwmutex owner tid)
  "thread TID asks for the lwmutex that OWNER holds -> CELL_OK when it is the
   owner and may lock again, CELL_EBUSY when another thread holds it, else an error"
  (declare (type (unsigned-byte 32) lwmutex owner tid))
  (cond ((= owner tid)
         (let ((count (guest-ref sys-lwmutex recursive-count lwmutex)))
           (cond ((not (logtest (guest-ref sys-lwmutex attribute lwmutex) sys_sync_recursive))
                  cell_edeadlk)
                 ((= count #xFFFFFFFF) cell_ekresource)
                 (t (guest-set sys-lwmutex recursive-count lwmutex (+ count 1)) cell_ok))))
        ((= owner lwmutex-dead) cell_einval)
        (t cell_ebusy)))

(defun lwmutex-take (cpu lwmutex)
  "-> CELL_OK when taken, CELL_EBUSY when another thread holds it, else an error"
  (declare (type ppu cpu) (type (unsigned-byte 32) lwmutex) (ignorable cpu))
  (let ((tid (ppu-thread-self-id)))
    (loop
      (let* ((word (mem-read 64 lwmutex)) (owner (lwmutex-word-owner word)))
        (cond ((/= owner lwmutex-free) (return (lwmutex-take-held lwmutex owner tid)))
              ((lwmutex-swap lwmutex word (lwmutex-word tid (lwmutex-word-waiter word)))
               (guest-set sys-lwmutex recursive-count lwmutex 1)
               (return cell_ok)))))))

(defhle "sysPrxForUser" "sys_lwmutex_lock" ((lwmutex u32) (timeout u64))
  (:lock :weak)
  (let ((r (lwmutex-take cpu lwmutex)))
    (if (= r cell_ebusy)
        ;; sleep until the owner hands it over (r3 is then CELL_OK) or the timeout
        (strongly (machine) (lwmutex-sleep *thr-current* lwmutex timeout 1 cell_ok))
        r)))

(defhle "sysPrxForUser" "sys_lwmutex_trylock" ((lwmutex u32))
  (:lock :weak)
  (lwmutex-take cpu lwmutex))

(defun lwmutex-release (lwmutex)
  "the owner gives the lwmutex up: free when no waiter is counted, else to
   the first waiter, which the kernel side finds (LWMUTEX-PASS)"
  (declare (type (unsigned-byte 32) lwmutex))
  (guest-set sys-lwmutex recursive-count lwmutex 0)
  (loop
    (let ((word (mem-read 64 lwmutex)))
      (cond ((> (lwmutex-word-waiter word) 0) (strongly (machine) (lwmutex-pass lwmutex)) (return))
            ((lwmutex-swap lwmutex word (lwmutex-word lwmutex-free 0)) (return))))))

(defhle "sysPrxForUser" "sys_lwmutex_unlock" ((lwmutex u32))
  (:lock :weak)
  (let ((count (guest-ref sys-lwmutex recursive-count lwmutex)))
    (cond ((/= (guest-ref sys-lwmutex owner lwmutex) (ppu-thread-self-id)) cell_eperm)
          ((> count 1) (guest-set sys-lwmutex recursive-count lwmutex (- count 1)) cell_ok)
          (t (lwmutex-release lwmutex) cell_ok))))

(defhle "sysPrxForUser" "sys_lwmutex_destroy" ((lwmutex u32))
  (let* ((word (mem-read 64 lwmutex)) (owner (lwmutex-word-owner word))
         (dead (lwmutex-word lwmutex-dead (lwmutex-word-waiter word))))
    (declare (type (unsigned-byte 64) dead))
    (cond ((= owner lwmutex-dead) cell_einval)
          ((/= owner lwmutex-free) cell_ebusy)
          ;; dead first, so that no locker takes it while the kernel object goes
          ((not (lwmutex-swap lwmutex word dead)) cell_ebusy)
          (t (let ((r (call-lv2 "_sys_lwmutex_destroy" cpu (guest-ref sys-lwmutex sleep-queue lwmutex))))
               (unless (= r cell_ok) (lwmutex-swap lwmutex dead word))
               r)))))

;;; ---- lwcond -------------------------------------------------------------------------
;;;; sys_lwcond_t (sync.lisp) names its lwmutex and its kernel lwcond. A
;;;; waiter gives the lwmutex up whatever its recursion count, sleeps on the
;;;; lwcond, and when signalled (or timed out) waits for the lwmutex again;
;;;; it returns owning it with the same count.

(define-guest-struct sys-lwcond-attribute (name u64))

(defhle "sysPrxForUser" "sys_lwcond_create" ((lwcond u32) (lwmutex u32) (attr u32))
  (let ((r (call-lv2 "_sys_lwcond_create" cpu lwcond (guest-ref sys-lwmutex sleep-queue lwmutex)
                     lwcond (guest-ref sys-lwcond-attribute name attr))))
    ;; the syscall wrote the id to the first word; the struct holds the lwmutex there
    (when (= r cell_ok)
      (guest-set sys-lwcond lwcond-queue lwcond (guest-ref sys-lwcond lwmutex lwcond))
      (guest-set sys-lwcond lwmutex lwcond lwmutex))
    r))

(defhle "sysPrxForUser" "sys_lwcond_destroy" ((lwcond u32))
  (let ((r (call-lv2 "_sys_lwcond_destroy" cpu (guest-ref sys-lwcond lwcond-queue lwcond))))
    (when (= r cell_ok) (guest-set sys-lwcond lwcond-queue lwcond lwmutex-dead))
    r))

(defhle "sysPrxForUser" "sys_lwcond_wait" ((lwcond u32) (timeout u64))
  (let ((lwmutex (guest-ref sys-lwcond lwmutex lwcond))
        (s (obj-find (guest-ref sys-lwcond lwcond-queue lwcond) obj-lwcond)))
    (cond ((= s obj-max) cell_esrch)
          ((/= (guest-ref sys-lwmutex owner lwmutex) (ppu-thread-current-id)) cell_eperm)
          (t (let ((count (guest-ref sys-lwmutex recursive-count lwmutex)))
               (lwmutex-release lwmutex)
               (sched-block *thr-current* wait-lwcond s timeout)
               (setf (aref *thr-warg0* *thr-current*) 1
                     (aref *thr-warg1* *thr-current*) count
                     (aref *thr-warg2* *thr-current*) cell_ok)
               cell_ok)))))

(defun lwcond-slot (lwcond)
  (declare (type (unsigned-byte 32) lwcond))
  (obj-find (guest-ref sys-lwcond lwcond-queue lwcond) obj-lwcond))

(defun lwcond-protocol (lwcond)
  "the wake-up order of the lwcond at LWCOND: its lwmutex's protocol"
  (declare (type (unsigned-byte 32) lwcond))
  (let ((p (logand (guest-ref sys-lwmutex attribute (guest-ref sys-lwcond lwmutex lwcond))
                   sys_sync_attr_protocol_mask)))
    (if (= p sys_sync_fifo) sys_sync_fifo sys_sync_priority)))

(defhle "sysPrxForUser" "sys_lwcond_signal" ((lwcond u32))
  (let ((s (lwcond-slot lwcond)))
    (if (= s obj-max)
        cell_esrch
        (let ((w (sched-waiter wait-lwcond s (lwcond-protocol lwcond))))
          (when (< w ppu-thread-max) (lwcond-requeue w))
          cell_ok))))

(defhle "sysPrxForUser" "sys_lwcond_signal_all" ((lwcond u32))
  (let ((s (lwcond-slot lwcond)))
    (if (= s obj-max)
        cell_esrch
        (loop
          (let ((w (sched-waiter wait-lwcond s (lwcond-protocol lwcond))))
            (when (>= w ppu-thread-max) (return cell_ok))
            (lwcond-requeue w))))))

(defhle "sysPrxForUser" "sys_lwcond_signal_to" ((lwcond u32) (thread-id u64))
  (let ((s (lwcond-slot lwcond)) (w (ppu-thread-slot thread-id)))
    (cond ((= s obj-max) cell_esrch)
          ((and (< w ppu-thread-max) (= (aref *thr-state* w) thread-waiting)
                (= (aref *thr-wait* w) wait-lwcond) (= (aref *thr-wobj* w) s))
           (lwcond-requeue w)
           cell_ok)
          (t cell_eperm))))

;;; ---- spinlocks: a word holding 0 when free, the owner's thread id when held -------

(defun prx-cas32 (ea old new)
  "the 32-bit word at EA is OLD: it becomes NEW -> T"
  (declare (type (unsigned-byte 32) ea old new))
  (= (mem-cas 32 ea old new) 1))

(defhle "sysPrxForUser" "sys_spinlock_initialize" ((lock u32))
  (:returns void)
  (:lock :weak)
  (mem-write 32 lock 0))

(defhle "sysPrxForUser" "sys_spinlock_trylock" ((lock u32))
  (:lock :weak)
  (if (prx-cas32 lock 0 (wrap 32 (ppu-thread-self-id)))
      cell_ok
      cell_ebusy))

(defhle "sysPrxForUser" "sys_spinlock_lock" ((lock u32))
  (:returns void)
  (:lock :weak)
  (unless (prx-cas32 lock 0 (wrap 32 (ppu-thread-self-id)))
    ;; held: on host threads retry the thunk without taking the machine lock
    ;; (bounded by the quantum); on the deterministic scheduler end the slice
    ;; so the holder runs
    (setf (ppu-npc cpu) (ppu-pc cpu))
    (unless (sched-host-mode-p)
      (strongly (machine) (setq *sched-switch* 1)))))

(defhle "sysPrxForUser" "sys_spinlock_unlock" ((lock u32))
  (:returns void)
  (:lock :weak)
  (loop
    (let ((cur (mem-read 32 lock)))
      (when (or (= cur 0) (prx-cas32 lock cur 0)) (return)))))

;;; ---- PPU threads ------------------------------------------------------------------------

(declaim (type (unsigned-byte 32) *prx-scratch*)
         (type (simple-array (unsigned-byte 32) (8)) *ppu-atexit*))
(defparameter *prx-scratch* 0)   ; 16 bytes of HLE memory for syscall arguments
(defparameter *ppu-atexit* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))

(defun prx-scratch ()
  (when (= *prx-scratch* 0) (setq *prx-scratch* (hle-alloc 16 16)))
  *prx-scratch*)

(defun prx-thread-reset ()
  (setq *prx-scratch* 0 *prx-once-overflow-said* 0)
  (dotimes (i 8) (setf (aref *ppu-atexit* i) 0))
  (dotimes (i 128) (setf (aref *prx-once-depth* i) 0)))

(defhle "sysPrxForUser" "sys_ppu_thread_create"
    ((thread-id u32) (entry u32) (arg u64) (prio s32) (stacksize u32) (flags u64) (threadname u32))
  (let ((param (prx-scratch))
        (tls (tls-alloc)))
    (if (= tls 0)
        cell_enomem
        (progn
          (guest-set ppu-thread-param entry param entry)
          (guest-set ppu-thread-param tls param (tls-r13 tls))
          (let ((r (call-lv2 "_sys_ppu_thread_create" cpu thread-id param arg 0 prio stacksize flags threadname)))
            (cond ((/= r cell_ok) (tls-free (tls-r13 tls)) r)
                  ((logtest flags sys_ppu_thread_create_interrupt) cell_ok)
                  (t (call-lv2 "sys_ppu_thread_start" cpu (mem-read 64 thread-id)))))))))

(defhle "sysPrxForUser" "sys_ppu_thread_get_id" ((thread-id u32))
  (:lock :weak)
  (if (= thread-id 0)
      cell_efault
      (progn (mem-write 64 thread-id (ppu-thread-self-id)) cell_ok)))

;; Runs the registered atexit functions, each through a tail call that
;; returns to this function's thunk (*THR-ATEXIT* of the thread: 0 on the
;; first entry, then 1 + the next table index to look at), then frees the
;; TLS and exits with the value of the first entry. A thread's entry
;; function returns here too.
(defhle "sysPrxForUser" "sys_ppu_thread_exit" ((val u64))
  (:returns void)
  (let ((slot *thr-current*))
    (when (= (aref *thr-atexit* slot) 0)
      (setf (aref *thr-exit* slot) val (aref *thr-atexit* slot) 1))
    (let ((i (- (aref *thr-atexit* slot) 1)))
      (loop while (and (< i 8) (= (aref *ppu-atexit* i) 0)) do (setq i (+ i 1)))
      (if (< i 8)
          (progn
            (setf (aref *thr-atexit* slot) (+ i 2))
            (hle-tail-call cpu (aref *ppu-atexit* i)
                           (hle-thunk-address (hle-index "sysPrxForUser" "sys_ppu_thread_exit"))))
          (progn
            (tls-free (hle-gpr cpu 13))
            (call-lv2 "_sys_ppu_thread_exit" cpu (aref *thr-exit* slot)))))))

(defhle "sysPrxForUser" "sys_ppu_thread_register_atexit" ((func u32))
  (let ((free 8))
    (declare (type (unsigned-byte 32) free))
    (dotimes (i 8)
      (when (and (= free 8) (= (aref *ppu-atexit* i) 0)) (setq free i)))
    (cond ((dotimes (i 8 nil) (when (= (aref *ppu-atexit* i) func) (return t))) cell_eperm)
          ((= free 8) cell_enomem)
          (t (setf (aref *ppu-atexit* free) func) cell_ok))))

(defhle "sysPrxForUser" "sys_ppu_thread_unregister_atexit" ((func u32))
  (let ((found 8))
    (declare (type (unsigned-byte 32) found))
    (dotimes (i 8)
      (when (and (= found 8) (= (aref *ppu-atexit* i) func)) (setq found i)))
    (cond ((= found 8) cell_esrch)
          (t (setf (aref *ppu-atexit* found) 0) cell_ok))))

(defconstant sys_ppu_thread_once_init 0)
(defconstant sys_ppu_thread_done_init 1)
(defconstant prx-once-depth-max 8)

(declaim (type (unsigned-byte 8) *prx-once-overflow-said*)
         (type (simple-array (unsigned-byte 8) (128)) *prx-once-depth*)
         (type (simple-array (unsigned-byte 32) (1024)) *prx-once-ctrl*)
         (type (simple-array (unsigned-byte 64) (1024)) *prx-once-lr* *prx-once-toc*))
(defparameter *prx-once-overflow-said* 0)
(defparameter *prx-once-depth* (make-array 128 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *prx-once-ctrl* (make-array 1024 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *prx-once-lr* (make-array 1024 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *prx-once-toc* (make-array 1024 :element-type '(unsigned-byte 64) :initial-element 0))

;; Internal completion thunk for sys_ppu_thread_once: INIT returns here so
;; once_ctrl stays 0 until INIT has finished, then moves to DONE and wakes
;; every waiter sleeping on wait-once.
(defhle "sysPrxForUser" "_xspe_ppu_thread_once_done" ()
  (:returns void)
  (let* ((slot *thr-current*)
         (d (aref *prx-once-depth* slot)))
    (declare (type (unsigned-byte 32) slot) (type (unsigned-byte 8) d))
    (when (> d 0)
      (let* ((nd (- d 1))
             (idx (+ (* slot prx-once-depth-max) nd))
             (once-ctrl (aref *prx-once-ctrl* idx)))
        (declare (type (unsigned-byte 8) nd) (type (unsigned-byte 32) idx once-ctrl))
        (setf (aref *prx-once-depth* slot) nd
              (ppu-npc cpu) (aref *prx-once-lr* idx)
              (ppu-lr cpu) (aref *prx-once-lr* idx)
              (aref (ppu-gpr cpu) *hle-toc-reg*) (aref *prx-once-toc* idx))
        (loop
          (let ((cur (mem-read 32 once-ctrl)))
            (declare (type (unsigned-byte 32) cur))
            (when (or (= cur sys_ppu_thread_done_init)
                      (prx-cas32 once-ctrl cur sys_ppu_thread_done_init))
              (return))))
        (loop
          (let ((w (sched-waiter wait-once once-ctrl sys_sync_fifo)))
            (declare (type (unsigned-byte 32) w))
            (when (>= w ppu-thread-max) (return))
            (sched-resume w)))))))

(defun prx-once-running-p (once-ctrl)
  "T when a thread is currently inside the routine of ONCE-CTRL (machine lock held)."
  (declare (type (unsigned-byte 32) once-ctrl))
  (dotimes (slot ppu-thread-max nil)
    (dotimes (i (aref *prx-once-depth* slot))
      (when (= (aref *prx-once-ctrl* (+ (* slot prx-once-depth-max) i)) once-ctrl)
        (return-from prx-once-running-p t)))))

(defun prx-once-slow (cpu once-ctrl init)
  "Under the machine lock: start INIT (returning to _xspe_ppu_thread_once_done),
   or block on wait-once while another thread runs it. The word stays 0 until
   INIT has finished, as LV2's does: a game that checks it before the call sees
   that it is not done."
  (declare (type ppu cpu) (type (unsigned-byte 32) once-ctrl init))
  (when (= (mem-read 32 once-ctrl) sys_ppu_thread_once_init)
    (let* ((slot *thr-current*) (d (aref *prx-once-depth* slot)))
      (declare (type (unsigned-byte 32) slot) (type (unsigned-byte 8) d))
      (cond
        ((prx-once-running-p once-ctrl)
         (sched-block slot wait-once once-ctrl 0))
        ((< d prx-once-depth-max)
         (let ((idx (+ (* slot prx-once-depth-max) d)))
           (declare (type (unsigned-byte 32) idx))
           (setf (aref *prx-once-ctrl* idx) once-ctrl
                 (aref *prx-once-lr* idx) (ppu-lr cpu)
                 (aref *prx-once-toc* idx) (aref (ppu-gpr cpu) *hle-toc-reg*)
                 (aref *prx-once-depth* slot) (+ d 1))
           (hle-tail-call cpu init (hle-thunk-address (hle-index "sysPrxForUser" "_xspe_ppu_thread_once_done")))))
        (t
         (when (= *prx-once-overflow-said* 0)
           (setq *prx-once-overflow-said* 1)
           (lib:say 1 "hle: sys_ppu_thread_once: nested depth past " (udec prx-once-depth-max)
                    ", marking once word done early"))
         (prx-cas32 once-ctrl sys_ppu_thread_once_init sys_ppu_thread_done_init)
         (hle-tail-call cpu init (ppu-lr cpu))))))
  nil)

;; Already-done callers return without taking the machine lock (via an atomic
;; CAS check so INIT's writes are visible on weakly ordered hosts). The first
;; caller leaves once_ctrl at 0 and tail-calls INIT with LR pointed at
;; _xspe_ppu_thread_once_done; concurrent callers block on wait-once until INIT
;; completes and publishes DONE.
(defhle "sysPrxForUser" "sys_ppu_thread_once" ((once-ctrl u32) (init u32))
  (:returns void)
  (:lock :weak)
  (unless (prx-cas32 once-ctrl sys_ppu_thread_done_init sys_ppu_thread_done_init)
    (strongly (machine) (prx-once-slow cpu once-ctrl init))))

;;; ---- libc pieces -------------------------------------------------------------------------

(defhle "sysPrxForUser" "_sys_memset" ((dst u32) (value s32) (size u32))
  (:returns u32)
  (:lock :weak)
  (guest-fill dst size (wrap 8 value))
  dst)

(defhle "sysPrxForUser" "_sys_memcpy" ((dst u32) (src u32) (size u32))
  (:returns u32)
  (:lock :weak)
  (guest-copy dst src size)
  dst)

(defhle "sysPrxForUser" "_sys_strlen" ((str u32))
  (:returns u32)
  (:lock :weak)
  (guest-strnlen str #xFFFFFFFF))

(defhle "sysPrxForUser" "_sys_memmove" ((dst u32) (src u32) (size u32))
  (:returns u32)
  (:lock :weak)
  (guest-copy dst src size)
  dst)

(defhle "sysPrxForUser" "_sys_memcmp" ((s1 u32) (s2 u32) (n u32))
  (:lock :weak)
  (dotimes (i n 0)
    (let ((a (mem-read 8 (wrap 32 (+ s1 i)))) (b (mem-read 8 (wrap 32 (+ s2 i)))))
      (when (/= a b) (return (- a b))))))

(defhle "sysPrxForUser" "_sys_memchr" ((s u32) (c s32) (n u32))
  (:returns u32)
  (:lock :weak)
  (let ((ch (wrap 8 c)))
    (dotimes (i n 0)
      (when (= (mem-read 8 (wrap 32 (+ s i))) ch)
        (return (wrap 32 (+ s i)))))))

(defhle "sysPrxForUser" "_sys_strcmp" ((s1 u32) (s2 u32))
  (:lock :weak)
  (let ((i 0))
    (declare (type (unsigned-byte 32) i))
    (loop
      (let ((a (mem-read 8 (wrap 32 (+ s1 i)))) (b (mem-read 8 (wrap 32 (+ s2 i)))))
        (when (or (/= a b) (= a 0)) (return (- a b)))
        (setq i (wrap 32 (+ i 1)))))))

(defhle "sysPrxForUser" "_sys_strncmp" ((s1 u32) (s2 u32) (n u32))
  (:lock :weak)
  (dotimes (i n 0)
    (let ((a (mem-read 8 (wrap 32 (+ s1 i)))) (b (mem-read 8 (wrap 32 (+ s2 i)))))
      (when (or (/= a b) (= a 0)) (return (- a b))))))

(defun prx-tolower-u8 (c)
  (declare (type (unsigned-byte 8) c))
  (if (and (>= c 65) (<= c 90)) (+ c 32) c))

(defhle "sysPrxForUser" "_sys_tolower" ((c s32))
  (:lock :weak)
  (if (and (>= c 65) (<= c 90)) (+ c 32) c))

(defhle "sysPrxForUser" "_sys_toupper" ((c s32))
  (:lock :weak)
  (if (and (>= c 97) (<= c 122)) (- c 32) c))

(defhle "sysPrxForUser" "_sys_strncasecmp" ((s1 u32) (s2 u32) (n u32))
  (:lock :weak)
  (dotimes (i n 0)
    (let ((a (prx-tolower-u8 (mem-read 8 (wrap 32 (+ s1 i)))))
          (b (prx-tolower-u8 (mem-read 8 (wrap 32 (+ s2 i))))))
      (when (or (/= a b) (= a 0)) (return (- a b))))))

(defhle "sysPrxForUser" "_sys_strcpy" ((dst u32) (src u32))
  (:returns u32)
  (:lock :weak)
  (let ((i 0))
    (declare (type (unsigned-byte 32) i))
    (loop
      (let ((c (mem-read 8 (wrap 32 (+ src i)))))
        (mem-write 8 (wrap 32 (+ dst i)) c)
        (when (= c 0) (return dst))
        (setq i (wrap 32 (+ i 1)))))))

(defhle "sysPrxForUser" "_sys_strncpy" ((dst u32) (src u32) (n u32))
  (:returns u32)
  (:lock :weak)
  (let ((ended 0))
    (declare (type (unsigned-byte 8) ended))
    (dotimes (i n dst)
      (if (/= ended 0)
          (mem-write 8 (wrap 32 (+ dst i)) 0)
          (let ((c (mem-read 8 (wrap 32 (+ src i)))))
            (mem-write 8 (wrap 32 (+ dst i)) c)
            (when (= c 0) (setq ended 1)))))))

(defhle "sysPrxForUser" "_sys_strcat" ((dst u32) (src u32))
  (:returns u32)
  (:lock :weak)
  (let ((dlen (guest-strnlen dst #xFFFFFFFF)) (i 0))
    (declare (type (unsigned-byte 32) dlen i))
    (loop
      (let ((c (mem-read 8 (wrap 32 (+ src i)))))
        (mem-write 8 (wrap 32 (+ dst dlen i)) c)
        (when (= c 0) (return dst))
        (setq i (wrap 32 (+ i 1)))))))

(defhle "sysPrxForUser" "_sys_strncat" ((dst u32) (src u32) (n u32))
  (:returns u32)
  (:lock :weak)
  (let ((dlen (guest-strnlen dst #xFFFFFFFF)) (i 0))
    (declare (type (unsigned-byte 32) dlen i))
    (loop while (< i n) do
      (let ((c (mem-read 8 (wrap 32 (+ src i)))))
        (when (= c 0) (return))
        (mem-write 8 (wrap 32 (+ dst dlen i)) c)
        (setq i (wrap 32 (+ i 1)))))
    (mem-write 8 (wrap 32 (+ dst dlen i)) 0)
    dst))

(defhle "sysPrxForUser" "_sys_strchr" ((s u32) (c s32))
  (:returns u32)
  (:lock :weak)
  (let ((ch (wrap 8 c)) (i 0))
    (declare (type (unsigned-byte 8) ch) (type (unsigned-byte 32) i))
    (loop
      (let ((b (mem-read 8 (wrap 32 (+ s i)))))
        (when (= b ch) (return (wrap 32 (+ s i))))
        (when (= b 0) (return 0))
        (setq i (wrap 32 (+ i 1)))))))

(defhle "sysPrxForUser" "_sys_strrchr" ((s u32) (c s32))
  (:returns u32)
  (:lock :weak)
  (let ((ch (wrap 8 c)) (i 0) (found 0))
    (declare (type (unsigned-byte 8) ch) (type (unsigned-byte 32) i found))
    (loop
      (let ((b (mem-read 8 (wrap 32 (+ s i)))))
        (when (= b ch) (setq found (wrap 32 (+ s i))))
        (when (= b 0) (return found))
        (setq i (wrap 32 (+ i 1)))))))

(defhle "sysPrxForUser" "console_putc" ((ch s32))
  (let ((w (prx-scratch)))
    (mem-write 8 w (wrap 8 ch))
    (host-tty-write 0 w 1)
    ch))

(defhle "sysPrxForUser" "console_write" ((buf u32) (len u32))
  (when (and (/= buf 0) (> len 0) (< len #x80000000))
    (host-tty-write 0 buf len))
  cell_ok)

(defhle "sysPrxForUser" "console_getc" ()
  -1)

;;; ---- printf formatting (sprintf / snprintf / vsprintf / vsnprintf) ----------------
;;;; Minimal static-subset C99 formatter over PPC64 arguments (from register
;;;; slot FIRST-ARG or from a contiguous va_list of 64-bit slots at VA-EA).
;;;; _sys_printf remains DEFHLE-TODO (asserted by tests/sys/ps3/lv2/calls.lisp).

(defun prx-fmt-arg (cpu from-va va-ea idx)
  (declare (type ppu cpu) (type (unsigned-byte 8) from-va) (type (unsigned-byte 32) va-ea idx))
  (if (/= from-va 0)
      (mem-read 64 (wrap 32 (+ va-ea (* 8 idx))))
      (if (< idx 8)
          (aref (ppu-gpr cpu) (+ 3 idx))
          (mem-read 64 (wrap 32 (+ (aref (ppu-gpr cpu) 1) 48 (* 8 idx)))))))

(defun prx-fmt-put (dst cap pos ch)
  (declare (type (unsigned-byte 32) dst cap pos) (type (unsigned-byte 8) ch))
  (when (and (/= dst 0) (> cap 1) (< pos (- cap 1)))
    (mem-write 8 (wrap 32 (+ dst pos)) ch))
  (wrap 32 (+ pos 1)))

(defun prx-format (cpu dst cap fmt from-va va-ea first-arg)
  "format FMT into DST (at most CAP bytes including NUL) -> characters that would be written"
  (declare (type ppu cpu) (type (unsigned-byte 32) dst cap fmt va-ea first-arg)
           (type (unsigned-byte 8) from-va))
  (when (= fmt 0)
    (when (and (/= dst 0) (> cap 0)) (mem-write 8 dst 0))
    (return-from prx-format 0))
  (let ((fi 0) (pos 0) (ai first-arg) (fp-ai 1)
        (digits (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0)))
    (declare (type (unsigned-byte 32) fi pos ai fp-ai))
    (loop
      (let ((c (mem-read 8 (wrap 32 (+ fmt fi)))))
        (declare (type (unsigned-byte 8) c))
        (when (= c 0) (return))
        (setq fi (wrap 32 (+ fi 1)))
        (cond
          ((/= c 37) (setq pos (prx-fmt-put dst cap pos c)))
          (t
           (let ((zero-pad 0) (left-align 0) (width 0) (has-prec 0) (prec 0) (long-cnt 0) (spec 0))
             (declare (type (unsigned-byte 8) zero-pad left-align has-prec long-cnt spec)
                      (type (unsigned-byte 32) width prec))
             ;; flags
             (loop
               (let ((f (mem-read 8 (wrap 32 (+ fmt fi)))))
                 (cond ((= f 48) (setq zero-pad 1 fi (wrap 32 (+ fi 1))))
                       ((= f 45) (setq left-align 1 fi (wrap 32 (+ fi 1))))
                       ((or (= f 43) (= f 32) (= f 35)) (setq fi (wrap 32 (+ fi 1))))
                       (t (return)))))
             ;; width (* or digits, clamped to avoid guest-triggered spin on huge widths)
             (if (= (mem-read 8 (wrap 32 (+ fmt fi))) 42)
                 (let ((wv (sext 32 (prx-fmt-arg cpu from-va va-ea ai))))
                   (declare (type (signed-byte 64) wv))
                   (setq fi (wrap 32 (+ fi 1)) ai (+ ai 1))
                   (if (< wv 0)
                       (setq left-align 1 width (min #x10000 (ldb (byte 32 0) (- 0 wv))))
                       (setq width (min #x10000 (ldb (byte 32 0) wv)))))
                 (loop
                   (let ((f (mem-read 8 (wrap 32 (+ fmt fi)))))
                     (if (and (>= f 48) (<= f 57))
                         (setq width (min #x10000 (+ (* width 10) (- f 48))) fi (wrap 32 (+ fi 1)))
                         (return)))))
             (when (/= left-align 0) (setq zero-pad 0))
             ;; optional precision (.N or .*)
             (when (= (mem-read 8 (wrap 32 (+ fmt fi))) 46)
               (setq fi (wrap 32 (+ fi 1)) has-prec 1 prec 0)
               (if (= (mem-read 8 (wrap 32 (+ fmt fi))) 42)
                   (let ((pv (sext 32 (prx-fmt-arg cpu from-va va-ea ai))))
                     (declare (type (signed-byte 64) pv))
                     (setq fi (wrap 32 (+ fi 1)) ai (+ ai 1))
                     (if (< pv 0)
                         (setq has-prec 0 prec 0)
                         (setq prec (ldb (byte 32 0) pv))))
                   (loop
                     (let ((f (mem-read 8 (wrap 32 (+ fmt fi)))))
                       (if (and (>= f 48) (<= f 57))
                           (setq prec (wrap 32 (+ (* prec 10) (- f 48))) fi (wrap 32 (+ fi 1)))
                           (return))))))
             ;; length modifiers
             (loop
               (let ((f (mem-read 8 (wrap 32 (+ fmt fi)))))
                 (cond ((or (= f 108) (= f 122)) (setq long-cnt (+ long-cnt 1) fi (wrap 32 (+ fi 1))))
                       ((= f 104) (setq fi (wrap 32 (+ fi 1))))
                       (t (return)))))
             (setq spec (mem-read 8 (wrap 32 (+ fmt fi))))
             (when (= spec 0) (return))
             (setq fi (wrap 32 (+ fi 1)))
             (cond
               ((= spec 37) (setq pos (prx-fmt-put dst cap pos 37)))
               ((= spec 99) ; %c
                (let ((v (prx-fmt-arg cpu from-va va-ea ai)))
                  (setq ai (+ ai 1))
                  (setq pos (prx-fmt-put dst cap pos (ldb (byte 8 0) v)))))
               ((= spec 115) ; %s
                (let ((s (ldb (byte 32 0) (prx-fmt-arg cpu from-va va-ea ai))))
                  (setq ai (+ ai 1))
                  (if (= s 0)
                      (let ((lim (if (/= has-prec 0) (min prec 6) 6)))
                        (declare (type (unsigned-byte 32) lim))
                        (when (>= lim 1) (setq pos (prx-fmt-put dst cap pos 40)))
                        (when (>= lim 2) (setq pos (prx-fmt-put dst cap pos 110)))
                        (when (>= lim 3) (setq pos (prx-fmt-put dst cap pos 117)))
                        (when (>= lim 4) (setq pos (prx-fmt-put dst cap pos 108)))
                        (when (>= lim 5) (setq pos (prx-fmt-put dst cap pos 108)))
                        (when (>= lim 6) (setq pos (prx-fmt-put dst cap pos 41))))
                      (let ((si 0))
                        (declare (type (unsigned-byte 32) si))
                        (loop
                          (when (and (/= has-prec 0) (>= si prec)) (return))
                          (let ((sc (mem-read 8 (wrap 32 (+ s si)))))
                            (when (= sc 0) (return))
                            (setq pos (prx-fmt-put dst cap pos sc)
                                  si (wrap 32 (+ si 1)))))))))
               ((or (= spec 102) (= spec 70) (= spec 101) (= spec 69) (= spec 103) (= spec 71)) ; %f/%e/%g
                (let ((fbits (if (and (= from-va 0) (<= fp-ai 13))
                                 (prog1 (aref (ppu-fpr cpu) fp-ai) (setq fp-ai (+ fp-ai 1)))
                                 (prx-fmt-arg cpu from-va va-ea ai))))
                  (declare (type (unsigned-byte 64) fbits))
                  ;; On PPC64 ELF ABI a float vararg consumes both an FPR and a parameter slot
                  (setq ai (+ ai 1))
                  (let* ((sign (ldb (byte 1 63) fbits))
                         (exp (ldb (byte 11 52) fbits))
                         (frac (ldb (byte 52 0) fbits))
                         (fprec (if (/= has-prec 0) (min prec 12) 6)))
                    (declare (type (unsigned-byte 64) frac)
                             (type (unsigned-byte 32) sign exp fprec))
                    (cond
                      ((= exp 2047)
                       (cond ((/= frac 0)
                              (setq pos (prx-fmt-put dst cap pos 110)
                                    pos (prx-fmt-put dst cap pos 97)
                                    pos (prx-fmt-put dst cap pos 110)))
                             (t
                              (when (/= sign 0) (setq pos (prx-fmt-put dst cap pos 45)))
                              (setq pos (prx-fmt-put dst cap pos 105)
                                    pos (prx-fmt-put dst cap pos 110)
                                    pos (prx-fmt-put dst cap pos 102)))))
                      (t
                       (when (/= sign 0) (setq pos (prx-fmt-put dst cap pos 45)))
                       (let ((ip 0) (rem 0) (nd 0))
                         (declare (type (unsigned-byte 64) ip rem) (type (unsigned-byte 32) nd))
                         (when (> exp 0)
                           (let ((e (- (sext 32 exp) 1023))
                                 (sig (logior (ash 1 52) frac)))
                             (declare (type (signed-byte 32) e) (type (unsigned-byte 64) sig))
                             (cond ((< e 0)
                                    (when (>= e -52) (setq rem (ash sig e))))
                                   ((<= e 52)
                                    (setq ip (ash sig (- e 52))
                                          rem (ldb (byte 52 0) (ash sig e))))
                                   ((< e 63)
                                    (setq ip (ash sig (- e 52))))
                                   (t (setq ip #x7FFFFFFFFFFFFFFF)))))
                         (if (= ip 0)
                             (progn (setf (aref digits 0) 48) (setq nd 1))
                             (loop while (and (> ip 0) (< nd 32)) do
                               (setf (aref digits nd) (+ 48 (mod ip 10)))
                               (setq nd (+ nd 1) ip (floor ip 10))))
                         (dotimes (k nd)
                           (setq pos (prx-fmt-put dst cap pos (aref digits (- nd 1 k)))))
                         (when (> fprec 0)
                           (setq pos (prx-fmt-put dst cap pos 46))
                           (dotimes (k fprec)
                             (let* ((r10 (* rem 10))
                                    (d (ldb (byte 8 0) (ash r10 -52))))
                               (declare (type (unsigned-byte 64) r10) (type (unsigned-byte 8) d))
                               (setq pos (prx-fmt-put dst cap pos (+ 48 d))
                                     rem (ldb (byte 52 0) r10)))))))))))
               ((or (= spec 100) (= spec 105) (= spec 117) (= spec 120) (= spec 88) (= spec 112))
                (let* ((raw (prx-fmt-arg cpu from-va va-ea ai))
                       (signed (or (= spec 100) (= spec 105)))
                       (base (if (or (= spec 120) (= spec 88) (= spec 112)) 16 10))
                       (upper (= spec 88))
                       (neg 0)
                       (val 0)
                       (nd 0))
                  (declare (type (unsigned-byte 64) raw val) (type (unsigned-byte 32) base nd)
                           (type (unsigned-byte 8) neg))
                  (setq ai (+ ai 1))
                  (cond
                    (signed
                     (let ((sv (if (>= long-cnt 2) (sext 64 raw) (sext 32 raw))))
                       (declare (type (signed-byte 64) sv))
                       (if (< sv 0)
                           (setq neg 1 val (wrap 64 (- 0 sv)))
                           (setq val (ldb (byte 64 0) sv)))))
                    (t (setq val (if (or (>= long-cnt 2) (= spec 112)) raw (ldb (byte 32 0) raw)))))
                  (if (= val 0)
                      (progn (setf (aref digits 0) 48) (setq nd 1))
                      (loop while (and (> val 0) (< nd 32)) do
                        (let ((d (mod val base)))
                          (setf (aref digits nd) (if (< d 10) (+ 48 d) (+ (if upper 65 97) (- d 10))))
                          (setq nd (+ nd 1) val (floor val base)))))
                  (let ((pad (if (> width (+ nd neg)) (- width (+ nd neg)) 0)))
                    (declare (type (unsigned-byte 32) pad))
                    (cond ((/= left-align 0)
                           (when (/= neg 0) (setq pos (prx-fmt-put dst cap pos 45)))
                           (dotimes (k nd) (setq pos (prx-fmt-put dst cap pos (aref digits (- nd 1 k)))))
                           (dotimes (k pad) (setq pos (prx-fmt-put dst cap pos 32))))
                          ((/= zero-pad 0)
                           (when (/= neg 0) (setq pos (prx-fmt-put dst cap pos 45)))
                           (dotimes (k pad) (setq pos (prx-fmt-put dst cap pos 48)))
                           (dotimes (k nd) (setq pos (prx-fmt-put dst cap pos (aref digits (- nd 1 k))))))
                          (t
                           (dotimes (k pad) (setq pos (prx-fmt-put dst cap pos 32)))
                           (when (/= neg 0) (setq pos (prx-fmt-put dst cap pos 45)))
                           (dotimes (k nd) (setq pos (prx-fmt-put dst cap pos (aref digits (- nd 1 k))))))))))
               (t (setq pos (prx-fmt-put dst cap pos spec)))))))))
    (when (and (/= dst 0) (> cap 0))
      (mem-write 8 (wrap 32 (+ dst (min pos (- cap 1)))) 0))
    pos))

(defhle "sysPrxForUser" "_sys_snprintf" ((buf u32) (size u32) (fmt u32))
  (wrap 32 (prx-format cpu buf size fmt 0 0 3)))

(defhle "sysPrxForUser" "_sys_sprintf" ((buf u32) (fmt u32))
  (wrap 32 (prx-format cpu buf #x10000 fmt 0 0 2)))

(defhle "sysPrxForUser" "_sys_vsnprintf" ((buf u32) (size u32) (fmt u32) (va u32))
  (wrap 32 (prx-format cpu buf size fmt 1 va 0)))

(defhle "sysPrxForUser" "_sys_vsprintf" ((buf u32) (fmt u32) (va u32))
  (wrap 32 (prx-format cpu buf #x10000 fmt 1 va 0)))

(defhle "sysPrxForUser" "_sys_vprintf" ((fmt u32) (va u32))
  (let* ((tmp (hle-alloc 1024 16))
         (n (if (= tmp 0) 0 (prx-format cpu tmp 1024 fmt 1 va 0))))
    (declare (type (unsigned-byte 32) tmp n))
    (when (/= tmp 0)
      (when (> n 0) (host-tty-write 0 tmp (min n 1023)))
      (arena-free *sys-arena* tmp))
    (wrap 32 n)))

;; _sys_printf stays DEFHLE-TODO (tests/sys/ps3/lv2/calls.lisp tests it as a TODO stub);
;; sys_prx_stop/unload/register_library/get_module_list are implemented in prx.lisp.
(defhle-todo "sysPrxForUser" "_sys_printf")

;;; ---- random numbers -----------------------------------------------------------------
;;;; sys_get_random_number fills SIZE bytes, 4096 at most (CELL_EINVAL
;;;; past it: RPCS3's Modules/sysPrxForUser.cpp and sysPrxForUser.h,
;;;; RANDOM_NUMBER_MAX_SIZE [RPCS3], facts only), from LV2's generator.
;;;; There is no console here: the bytes are a SplitMix64 sequence
;;;; [SPLITMIX], its seed the guest's date at the first call, so that a
;;;; run on the deterministic scheduler gets the same bytes each time.
;;;; Said once.

(defconstant random-number-max-size 4096)

(declaim (type (unsigned-byte 64) *random-state*) (type (unsigned-byte 1) *random-seeded*))
(defparameter *random-state* 0)
(defparameter *random-seeded* 0)

(defun random-reset () (setq *random-state* 0 *random-seeded* 0))

(defun random-next ()
  "the next 64 bits of the sequence"
  (setq *random-state* (wrap 64 (+ *random-state* #x9E3779B97F4A7C15)))
  (let* ((z *random-state*)
         (z (wrap 64 (* (logxor z (ash z -30)) #xBF58476D1CE4E5B9)))
         (z (wrap 64 (* (logxor z (ash z -27)) #x94D049BB133111EB))))
    (declare (type (unsigned-byte 64) z))
    (logxor z (ash z -31))))

(defun random-fill (addr size who)
  "SIZE bytes of the sequence at ADDR, seeded at the first call of either generator; WHO names it in the
   line said once: 0 sys_get_random_number, 1 sys_ss_random_number_generator (proc.lisp)"
  (declare (type (unsigned-byte 32) addr who) (type (unsigned-byte 64) size))
  (when (= *random-seeded* 0)
    (setq *random-seeded* 1 *random-state* (wrap 64 (+ *clock-epoch* (clock-now))))
    (if (= who 0)
        (lib:say 0 "lv2: sys_get_random_number answers a SplitMix64 sequence seeded with the guest's date "
                 (udec *random-state*) " us (no console's generator to read)")
        (lib:say 0 "lv2: sys_ss_random_number_generator answers a SplitMix64 sequence seeded with the guest's date "
                 (udec *random-state*) " us (no console's generator to read)")))
  (let ((word 0))
    (declare (type (unsigned-byte 64) word))
    (dotimes (i size)
      (when (= (logand i 7) 0) (setq word (random-next)))
      (mem-write 8 (+ addr i) (ldb (byte 8 0) (ash word (- (* 8 (logand i 7)))))))))

(defhle "sysPrxForUser" "sys_get_random_number" ((addr u32) (size u64))
  (cond ((> size random-number-max-size) cell_einval)
        (t (random-fill addr size 0) cell_ok)))

;;; ---- the heap functions ---------------------------------------------------------------------------
;;;; As RPCS3 has them (Modules/sys_heap.cpp [RPCS3], facts only): a heap is an id (1 to 1023) whose
;;;; creation's arguments past the name are not used; a block comes from the main region (here the
;;;; PRX arena, alloc.lisp, in 64 KiB granules), memalign's at an alignment of 64 KiB at least, and
;;;; free gives it back. No room answers 0, and is said.

(defconstant sys-heap-max 1024)
(declaim (type (simple-array (unsigned-byte 8) (1024)) *sys-heap-live*)
         (type (unsigned-byte 8) *sys-heap-said*))
(defparameter *sys-heap-live* (make-array 1024 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *sys-heap-said* 0)

(defun sys-heap-reset ()
  (setq *sys-heap-said* 0)
  (dotimes (i sys-heap-max) (setf (aref *sys-heap-live* i) 0)))

(defhle "sysPrxForUser" "_sys_heap_create_heap" ((name u32) (arg2 u32) (arg3 u32) (arg4 u32))
  (:returns u32)
  (let ((id 0))
    (declare (type (unsigned-byte 32) id))
    (loop for i of-type (unsigned-byte 32) from 1 below sys-heap-max
          do (when (= (aref *sys-heap-live* i) 0) (setq id i) (return)))
    (if (= id 0)
        (lib:say 0 "lv2: _sys_heap_create_heap: all " (udec (- sys-heap-max 1)) " heap ids are in use; it answers 0")
        (setf (aref *sys-heap-live* id) 1))
    id))

(defhle "sysPrxForUser" "_sys_heap_delete_heap" ((heap u32))
  (when (< heap sys-heap-max) (setf (aref *sys-heap-live* heap) 0))
  cell_ok)

(defun sys-heap-block (heap size align)
  "SIZE bytes of the main region at ALIGN for heap HEAP -> the address, 0 (said) when there is no room"
  (declare (type (unsigned-byte 32) heap size align))
  (let ((a (arena-alloc *prx-arena* size align)))
    (when (= a 0)
      (lib:say 0 "lv2: a block of heap " (udec heap) ", " (udec size) " bytes at alignment " (udec align)
               ": the main region has no room (" (udec (arena-used-bytes *prx-arena*)) " bytes in use); it answers 0"))
    a))

(defhle "sysPrxForUser" "_sys_heap_malloc" ((heap u32) (size u32))
  (:returns u32)
  (sys-heap-block heap size #x10))

(defhle "sysPrxForUser" "_sys_heap_memalign" ((heap u32) (align u32) (size u32))
  (:returns u32)
  (sys-heap-block heap size (max align #x10000)))

(defhle "sysPrxForUser" "_sys_heap_free" ((heap u32) (addr u32))
  (when (= (arena-free *prx-arena* addr) 0)
    (lib:say 0 "lv2: _sys_heap_free of " (hex addr 8) " (heap " (udec heap) "): no block starts there; nothing is freed"))
  cell_ok)

(defhle "sysPrxForUser" "_sys_heap_alloc_heap_memory" ((heap u32) (size u32))
  (:returns u32)
  (sys-heap-block heap size #x10))

(defhle "sysPrxForUser" "_sys_heap_get_total_free_size" ((heap u32))
  (:returns u32)
  (declare (ignorable heap))
  (let ((sz (arena-size *prx-arena*)) (used (arena-used-bytes *prx-arena*)))
    (if (> sz used) (- sz used) 0)))

(defhle "sysPrxForUser" "_sys_heap_get_mallinfo" ((heap u32) (info u32))
  (declare (ignorable heap))
  (cond ((= info 0) cell_efault)
        (t (unless (logbitp 0 *sys-heap-said*)
             (setq *sys-heap-said* (logior *sys-heap-said* 1))
             (lib:say 0 "lv2: _sys_heap_get_mallinfo: returns zeroed mallinfo (answered CELL_OK)"))
           (guest-fill info 40 0)
           cell_ok)))

(defhle "sysPrxForUser" "_sys_heap_stats" ((heap u32) (stats u32))
  (declare (ignorable heap))
  (cond ((= stats 0) cell_efault)
        (t (unless (logbitp 1 *sys-heap-said*)
             (setq *sys-heap-said* (logior *sys-heap-said* 2))
             (lib:say 0 "lv2: _sys_heap_stats: returns zeroed heap stats (answered CELL_OK)"))
           (guest-fill stats 32 0)
           cell_ok)))

(defhle "sysPrxForUser" "_sys_malloc" ((size u32))
  (:returns u32)
  (sys-heap-block 0 (if (= size 0) 16 size) #x10))

(defhle "sysPrxForUser" "_sys_memalign" ((align u32) (size u32))
  (:returns u32)
  (sys-heap-block 0 (if (= size 0) 16 size) (max align #x10)))

(defhle "sysPrxForUser" "_sys_free" ((addr u32))
  (:returns void)
  (when (/= addr 0) (arena-free *prx-arena* addr))
  nil)

;;; ---- sys_mempool (fixed-block memory pools) ----------------------------------------
;;;; Fixed-size block pools backed by caller chunk or the PRX arena ([RPCS3]
;;;; Modules/sys_mempool.cpp, [CHONKYPS3], facts only). Up to 32 pools of up to
;;;; 1024 blocks each.

(defconstant mempool-max 32)
(defconstant mempool-blk-max 1024)
(defconstant mempool-id-base #x58000000)

(declaim (type (simple-array (unsigned-byte 8) (32)) *mp-used*)
         (type (simple-array (unsigned-byte 32) (32)) *mp-base* *mp-alloc-base* *mp-bsize* *mp-count* *mp-free*)
         (type (simple-array (unsigned-byte 8) (32768)) *mp-bmap*))
(defparameter *mp-used* (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *mp-base* (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *mp-alloc-base* (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *mp-bsize* (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *mp-count* (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *mp-free* (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *mp-bmap* (make-array 32768 :element-type '(unsigned-byte 8) :initial-element 0))

(defun mempool-reset ()
  (dotimes (i mempool-max)
    (setf (aref *mp-used* i) 0 (aref *mp-base* i) 0 (aref *mp-alloc-base* i) 0
          (aref *mp-bsize* i) 0 (aref *mp-count* i) 0 (aref *mp-free* i) 0))
  (dotimes (i 32768) (setf (aref *mp-bmap* i) 0)))

(defun mempool-slot (id)
  (declare (type (unsigned-byte 32) id))
  (let ((s (- (logand id #xFFFFFF) 1)))
    (if (and (= (logand id #xFF000000) mempool-id-base) (>= (logand id #xFFFFFF) 1)
             (< s mempool-max) (/= (aref *mp-used* s) 0))
        s
        mempool-max)))

(defhle "sysPrxForUser" "sys_mempool_create"
    ((pool u32) (chunk u32) (chunk-size u64) (block-size u64) (alignment u64))
  (cond ((= pool 0) cell_efault)
        ((or (= chunk-size 0) (= block-size 0)
             (> chunk-size #xFFFFFFFF) (> block-size #xFFFFFFFF)
             (> alignment #x10000000)
             (and (/= alignment 0) (/= (logand alignment (- alignment 1)) 0)))
         cell_einval)
        (t
         (let* ((al (if (= alignment 0) 16 (ldb (byte 32 0) alignment)))
                (bs-raw (ldb (byte 32 0) block-size)))
           (declare (type (unsigned-byte 32) al bs-raw))
           (when (> bs-raw (- #xFFFFFFFF al)) (return-from hle cell_einval))
           (let* ((stride (logand (wrap 32 (+ bs-raw (- al 1))) (lognot (- al 1))))
                  (csize (ldb (byte 32 0) chunk-size))
                  (pad (if (= chunk 0) 0 (logand (wrap 32 (- al (logand chunk (- al 1)))) (- al 1))))
                  (avail (if (>= pad csize) 0 (- csize pad)))
                  (raw-cnt (if (= stride 0) 0 (floor avail stride))))
             (declare (type (unsigned-byte 32) stride csize pad avail raw-cnt))
             (when (= raw-cnt 0) (return-from hle cell_einval))
             (let ((slot mempool-max))
               (declare (type (unsigned-byte 32) slot))
               (dotimes (i mempool-max)
                 (when (and (= slot mempool-max) (= (aref *mp-used* i) 0)) (setq slot i)))
               (when (= slot mempool-max) (return-from hle cell_enomem))
               (let* ((cnt (min raw-cnt mempool-blk-max))
                      (alloc (if (/= chunk 0) chunk (arena-alloc *prx-arena* csize (max al 16))))
                      (base (if (/= chunk 0) (wrap 32 (+ chunk pad)) alloc)))
                 (declare (type (unsigned-byte 32) cnt alloc base))
                 (when (= alloc 0) (return-from hle cell_enomem))
                 (when (> raw-cnt mempool-blk-max)
                   (lib:say 0 "lv2: sys_mempool_create: clamping pool block count from "
                            (udec raw-cnt) " to " (udec mempool-blk-max)))
                 (setf (aref *mp-used* slot) (if (/= chunk 0) 2 1)
                       (aref *mp-base* slot) base (aref *mp-alloc-base* slot) alloc
                       (aref *mp-bsize* slot) stride
                       (aref *mp-count* slot) cnt (aref *mp-free* slot) cnt)
                 (dotimes (k cnt) (setf (aref *mp-bmap* (+ (* slot mempool-blk-max) k)) 0))
                 (mem-write 32 pool (logior mempool-id-base (+ slot 1)))
                 cell_ok)))))))

(defhle "sysPrxForUser" "sys_mempool_destroy" ((pool u32))
  (let ((s (mempool-slot pool)))
    (cond ((= s mempool-max) cell_esrch)
          (t (when (= (aref *mp-used* s) 1) (arena-free *prx-arena* (aref *mp-alloc-base* s)))
             (setf (aref *mp-used* s) 0 (aref *mp-base* s) 0 (aref *mp-alloc-base* s) 0
                   (aref *mp-count* s) 0 (aref *mp-free* s) 0)
             (hle-retry-wake pool)
             cell_ok))))

(defun mempool-take (pool)
  (declare (type (unsigned-byte 32) pool))
  (let ((s (mempool-slot pool)))
    (when (= s mempool-max) (return-from mempool-take 0))
    (dotimes (k (aref *mp-count* s) 0)
      (let ((idx (+ (* s mempool-blk-max) k)))
        (when (= (aref *mp-bmap* idx) 0)
          (setf (aref *mp-bmap* idx) 1
                (aref *mp-free* s) (- (aref *mp-free* s) 1))
          (return (wrap 32 (+ (aref *mp-base* s) (* k (aref *mp-bsize* s))))))))))

(defhle "sysPrxForUser" "sys_mempool_allocate_block" ((pool u32))
  (:returns u32)
  (let ((s (mempool-slot pool)))
    (cond ((= s mempool-max) 0)
          (t (let ((blk (mempool-take pool)))
               (if (/= blk 0) blk (hle-retry cpu pool)))))))

(defhle "sysPrxForUser" "sys_mempool_try_allocate_block" ((pool u32))
  (:returns u32)
  (mempool-take pool))

(defhle "sysPrxForUser" "sys_mempool_free_block" ((pool u32) (block u32))
  (:returns void)
  (let ((s (mempool-slot pool)))
    (when (and (< s mempool-max) (>= block (aref *mp-base* s)) (> (aref *mp-bsize* s) 0))
      (let* ((off (- block (aref *mp-base* s)))
             (k (floor off (aref *mp-bsize* s))))
        (when (and (= (mod off (aref *mp-bsize* s)) 0) (< k (aref *mp-count* s)))
          (let ((idx (+ (* s mempool-blk-max) k)))
            (when (/= (aref *mp-bmap* idx) 0)
              (setf (aref *mp-bmap* idx) 0
                    (aref *mp-free* s) (+ (aref *mp-free* s) 1))
              (hle-retry-wake pool)))))))
  nil)

(defhle "sysPrxForUser" "sys_mempool_get_count" ((pool u32))
  (:returns u64)
  (let ((s (mempool-slot pool)))
    (if (= s mempool-max) 0 (aref *mp-free* s))))
