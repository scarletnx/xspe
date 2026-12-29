;;;; gcm_stream.lisp - Track D (#5169): verify PS3 RSX gcm-service runs outside sched_lock on a :STREAM unit worker thread.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Lowered with hostmode.lisp (:threads-host) and XSPE_LV2 on real OS threads:
;;;;   1. Enables host mode (4-core concplan topology so RSX-WORK selects :THREAD),
;;;;      SCHED-LOCK-CHECK-SET 1, and SCHED-LOCK-PROF-SET 1.
;;;;   2. Boots a real PPU guest thread that calls _cellGcmInitBody, cellGcmSetDisplayBuffer,
;;;;      cellGcmResetFlipStatus, writes a frame (clear + NV406E_SET_REFERENCE 7 + flip) into the
;;;;      default command buffer, flushes via cellGcmSetFlip, polls cellGcmGetFlipStatus with
;;;;      sys_timer_usleep until vblank completes the flip, and exits cleanly.
;;;;   3. Instruments RSX-EVENT to assert (HOST-SCHED-HELD) == 0 on every clear, flip, and vblank
;;;;      callback — proving RSX drawing & presentation execute outside sched_lock on slot 16.
;;;;   4. The driver's thread, asleep in its lock-wait, hears at once of an immediate flip and of a handler's thread to
;;;;      start; and its question for a look at the window (GCM-WINDOW-ASK) is the RSX thread's to do, draws nothing of
;;;;      a stopped run's queue, and is an item of the RSX's on the driver's own thread where the RSX has none.

(in-package :sys.ps3.lv2)

(defconstant +rsx-prog-code+ #x00010000)
(defconstant +rsx-prog-data+ #x00200000)
(defconstant +rsx-ctxp+ #x00200700)
(defconstant +rsx-io+ #x30100000)

(declaim (type (unsigned-byte 32) *rsx-ev-locked* *rsx-ev-clears* *rsx-ev-flips* *rsx-ev-vblanks*)
         (type (unsigned-byte 32) *report-held*) (type ppu *cpu*))
(defparameter *report-held* 99)
(defparameter *rsx-ev-locked* 0)
(defparameter *rsx-ev-clears* 0)
(defparameter *rsx-ev-flips* 0)
(defparameter *rsx-ev-vblanks* 0)
(defvar *cpu* (make-ppu))

(defun rsx-event (rsx kind)
  "Test hook: runs on the RSX :STREAM worker thread; assert sched_lock is NOT held."
  (declare (type rsx rsx) (type u8 kind))
  (when (/= (host-sched-held) 0)
    (setq *rsx-ev-locked* (+ *rsx-ev-locked* 1)))
  (cond ((= kind +rsx-event-zpass-report+) (rsx-zpass-enqueue rsx 37))
        ((and (= kind +rsx-event-report-sync+) (> *rsx-zpass-n* 0))
         (setq *report-held* (host-sched-held))
         (rsx-zpass-publish))
        ((= kind +rsx-event-clear+) (setq *rsx-ev-clears* (+ *rsx-ev-clears* 1)))
        ((= kind +rsx-event-flip+) (setq *rsx-ev-flips* (+ *rsx-ev-flips* 1)))
        ((= kind +rsx-event-vblank+) (setq *rsx-ev-vblanks* (+ *rsx-ev-vblanks* 1))))
  nil)

;; the looks at the window: how many, the last one's thread and whether it held the lock, the frames it was given
(declaim (type (unsigned-byte 32) *looks* *look-who* *look-held*) (type (unsigned-byte 64) *look-frames*))
(defparameter *looks* 0)
(defparameter *look-who* 0)
(defparameter *look-held* 0)
(defparameter *look-frames* 0)

(defun gcm-window-turn (frames)
  "the test's window: asked to close from the second look on"
  (declare (type (unsigned-byte 64) frames))
  (setq *looks* (+ *looks* 1) *look-who* (host-sched-self) *look-held* (host-sched-held) *look-frames* frames)
  (>= *looks* 2))

(defun driver-told (flips)
  "the lock held: sleep as the driver's thread does, but for two seconds a turn, until the RSX has flipped more than
   FLIPS times (FLIPS 0: until a handler's thread was started) -> 1 when it was told of it, 0 when only its tick
   showed it"
  (declare (type (unsigned-byte 64) flips))
  (let ((t0 (host-sched-usec)))
    (declare (type (unsigned-byte 64) t0))
    (loop
      (when (if (= flips 0) (/= *plat-handler* ppu-thread-max) (> (rsx-flips *gcm-rsx*) flips)) (return))
      (sched-lock-wait thread-max 2000000 +sched-lc-loop+))
    (if (< (wrap 64 (- (host-sched-usec) t0)) 1000000) 1 0)))

(defun look-done ()
  "the lock not held: wait until the RSX's thread has done the look it was asked for"
  (loop
    (sched-lock-enter +sched-lc-loop+)
    (let ((done (and (= *gcm-window-asked* 0) (= *rsx-work-completed* *rsx-work-submitted*))))
      (sched-lock-leave)
      (when done (return nil)))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *rsx-frame-source*
    `((NV4097_SET_SURFACE_CLIP_HORIZONTAL ,(ash 64 16) ,(ash 32 16) #x128 256 0)
      (NV4097_SET_COLOR_CLEAR_VALUE #xFF204080)
      (NV4097_SET_CLEAR_RECT_HORIZONTAL ,(ash 64 16) ,(ash 32 16))
      (NV4097_CLEAR_SURFACE #xF0)
      (NV4097_SET_CONTEXT_DMA_REPORT #x66626660)
      (NV4097_GET_REPORT #x01000080)
      (NV406E_SET_REFERENCE 7)))

  (defun rsx-hcall (mod name)
    (let ((a (hle-thunk-address (hfn-index (find-hle-fn mod name)))))
      `((lis 0 ,(ash a -16)) (ori 0 0 ,(logand a #xFFFF)) (mtctr 0) (bctrl))))

  (defun rsx-li32 (reg val)
    `((lis ,reg ,(ash val -16)) (ori ,reg ,reg ,(logand val #xFFFF))))

  (defparameter *rsx-frame-words* (rsx-assemble 0 *rsx-frame-source*))
  (defparameter *rsx-ref1-words* (rsx-assemble 0 '((NV406E_SET_REFERENCE #x11))))
  (defparameter *rsx-ref2-words* (rsx-assemble 0 '((NV406E_SET_REFERENCE #x22))))
  (defparameter *rsx-user-words* (rsx-assemble 0 '((GCM_SET_USER_COMMAND 5))))

  (defparameter *rsx-guest-asm*
    `(main
      ;; _cellGcmInitBody(+rsx-ctxp+, #x10000, #x100000, +rsx-io+)
      ,@(rsx-li32 3 +rsx-ctxp+)
      ,@(rsx-li32 4 #x10000)
      ,@(rsx-li32 5 #x100000)
      ,@(rsx-li32 6 +rsx-io+)
      ,@(rsx-hcall "cellGcmSys" "_cellGcmInitBody")
      ;; cellGcmSetDisplayBuffer(0, 0, 256, 64, 32)
      (li 3 0) (li 4 0) (li 5 256) (li 6 64) (li 7 32)
      ,@(rsx-hcall "cellGcmSys" "cellGcmSetDisplayBuffer")
      ;; cellGcmResetFlipStatus()
      ,@(rsx-hcall "cellGcmSys" "cellGcmResetFlipStatus")
      ;; r28 = *+rsx-ctxp+ (default context ptr), r29 = context->current
      ,@(rsx-li32 27 +rsx-ctxp+)
      (lwz 28 0 27)
      (lwz 29 8 28)
      ;; Copy pre-loaded *rsx-frame-words* from (+rsx-prog-data+ #x100) into context->current
      ,@(rsx-li32 26 (+ +rsx-prog-data+ #x100))
      (li 25 ,(length *rsx-frame-words*))
      copy-loop
      (lwz 24 0 26)
      (stw 24 0 29)
      (addi 26 26 4)
      (addi 29 29 4)
      (addi 25 25 -1)
      (cmpwi 25 0)
      (bne copy-loop)
      (stw 29 8 28)
      ;; cellGcmSetFlip(context, 0) -> writes flip cmd and kicks RSX worker outside sched_lock
      (mr 3 28)
      (li 4 0)
      ,@(rsx-hcall "cellGcmSys" "cellGcmSetFlip")
      ;; Poll cellGcmGetFlipStatus() with 2 ms sleeps until vblank finishes the flip (status == 0)
      (li 25 50)
      poll-loop
      ,@(rsx-hcall "cellGcmSys" "cellGcmGetFlipStatus")
      (cmpwi 3 0)
      (beq done)
      (li 3 2000)
      (li 11 141)
      (sc 0)
      (addi 25 25 -1)
      (cmpwi 25 0)
      (bne poll-loop)
      done
      ;; Save final flip status to (+rsx-prog-data+ #x80) and exit cleanly via sys_ppu_thread_exit
      ,@(rsx-li32 27 +rsx-prog-data+)
      (stw 3 #x80 27)
      (li 3 0)
      (li 11 41)
      (sc 0))))

(defmacro define-rsx-test-data ()
  (let ((code (ppu-assemble *rsx-guest-asm* +rsx-prog-code+)))
    `(progn
       (declaim (type (simple-array (unsigned-byte 32) (,(length *rsx-frame-words*))) *rsx-test-frame*)
                (type (simple-array (unsigned-byte 32) (,(length *rsx-ref1-words*))) *rsx-test-ref1*)
                (type (simple-array (unsigned-byte 32) (,(length *rsx-ref2-words*))) *rsx-test-ref2*)
                (type (simple-array (unsigned-byte 32) (,(length *rsx-user-words*))) *rsx-test-user*)
                (type (simple-array (unsigned-byte 32) (,(length code))) *rsx-test-code*))
       (defparameter *rsx-test-frame*
         (make-array ,(length *rsx-frame-words*) :element-type '(unsigned-byte 32)
                                                 :initial-contents ',*rsx-frame-words*))
       (defparameter *rsx-test-ref1*
         (make-array ,(length *rsx-ref1-words*) :element-type '(unsigned-byte 32)
                                                :initial-contents ',*rsx-ref1-words*))
       (defparameter *rsx-test-ref2*
         (make-array ,(length *rsx-ref2-words*) :element-type '(unsigned-byte 32)
                                                :initial-contents ',*rsx-ref2-words*))
       (defparameter *rsx-test-user*
         (make-array ,(length *rsx-user-words*) :element-type '(unsigned-byte 32)
                                                :initial-contents ',*rsx-user-words*))
       (defparameter *rsx-test-code*
         (make-array ,(length code) :element-type '(unsigned-byte 32)
                                    :initial-contents ',code)))))
(define-rsx-test-data)

(defun show-u32 (label x)
  (declare (type (unsigned-byte 64) x))
  (host-write-string label)
  (host-write-string " ")
  (host-write-hex x 8)
  (host-newline))

(defun run-gcm-stream-frame (det)
  "Reset LV2, configure 4-core host mode (DET=1 for inline deterministic, DET=0 for default-ON worker),
   boot the PPU guest frame program, and run until exit."
  (declare (type (unsigned-byte 8) det))
  (hle-reset)
  (hle-install-thunks)
  (setq *report-held* 99
        *rsx-ev-locked* 0
        *rsx-ev-clears* 0
        *rsx-ev-flips* 0
        *rsx-ev-vblanks* 0)
  (sched-host-set 1)
  (sched-conc-set-deterministic det)
  (setf (ccrt-nclusters *sched-conc-table*) 1
        (ccrt-total-cores *sched-conc-table*) 4)
  (sched-conc-set-cluster 0 0 4 4000 15 0)
  (sched-lock-check-set 1)
  (sched-lock-prof-reset)
  (sched-lock-prof-set 1)
  ;; Load guest PPU code and pre-assembled RSX frame words
  (dotimes (i (length *rsx-test-code*))
    (mem-write 32 (+ +rsx-prog-code+ (* 4 i)) (aref *rsx-test-code* i)))
  (dotimes (i (length *rsx-test-frame*))
    (mem-write 32 (+ +rsx-prog-data+ #x100 (* 4 i)) (aref *rsx-test-frame* i)))
  (mem-write 32 (+ +rsx-prog-data+ #x80) #xFFFFFFFF)
  (let ((stack (arena-alloc *stack-arena* #x10000 #x1000)))
    (hle-init-main-thread 0 stack #x10000 1000)
    (dotimes (i 32) (setf (aref (ppu-gpr *cpu*) i) 0))
    (setf (ppu-exc *cpu*) 0)
    (call-hle "sysPrxForUser" "sys_initialize_tls" *cpu* (ppu-thread-current-id) +rsx-prog-data+ 0 #x20)
    (setf (aref (ppu-gpr *cpu*) 1) (- (+ stack #x10000) #x70)
          (ppu-lr *cpu*) (hle-thunk-address (hle-index "sysPrxForUser" "sys_process_exit"))
          (ppu-pc *cpu*) +rsx-prog-code+
          (ppu-npc *cpu*) +rsx-prog-code+))
  (setq *sched-until* (+ (clock-now) 5000000))
  (sched-run *cpu* 10000000)
  nil)

(define-entry main "main" ()
  (setq lib:*fmt-verbose* 0)              ; the log names a move of the RSX's unit with the time it measured
  ;; 1. Deterministic inline mode (--deterministic): even on a 4-core host, RSX stays
  ;;    inline and spawns zero workers. The FIFO releases sched_lock for report publication.
  (run-gcm-stream-frame 1)
  (show-u32 "det thread" *rsx-work-thread*)
  (show-u32 "det unit host" (aref *unit-host* (aref *unit-worker* 16)))
  (show-u32 "det report locked" *report-held*)
  (show-u32 "det report value" (mem-read 32 (+ *gcm-labels* #x1488)))
  (show-u32 "det ev clears" *rsx-ev-clears*)
  (show-u32 "det ev flips" *rsx-ev-flips*)
  (show-u32 "det flip status" (mem-read 32 (+ +rsx-prog-data+ #x80)))
  (show-u32 "det flips" (rsx-flips *gcm-rsx*))
  (show-u32 "det ref" (mem-read 32 (+ *gcm-control* 8)))

  ;; 2. Default-ON 4-core non-deterministic host (#5381): RSX executes on worker thread outside sched_lock.
  (run-gcm-stream-frame 0)
  ;; Regression (#5169): verify +rsx-op-run+ is NEVER skipped when +rsx-op-imm-flip+ sits at the tail
  ;; of *rsx-work-q* (or behind [+rsx-op-run+, +rsx-op-imm-flip+]), while consecutive tail +rsx-op-run+
  ;; kicks still coalesce. Runs under sched_lock with the live slot-16 worker thread active.
  (let ((saved-stop *sched-stop*)
        (imm1-ref 0) (imm1-caught 0)
        (kick-q1 0) (kick-q2 0)
        (imm2-ref 0) (imm2-caught 0)
        (told-flip 0) (told-handler 0)
        (stopped-q 0) (stopped-looks 0) (closed1 0) (closed2 0) (look-who 0) (closed3 0) (self-looks 0))
    (declare (type (unsigned-byte 8) saved-stop)
             (type (unsigned-byte 32) imm1-ref imm1-caught kick-q1 kick-q2 imm2-ref imm2-caught told-flip told-handler
                   stopped-q stopped-looks closed1 closed2 look-who closed3 self-looks))
    (sched-lock-enter +sched-lc-unit-sync+)
    (setq *sched-stop* sched-stop-running)
    ;; Case A: queue +rsx-op-imm-flip+, immediately write FIFO (SET_REFERENCE #x11), then gcm-service
    (rsx-work-push-locked +rsx-op-imm-flip+ 0)
    (let* ((put (mem-read 32 *gcm-control*))
           (ea (rsx-io *gcm-rsx* put)))
      (declare (type (unsigned-byte 32) put ea))
      (dotimes (i (length *rsx-test-ref1*))
        (mem-write 32 (+ ea (* 4 i)) (aref *rsx-test-ref1* i)))
      (mem-write 32 *gcm-control* (+ put (* 4 (length *rsx-test-ref1*)))))
    (gcm-service)
    (setq imm1-ref (mem-read 32 (+ *gcm-control* 8))
          imm1-caught (if (= (mem-read 32 *gcm-control*) (mem-read 32 (+ *gcm-control* 4))) 1 0))
    ;; Case B: queue [+rsx-op-run+, +rsx-op-imm-flip+], write FIFO (SET_REFERENCE #x22), kick twice, then gcm-service
    (rsx-work-push-locked +rsx-op-run+ gcm-service-budget)
    (rsx-work-push-locked +rsx-op-imm-flip+ 0)
    (let* ((put (mem-read 32 *gcm-control*))
           (ea (rsx-io *gcm-rsx* put)))
      (declare (type (unsigned-byte 32) put ea))
      (dotimes (i (length *rsx-test-ref2*))
        (mem-write 32 (+ ea (* 4 i)) (aref *rsx-test-ref2* i)))
      (mem-write 32 *gcm-control* (+ put (* 4 (length *rsx-test-ref2*)))))
    (gcm-service-kick)
    (setq kick-q1 *rsx-work-q-count*)
    (gcm-service-kick)
    (setq kick-q2 *rsx-work-q-count*)
    (gcm-service)
    (setq imm2-ref (mem-read 32 (+ *gcm-control* 8))
          imm2-caught (if (= (mem-read 32 *gcm-control*) (mem-read 32 (+ *gcm-control* 4))) 1 0))
    ;; the driver's thread hears of an immediate flip, and of a handler's thread to start after a FIFO run with no flip
    (let ((flips (rsx-flips *gcm-rsx*)))
      (declare (type (unsigned-byte 64) flips))
      (rsx-work-push-locked +rsx-op-imm-flip+ 0)
      (setq told-flip (driver-told flips)))
    (rsx-work-sync-locked)
    (setq *gcm-user-handler* +rsx-prog-code+)   ; its thread is never run here
    (let* ((put (mem-read 32 *gcm-control*))
           (ea (rsx-io *gcm-rsx* put)))
      (declare (type (unsigned-byte 32) put ea))
      (dotimes (i (length *rsx-test-user*))
        (mem-write 32 (+ ea (* 4 i)) (aref *rsx-test-user* i)))
      (mem-write 32 *gcm-control* (+ put (* 4 (length *rsx-test-user*)))))
    (rsx-work-push-locked +rsx-op-run+ gcm-service-budget)
    (setq told-handler (driver-told 0))
    (rsx-work-sync-locked)
    ;; the window. A run that stopped with work in the RSX's queue: the driver's question leaves it there
    (rsx-work-push-locked +rsx-op-report-sync+ 0)
    (setq *sched-stop* sched-stop-max-steps)
    (sched-lock-leave)
    (gcm-window-ask)
    (sched-lock-enter +sched-lc-loop+)
    (setq stopped-q *rsx-work-q-count* stopped-looks *looks*
          *sched-stop* sched-stop-running)
    (sched-unit-wake 16)
    (rsx-work-sync-locked)
    (sched-lock-leave)
    ;; beside a run that goes on, the RSX's thread looks, and a later question hears that the window was closed
    (setq closed1 (if (gcm-window-ask) 1 0))
    (look-done)
    (gcm-window-ask)
    (look-done)
    (setq look-who *look-who* closed2 (if (gcm-window-ask) 1 0))
    (look-done)
    ;; no thread of its own: the driver's looks itself, in its turn of the RSX's work
    (sched-lock-enter +sched-lc-loop+)
    (setq *rsx-work-thread* 0 *gcm-window-closed* 0 self-looks *looks*)
    (sched-lock-leave)
    (setq closed3 (if (gcm-window-ask) 1 0))
    (sched-lock-enter +sched-lc-loop+)
    (setq self-looks (- *looks* self-looks) *rsx-work-thread* 1)
    (setq *sched-stop* saved-stop)
    (let ((w (aref *unit-worker* 16)))
      (declare (type (unsigned-byte 32) w))
      (sched-lock-signal (unit-who w))
      (loop while (and (= (aref *unit-host* w) 1) (= (aref *unit-parked* w) 0)) do
        (sched-lock-wait thread-max 1000 +sched-lc-loop+))
      (sched-lock-leave)
      (sched-lock-prof-set 0)
      (sched-lock-check-set 0)
      (sched-host-set 0)
      (show-u32 "stop" *sched-stop*)
      (show-u32 "rsx unit host" (aref *unit-host* w))
      (show-u32 "rsx on an SPU's worker" (if (< w 16) 1 0)))
    (show-u32 "rsx thread" *rsx-work-thread*)
    (show-u32 "report locked" *report-held*)
    (show-u32 "report value" (mem-read 32 (+ *gcm-labels* #x1488)))
    (show-u32 "ev locked" *rsx-ev-locked*)
    (show-u32 "ev clears" *rsx-ev-clears*)
    (show-u32 "ev flips" *rsx-ev-flips*)
    (show-u32 "ev vblanks>=1" (if (>= *rsx-ev-vblanks* 1) 1 0))
    (show-u32 "flip status" (mem-read 32 (+ +rsx-prog-data+ #x80)))
    (show-u32 "flips" (rsx-flips *gcm-rsx*))
    (show-u32 "ref" (mem-read 32 (+ *gcm-control* 8)))
    (show-u32 "clear r" (f32-bits (gfx-clear-r (rsx-gfx *gcm-rsx*))))
    (show-u32 "label 1" (mem-read 32 (+ *gcm-labels* #x10)))
    (show-u32 "imm1 ref" imm1-ref)
    (show-u32 "imm1 caught" imm1-caught)
    (show-u32 "kick q1" kick-q1)
    (show-u32 "kick q2" kick-q2)
    (show-u32 "imm2 ref" imm2-ref)
    (show-u32 "imm2 caught" imm2-caught)
    (show-u32 "told of a flip" told-flip)
    (show-u32 "told of a handler" told-handler)
    (show-u32 "asked at a stop: queued" stopped-q)
    (show-u32 "asked at a stop: looks" stopped-looks)
    (show-u32 "asked: closed at first" closed1)
    (show-u32 "asked: a unit's thread looks" (if (> look-who thread-max) 1 0))
    (show-u32 "asked: closed then" closed2)
    (show-u32 "no thread: looks" self-looks)
    (show-u32 "no thread: the driver looks" (if (= *look-who* thread-max) 1 0))
    (show-u32 "no thread: closed" closed3)
    (show-u32 "closed: left once told" *gcm-window-closed*)
    (show-u32 "look: lock held" *look-held*)
    (show-u32 "look: frames" *look-frames*)
    (host-write-string "lower_gcm_stream: PASS")
    (host-newline))
  nil)

#-ctil (main)
