;;;; csync.lisp - cellSync (libsync): the mutex.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A CellSyncMutex is one word of the game's memory, two u16 counters: at
;;;; 0 the locks released (rel), at 2 the locks asked for (acq). A lock
;;;; takes the next ticket (acq, which it advances) and holds the mutex once
;;;; rel reaches its ticket: the lockers get it in the order they asked. An
;;;; unlock advances rel. A trylock takes its ticket only when nobody holds
;;;; or waits (rel = acq). The layout, the checks and the codes follow
;;;; RPCS3's Modules/cellSync.h and cellSync.cpp [RPCS3] (facts only).
;;;;
;;;; libsync runs in the game's process, on the PPU and, with its own code,
;;;; on the SPUs: both sides change the word with their reservations. So
;;;; each change here is a compare-and-swap of the whole word in the stripe
;;;; of its 128-byte line (core's line-locked), atomic with a stwcx. and
;;;; with an SPU's putllc of the line.
;;;;
;;;; libsync's lock spins until its turn comes. Here the thread takes its
;;;; ticket, then waits by making the call again (hle-retry); an unlock
;;;; through the HLE wakes the waiters at once, one from an SPU is seen at
;;;; the next retry.
;;;;
;;;; cellSync's LF queue, as SPURS uses it, is in spurs.lisp.

(in-package :sys.ps3.lv2)

(defconstant cell_sync_error_busy #x8041010A)

;; a thread between the two steps of a lock: the mutex it has a ticket of
;; (0: none) and the ticket
(declaim (type (simple-array (unsigned-byte 32) (128)) *csync-lock-mutex*)
         (type (simple-array (unsigned-byte 16) (128)) *csync-lock-ticket*))
(defparameter *csync-lock-mutex* (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *csync-lock-ticket* (make-array 128 :element-type '(unsigned-byte 16) :initial-element 0))

(defun csync-reset ()
  (dotimes (i ppu-thread-max)
    (setf (aref *csync-lock-mutex* i) 0 (aref *csync-lock-ticket* i) 0)))

(defun csync-cas (ea old new)
  "the word at EA is OLD: it becomes NEW -> T; else nothing is written"
  (declare (type (unsigned-byte 32) ea old new))
  (let ((ok (= (core::line-cas ea (mem-cas 32 ea old new)) 1)))
    (when ok (line-stored ea))
    ok))

(defun csync-cas64 (ea old new)
  "the 64-bit doubleword at EA is OLD: it becomes NEW -> T; else nothing is written"
  (declare (type (unsigned-byte 32) ea) (type (unsigned-byte 64) old new))
  (let ((ok (= (core::line-cas ea (mem-cas 64 ea old new)) 1)))
    (when ok (line-stored ea))
    ok))

(defun csync-mutex-error (mutex)
  (declare (type (unsigned-byte 32) mutex))
  (cond ((= mutex 0) cell_sync_error_null_pointer)
        ((/= (logand mutex 3) 0) cell_sync_error_align)
        (t cell_ok)))

(defmacro csync-rel (word) `(ldb (byte 16 16) ,word))
(defmacro csync-acq (word) `(ldb (byte 16 0) ,word))

(defun csync-mutex-ticket (mutex)
  "take the next ticket of MUTEX: acq advances -> its value before"
  (declare (type (unsigned-byte 32) mutex))
  (loop
    (let ((w (mem-read 32 mutex)))
      (when (csync-cas mutex w (logior (ash (csync-rel w) 16) (wrap 16 (+ (csync-acq w) 1))))
        (return (csync-acq w))))))

(defhle "cellSync" "cellSyncMutexInitialize" ((mutex u32))
  (let ((e (csync-mutex-error mutex)))
    (when (= e cell_ok)
      (loop (when (csync-cas mutex (mem-read 32 mutex) 0) (return))))
    e))

(defhle "cellSync" "cellSyncMutexLock" ((mutex u32))
  (let ((e (csync-mutex-error mutex)) (me *thr-current*))
    (cond ((/= e cell_ok) e)
          (t ;; the first call takes the ticket; a call made again has it
             (when (/= (aref *csync-lock-mutex* me) mutex)
               (setf (aref *csync-lock-ticket* me) (csync-mutex-ticket mutex)
                     (aref *csync-lock-mutex* me) mutex))
             (cond ((= (csync-rel (mem-read 32 mutex)) (aref *csync-lock-ticket* me))
                    (setf (aref *csync-lock-mutex* me) 0)
                    cell_ok)
                   (t (hle-retry cpu mutex)))))))

(defhle "cellSync" "cellSyncMutexTryLock" ((mutex u32))
  (let ((e (csync-mutex-error mutex)))
    (if (/= e cell_ok)
        e
        (loop
          (let ((w (mem-read 32 mutex)))
            (cond ((/= (csync-rel w) (csync-acq w)) (return cell_sync_error_busy))
                  ((csync-cas mutex w (logior (ash (csync-rel w) 16) (wrap 16 (+ (csync-acq w) 1))))
                   (return cell_ok))))))))

(defhle "cellSync" "cellSyncMutexUnlock" ((mutex u32))
  (let ((e (csync-mutex-error mutex)))
    (when (= e cell_ok)
      (loop
        (let ((w (mem-read 32 mutex)))
          (when (csync-cas mutex w (logior (ash (wrap 16 (+ (csync-rel w) 1)) 16) (csync-acq w)))
            (return))))
      (hle-retry-wake mutex))
    e))

;;; ---- CellSyncBarrier, CellSyncRwm, CellSyncQueue ---------------------------------
;;;; Atomic PPU/SPU synchronization primitives over guest memory ([RPCS3]
;;;; Modules/cellSync.h, cellSync.cpp, [CHONKYPS3], facts only).
;;;;   CellSyncBarrier (4 bytes, 4-aligned): u16 value (notified), u16 count (total)
;;;;   CellSyncRwm (16 bytes, 16-aligned):   u32 ctrl (u16 readers, u16 writers), u32 size, u64 buffer
;;;;   CellSyncQueue (32 bytes, 32-aligned): u64 ctrl (u32 x0: 8b pop-lock + 24b next,
;;;;                                         u32 x4: 8b push-lock + 24b count), u32 size, u32 depth,
;;;;                                         u64 buffer, u64 reserved

(define-guest-struct cell-sync-rwm
  (ctrl u32) (size u32) (buffer u64))

(define-guest-struct cell-sync-queue
  (ctrl u64) (size u32) (depth u32) (buffer u64) (reserved u64))

(defun csync-barrier-error (barrier)
  (declare (type (unsigned-byte 32) barrier))
  (cond ((= barrier 0) cell_sync_error_null_pointer)
        ((/= (logand barrier 3) 0) cell_sync_error_align)
        (t cell_ok)))

(defhle "cellSync" "cellSyncBarrierInitialize" ((barrier u32) (total-count u16))
  (let ((e (csync-barrier-error barrier)))
    (cond ((/= e cell_ok) e)
          ((or (= total-count 0) (> total-count #x7FFF)) cell_sync_error_inval)
          (t (loop (when (csync-cas barrier (mem-read 32 barrier) total-count) (return)))
             cell_ok))))

(defun csync-barrier-notify-step (barrier)
  (declare (type (unsigned-byte 32) barrier))
  (let ((e (csync-barrier-error barrier)))
    (when (/= e cell_ok) (return-from csync-barrier-notify-step e))
    (loop
      (let* ((w (mem-read 32 barrier))
             (val (ldb (byte 16 16) w))
             (cnt (ldb (byte 16 0) w)))
        (declare (type (unsigned-byte 32) w val cnt))
        (cond ((= cnt 0) (return cell_sync_error_inval))
              ((logbitp 15 val) (return cell_sync_error_busy))
              (t (let* ((nval1 (+ val 1))
                        (nval (if (= nval1 cnt) (logior #x8000 nval1) nval1)))
                   (declare (type (unsigned-byte 32) nval1 nval))
                   (when (csync-cas barrier w (logior (ash (wrap 16 nval) 16) cnt))
                     (hle-retry-wake barrier)
                     (return cell_ok)))))))))

(defhle "cellSync" "cellSyncBarrierTryNotify" ((barrier u32))
  (csync-barrier-notify-step barrier))

(defhle "cellSync" "cellSyncBarrierNotify" ((barrier u32))
  (let ((r (csync-barrier-notify-step barrier)))
    (if (= r cell_sync_error_busy) (hle-retry cpu barrier) r)))

(defun csync-barrier-wait-step (barrier)
  (declare (type (unsigned-byte 32) barrier))
  (let ((e (csync-barrier-error barrier)))
    (when (/= e cell_ok) (return-from csync-barrier-wait-step e))
    (loop
      (let* ((w (mem-read 32 barrier))
             (val (ldb (byte 16 16) w))
             (cnt (ldb (byte 16 0) w)))
        (declare (type (unsigned-byte 32) w val cnt))
        (cond ((not (logbitp 15 val)) (return cell_sync_error_busy))
              (t (let* ((rem (- (logand val #x7FFF) 1))
                        (nval (if (= rem 0) 0 (logior #x8000 rem))))
                   (declare (type (unsigned-byte 32) rem nval))
                   (when (csync-cas barrier w (logior (ash (wrap 16 nval) 16) cnt))
                     (hle-retry-wake barrier)
                     (return cell_ok)))))))))

(defhle "cellSync" "cellSyncBarrierTryWait" ((barrier u32))
  (csync-barrier-wait-step barrier))

(defhle "cellSync" "cellSyncBarrierWait" ((barrier u32))
  (let ((r (csync-barrier-wait-step barrier)))
    (if (= r cell_sync_error_busy) (hle-retry cpu barrier) r)))

;;; ---- CellSyncRwm -----------------------------------------------------------------

(defun csync-rwm-error (rwm)
  (declare (type (unsigned-byte 32) rwm))
  (cond ((= rwm 0) cell_sync_error_null_pointer)
        ((/= (logand rwm 15) 0) cell_sync_error_align)
        (t cell_ok)))

(defhle "cellSync" "cellSyncRwmInitialize" ((rwm u32) (buffer u32) (buffer-size u32))
  (let ((e (csync-rwm-error rwm)))
    (cond ((/= e cell_ok) e)
          ((= buffer 0) cell_sync_error_null_pointer)
          ((/= (logand buffer 127) 0) cell_sync_error_align)
          ((or (= buffer-size 0) (/= (logand buffer-size 127) 0) (> buffer-size #x4000))
           cell_sync_error_inval)
          (t (guest-fill rwm (guest-sizeof cell-sync-rwm) 0)
             (guest-set cell-sync-rwm size rwm buffer-size)
             (guest-set cell-sync-rwm buffer rwm buffer)
             (loop (when (csync-cas rwm (mem-read 32 rwm) 0) (return)))
             cell_ok))))

(defun csync-rwm-read-try (rwm buffer)
  (declare (type (unsigned-byte 32) rwm buffer))
  (let ((e (csync-rwm-error rwm)))
    (when (/= e cell_ok) (return-from csync-rwm-read-try e))
    (when (= buffer 0) (return-from csync-rwm-read-try cell_sync_error_null_pointer))
    (loop
      (let* ((w (mem-read 32 rwm)) (rd (ldb (byte 16 16) w)) (wr (ldb (byte 16 0) w)))
        (declare (type (unsigned-byte 32) w rd wr))
        (cond ((/= wr 0) (return cell_sync_error_busy))
              ((csync-cas rwm w (logior (ash (wrap 16 (+ rd 1)) 16) wr))
               (guest-copy buffer (ldb (byte 32 0) (guest-ref cell-sync-rwm buffer rwm))
                           (guest-ref cell-sync-rwm size rwm))
               (loop
                 (let ((w2 (mem-read 32 rwm)))
                   (when (csync-cas rwm w2 (logior (ash (wrap 16 (- (ldb (byte 16 16) w2) 1)) 16)
                                                   (ldb (byte 16 0) w2)))
                     (return))))
               (hle-retry-wake rwm)
               (return cell_ok)))))))

(defhle "cellSync" "cellSyncRwmTryRead" ((rwm u32) (buffer u32))
  (csync-rwm-read-try rwm buffer))

(defhle "cellSync" "cellSyncRwmRead" ((rwm u32) (buffer u32))
  (let ((r (csync-rwm-read-try rwm buffer)))
    (if (= r cell_sync_error_busy) (hle-retry cpu rwm) r)))

(defun csync-rwm-write-try (rwm buffer)
  (declare (type (unsigned-byte 32) rwm buffer))
  (let ((e (csync-rwm-error rwm)))
    (when (/= e cell_ok) (return-from csync-rwm-write-try e))
    (when (= buffer 0) (return-from csync-rwm-write-try cell_sync_error_null_pointer))
    (loop
      (let ((w (mem-read 32 rwm)))
        (declare (type (unsigned-byte 32) w))
        (cond ((/= w 0) (return cell_sync_error_busy))
              ((csync-cas rwm 0 1)
               (guest-copy (ldb (byte 32 0) (guest-ref cell-sync-rwm buffer rwm)) buffer
                           (guest-ref cell-sync-rwm size rwm))
               (loop (when (csync-cas rwm (mem-read 32 rwm) 0) (return)))
               (hle-retry-wake rwm)
               (return cell_ok)))))))

(defhle "cellSync" "cellSyncRwmTryWrite" ((rwm u32) (buffer u32))
  (csync-rwm-write-try rwm buffer))

(defhle "cellSync" "cellSyncRwmWrite" ((rwm u32) (buffer u32))
  (let ((r (csync-rwm-write-try rwm buffer)))
    (if (= r cell_sync_error_busy) (hle-retry cpu rwm) r)))

;;; ---- CellSyncQueue ---------------------------------------------------------------
;;;; Control doubleword at +0 (big-endian): high word x0 = (pop_lock:8 << 24) | next:24,
;;;; low word x4 = (push_lock:8 << 24) | count:24 ([RPCS3] Modules/cellSync.h, cellSync.cpp).

(defun csync-queue-error (queue)
  (declare (type (unsigned-byte 32) queue))
  (cond ((= queue 0) cell_sync_error_null_pointer)
        ((/= (logand queue 31) 0) cell_sync_error_align)
        (t cell_ok)))

(defhle "cellSync" "cellSyncQueueInitialize" ((queue u32) (buffer u32) (size u32) (depth u32))
  (let ((e (csync-queue-error queue)))
    (cond ((/= e cell_ok) e)
          ((= buffer 0) cell_sync_error_null_pointer)
          ((/= (logand buffer 15) 0) cell_sync_error_align)
          ((or (= size 0) (/= (logand size 15) 0) (> size #x4000) (= depth 0) (> depth #x7FFF))
           cell_sync_error_inval)
          (t (guest-fill queue (guest-sizeof cell-sync-queue) 0)
             (guest-set cell-sync-queue size queue size)
             (guest-set cell-sync-queue depth queue depth)
             (guest-set cell-sync-queue buffer queue buffer)
             (loop (when (csync-cas64 queue (mem-read 64 queue) 0) (return)))
             cell_ok))))

(defun csync-queue-push-try (queue ptr)
  (declare (type (unsigned-byte 32) queue ptr))
  (let ((e (csync-queue-error queue)))
    (when (/= e cell_ok) (return-from csync-queue-push-try e))
    (when (= ptr 0) (return-from csync-queue-push-try cell_sync_error_null_pointer))
    (let* ((size (guest-ref cell-sync-queue size queue))
           (depth (guest-ref cell-sync-queue depth queue))
           (buf (ldb (byte 32 0) (guest-ref cell-sync-queue buffer queue)))
           (pos 0))
      (declare (type (unsigned-byte 32) size depth buf pos))
      (when (= depth 0) (return-from csync-queue-push-try cell_sync_error_inval))
      ;; Phase 1: acquire push lock (bit 24 of low word x4) when count + pop_lock < depth
      (loop
        (let* ((ctrl (mem-read 64 queue))
               (pop-lock (ldb (byte 8 56) ctrl))
               (next (ldb (byte 24 32) ctrl))
               (push-lock (ldb (byte 8 24) ctrl))
               (cnt (ldb (byte 24 0) ctrl)))
          (declare (type (unsigned-byte 64) ctrl)
                   (type (unsigned-byte 32) pop-lock next push-lock cnt))
          (when (or (/= push-lock 0) (>= (+ cnt pop-lock) depth))
            (return-from csync-queue-push-try cell_sync_error_busy))
          (let* ((next2 (if (= (+ next 1) depth) 0 (+ next 1)))
                 (locked (logior (ash pop-lock 56) (ash next2 32) (ash 1 24) cnt)))
            (declare (type (unsigned-byte 32) next2) (type (unsigned-byte 64) locked))
            (when (csync-cas64 queue ctrl locked)
              (setq pos next)
              (return)))))
      (guest-copy (wrap 32 (+ buf (wrap 32 (* pos size)))) ptr size)
      ;; Phase 2: release push lock and increment count atomically
      (loop
        (let* ((ctrl (mem-read 64 queue))
               (x0 (ldb (byte 32 32) ctrl))
               (cnt (ldb (byte 24 0) ctrl))
               (done (logior (ash x0 32) (ldb (byte 24 0) (+ cnt 1)))))
          (declare (type (unsigned-byte 64) ctrl done) (type (unsigned-byte 32) x0 cnt))
          (when (csync-cas64 queue ctrl done) (return))))
      (hle-retry-wake queue)
      cell_ok)))

(defhle "cellSync" "cellSyncQueueTryPush" ((queue u32) (ptr u32))
  (csync-queue-push-try queue ptr))

(defhle "cellSync" "cellSyncQueuePush" ((queue u32) (ptr u32))
  (let ((r (csync-queue-push-try queue ptr)))
    (if (= r cell_sync_error_busy) (hle-retry cpu queue) r)))

(defun csync-queue-pop-try (queue ptr consume)
  (declare (type (unsigned-byte 32) queue ptr) (type (unsigned-byte 8) consume))
  (let ((e (csync-queue-error queue)))
    (when (/= e cell_ok) (return-from csync-queue-pop-try e))
    (when (= ptr 0) (return-from csync-queue-pop-try cell_sync_error_null_pointer))
    (let* ((size (guest-ref cell-sync-queue size queue))
           (depth (guest-ref cell-sync-queue depth queue))
           (buf (ldb (byte 32 0) (guest-ref cell-sync-queue buffer queue)))
           (pos 0))
      (declare (type (unsigned-byte 32) size depth buf pos))
      (when (= depth 0) (return-from csync-queue-pop-try cell_sync_error_inval))
      ;; Phase 1: acquire pop lock (bit 56 = high byte of x0) when count > 0
      (loop
        (let* ((ctrl (mem-read 64 queue))
               (pop-lock (ldb (byte 8 56) ctrl))
               (next (ldb (byte 24 32) ctrl))
               (push-lock (ldb (byte 8 24) ctrl))
               (cnt (ldb (byte 24 0) ctrl)))
          (declare (type (unsigned-byte 64) ctrl)
                   (type (unsigned-byte 32) pop-lock next push-lock cnt))
          (when (or (/= pop-lock 0) (= cnt 0))
            (return-from csync-queue-pop-try cell_sync_error_busy))
          (let* ((cnt2 (if (/= consume 0) (- cnt 1) cnt))
                 (locked (logior (ash 1 56) (ash next 32) (ash push-lock 24) cnt2)))
            (declare (type (unsigned-byte 32) cnt2) (type (unsigned-byte 64) locked))
            (when (csync-cas64 queue ctrl locked)
              (let ((eff (+ cnt push-lock)))
                (declare (type (unsigned-byte 32) eff))
                (setq pos (if (>= next eff) (- next eff) (- (+ next depth) eff))))
              (return)))))
      (guest-copy ptr (wrap 32 (+ buf (wrap 32 (* pos size)))) size)
      ;; Phase 2: release pop lock atomically
      (loop
        (let* ((ctrl (mem-read 64 queue))
               (done (logand ctrl #x00FFFFFFFFFFFFFF)))
          (declare (type (unsigned-byte 64) ctrl done))
          (when (csync-cas64 queue ctrl done) (return))))
      (when (/= consume 0) (hle-retry-wake queue))
      cell_ok)))

(defhle "cellSync" "cellSyncQueueTryPop" ((queue u32) (ptr u32))
  (csync-queue-pop-try queue ptr 1))

(defhle "cellSync" "cellSyncQueuePop" ((queue u32) (ptr u32))
  (let ((r (csync-queue-pop-try queue ptr 1)))
    (if (= r cell_sync_error_busy) (hle-retry cpu queue) r)))

(defhle "cellSync" "cellSyncQueueTryPeek" ((queue u32) (ptr u32))
  (csync-queue-pop-try queue ptr 0))

(defhle "cellSync" "cellSyncQueuePeek" ((queue u32) (ptr u32))
  (let ((r (csync-queue-pop-try queue ptr 0)))
    (if (= r cell_sync_error_busy) (hle-retry cpu queue) r)))

(defhle "cellSync" "cellSyncQueueSize" ((queue u32))
  (let ((e (csync-queue-error queue)))
    (if (/= e cell_ok)
        e
        (ldb (byte 24 0) (mem-read 64 queue)))))

(defhle "cellSync" "cellSyncQueueClear" ((queue u32))
  (let ((e (csync-queue-error queue)))
    (when (= e cell_ok)
      (loop
        (let ((ctrl (mem-read 64 queue)))
          (declare (type (unsigned-byte 64) ctrl))
          (when (and (= (ldb (byte 8 56) ctrl) 0) (= (ldb (byte 8 24) ctrl) 0))
            (when (csync-cas64 queue ctrl 0) (return)))
          (when (or (/= (ldb (byte 8 56) ctrl) 0) (/= (ldb (byte 8 24) ctrl) 0))
            (return-from hle (hle-retry cpu queue)))))
      (hle-retry-wake queue))
    e))

(defhle-todo "cellSync"
  "cellSyncLFQueueInitialize" "cellSyncLFQueueGetEntrySize" "cellSyncLFQueueSize" "cellSyncLFQueueClear"
  "cellSyncLFQueueGetDirection" "cellSyncLFQueueDepth" "_cellSyncLFQueueGetSignalAddress"
  "_cellSyncLFQueueGetPushPointer" "_cellSyncLFQueueGetPushPointer2" "_cellSyncLFQueueCompletePushPointer"
  "_cellSyncLFQueueCompletePushPointer2" "_cellSyncLFQueuePushBody" "_cellSyncLFQueueGetPopPointer"
  "_cellSyncLFQueueGetPopPointer2" "_cellSyncLFQueueCompletePopPointer2" "_cellSyncLFQueuePopBody"
  "_cellSyncLFQueueAttachLv2EventQueue" "_cellSyncLFQueueDetachLv2EventQueue")
