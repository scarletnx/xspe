;;;; vblankrace.lisp - #3892 RSX label-64 poll and vblank handler ordering lowered to C on host threads.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
(in-package :sys.ps3.lv2)

(defvar *cpu* (make-ppu))
(declaim (type ppu *cpu*))

(defun os-tick ()
  "test instrumentation (#4201): service RSX and note 79.8 MHz time base when label 64 becomes 2"
  (let ((t0 (time-mark)))
    (gcm-service)
    (let ((l64 (mem-read 32 (+ prog-data #x440))))
      (declare (type (unsigned-byte 32) l64))
      (when (and (/= l64 0) (= (mem-read 32 l64) 2) (= (mem-read 64 (+ prog-data #x488)) 0))
        (mem-write 64 (+ prog-data #x488) (ppu-timebase))))
    (plat-tick)
    (net-tick-woken)
    (setq *time-plat* (+ *time-plat* (- (time-mark) t0)))))

(define-entry main "main" ()
  (vbr-program *cpu*)
  (setq *sched-until* (+ (clock-now) 20000000))
  (sched-run *cpu* 1000000000)
  (host-write-string "stop ")
  (host-write-dec *sched-stop*)
  (host-newline)
  (show-vbr-results)
  ;; Direct check of bounded vblank deferral (plat-vblank-defer-p) with one array (*thr-woke-deadline*):
  ;; 1. A waiting sleeper whose deadline precedes vb-at is woken and defers the vblank.
  ;; 2. After 1 interpreted guest instruction (os-step), the vblank is STILL deferred (same guest-work
  ;;    measure of +thr-woke-insns+ = 64 instructions in interpreter and recompiler).
  ;; 3. After 64 guest instructions, *thr-woke-deadline* clears to no-deadline and vblank releases.
  ;; 4. At +plat-vb-defer-max-us+ past vb-at, the cap releases the vblank and clears the entry so a
  ;;    starved ready thread holds up at most one vblank (next vblank is not deferred).
  (plat-reset)
  (let* ((vb-at (vblank-time 1))
         (vb-next (vblank-time 2))
         (nop-pc (+ prog-data #x500)))
    (declare (type (unsigned-byte 64) vb-at vb-next) (type (unsigned-byte 32) nop-pc))
    ;; Place 64 NOPs at nop-pc for slot 1 to step through
    (dotimes (i 64) (mem-write 32 (+ nop-pc (* 4 i)) #x60000000))
    (setf (ppu-pc (thr-cpu 1)) nop-pc
          (ppu-npc (thr-cpu 1)) (+ nop-pc 4)
          (aref *thr-state* 1) thread-waiting
          (aref *thr-wait* 1) wait-sleep
          (aref *thr-deadline* 1) (- vb-at 50))
    (host-sched-lock)
    (let ((d1 (if (plat-vblank-defer-p (+ vb-at 10) vb-at) 1 0))
          (woke (if (= (aref *thr-state* 1) thread-ready) 1 0)))
      (declare (type (unsigned-byte 8) d1 woke))
      ;; 1 interpreted instruction is not enough to release the vblank
      (os-step 1 1)
      (let ((d-one (if (plat-vblank-defer-p (+ vb-at 20) vb-at) 1 0)))
        (declare (type (unsigned-byte 8) d-one))
        ;; Remaining 63 instructions clear *thr-woke-deadline* and release the vblank
        (dotimes (i 63) (os-step 1 1))
        (let ((d-done (if (plat-vblank-defer-p (+ vb-at 30) vb-at) 1 0)))
          (declare (type (unsigned-byte 8) d-done))
          ;; Starved ready thread: cap releases vb 1 and clears deadline so vb 2 is not held up
          (setf (aref *thr-state* 1) thread-waiting
                (aref *thr-wait* 1) wait-sleep
                (aref *thr-deadline* 1) (- vb-at 50))
          (plat-vblank-defer-p (+ vb-at 10) vb-at)
          (setq *gcm-vblank-handler* 1 *plat-vb-deferred-until* (+ vb-at +plat-vb-defer-max-us+))
          (let* ((d-cap-dl (if (= (plat-next-deadline) (+ vb-at +plat-vb-defer-max-us+)) 1 0))
                 (d-cap (if (plat-vblank-defer-p (+ vb-at +plat-vb-defer-max-us+) vb-at) 1 0))
                 (d-vb2 (if (plat-vblank-defer-p (+ vb-next 10) vb-next) 1 0)))
            (declare (type (unsigned-byte 8) d-cap-dl d-cap d-vb2))
            (setq *gcm-vblank-handler* 0 *plat-vb-deferred-until* 0)
            (setf (aref *thr-state* 1) thread-free)
            (host-sched-unlock)
            (show-word "defer before step" d1)
            (show-word "sleeper woken by defer" woke)
            (show-word "still deferred after 1 insn" d-one)
            (show-word "released after 64 insns" (if (= d-done 0) 1 0))
            (show-word "defer deadline uses cap" d-cap-dl)
            (show-word "released at defer cap" (if (= d-cap 0) 1 0))
            (show-word "next vblank not deferred" (if (= d-vb2 0) 1 0)))))))
  ;; Direct LV2 pull check (#6745): plat-handlers pulls (rsx-notices *gcm-rsx*) on demand:
  ;; 1. A notice written far from the next vblank (> +plat-vb-defer-max-us+, no periodic handler owed)
  ;;    updates *plat-last-rsx-notices* without arming deferral or capping thread turns.
  ;; 2. A notice written MID-BATCH in the RSX FIFO (label 64 = 2 followed by unread trailing NOPs so
  ;;    get /= put and rsx-work-run-fifo has not finished) is still seen by plat-handlers when a
  ;;    vblank falls due, deferring the vblank handler until the short-sleeping thread reads label 64.
  (let* ((l64 (mem-read 32 (+ prog-data #x440)))
         (ctrl (mem-read 32 (+ prog-data #x448)))
         (cur (mem-read 32 ctrl))
         (base #x30100000)
         (w0 *sched-notice-waited*))
    (declare (type (unsigned-byte 32) l64 ctrl cur base) (type (unsigned-byte 64) w0))
    (host-sched-lock)
    (plat-reset)
    ;; Make sure next vblank is far away (> +plat-vb-defer-max-us+) and no periodic handler is owed
    (let ((now (clock-now)))
      (declare (type (unsigned-byte 64) now))
      (loop while (<= (vblank-time (+ *plat-vblanks* 1)) (+ now +plat-vb-defer-max-us+ 1000))
            do (setq *plat-vblanks* (+ *plat-vblanks* 1)))
      (setq *gcm-vblank-handler* (+ prog-data #x410)
            *gcm-vblank-handlers* 0
            *gcm-second-v-handlers* 0
            *gcm-vblanks-queued* 0)
      ;; 1. Far-from-vblank notice: emit semaphore release + 32 trailing NOPs, run only the release.
      (mem-write 32 l64 0)
      (mem-write 32 (+ base cur) #x00081D6C)
      (mem-write 32 (+ base cur 4) #x400)
      (mem-write 32 (+ base cur 8) #x00020000)
      (dotimes (i 32) (mem-write 32 (+ base cur 12 (* 4 i)) 0))
      (setq cur (+ cur 12 128))
      (mem-write 32 ctrl cur)
      (rsx-run *gcm-rsx* 1)
      (setf (aref *thr-state* 1) thread-waiting
            (aref *thr-wait* 1) wait-sleep
            (aref *thr-deadline* 1) (+ now 30))
      (plat-handlers)
      (let ((far-no-defer (if (not (sched-notice-active-p)) 1 0)))
        (declare (type (unsigned-byte 8) far-no-defer))
        ;; Drain the trailing NOPs from batch 1
        (rsx-run *gcm-rsx* 64)
        ;; 2. Mid-batch notice + vblank due: emit semaphore release + 32 trailing NOPs, execute only
        ;;    the release so get /= put (mid-batch!), then raise a due vblank handler.
        (mem-write 32 l64 0)
        (mem-write 32 (+ base cur) #x00081D6C)
        (mem-write 32 (+ base cur 4) #x400)
        (mem-write 32 (+ base cur 8) #x00020000)
        (dotimes (i 32) (mem-write 32 (+ base cur 12 (* 4 i)) 0))
        (setq cur (+ cur 12 128))
        (mem-write 32 ctrl cur)
        (rsx-run *gcm-rsx* 1)
        (let ((mid-batch (if (and (= (mem-read 32 l64) 2)
                                  (/= (mem-read 32 ctrl) (mem-read 32 (+ ctrl 4)))) 1 0)))
          (declare (type (unsigned-byte 8) mid-batch))
          (setq *gcm-vblank-handlers* 1)
          (plat-handlers)
          (let ((deferred-mid (if (and (= *plat-handler* ppu-thread-max)
                                       (sched-notice-active-p)
                                       (= *sched-notice-waited* (+ w0 1))) 1 0)))
            (declare (type (unsigned-byte 8) deferred-mid))
            ;; Thread 1 wakes, takes its post-notice turn, reads label 64 == 2, finishes its turn.
            (sched-resume 1)
            (sched-notice-begin-turn 1)
            (let ((saw-two (if (= (mem-read 32 l64) 2) 1 0)))
              (declare (type (unsigned-byte 8) saw-two))
              (sched-notice-consume 1 +thr-woke-insns+)
              (plat-handlers)
              (let ((ran-after (if (/= *plat-handler* ppu-thread-max) 1 0))
                    (hslot *plat-handler*))
                (declare (type (unsigned-byte 8) ran-after) (type (unsigned-byte 32) hslot))
                ;; Handler slot exiting while another vblank handler is owed must NOT grant
                ;; itself a notice turn (slot is freed first and excluded), while ready slot 1
                ;; receives the grant; then slot 1 exiting as a joinable zombie must clear it.
                (setq *gcm-vblank-handlers* 1)
                (setf (aref *thr-state* 1) thread-ready
                      (aref *thr-join* 1) join-joinable)
                (when (/= hslot ppu-thread-max)
                  (thread-release hslot))
                (let ((h-self-clean (if (and (/= hslot ppu-thread-max)
                                             (= (aref *thr-state* hslot) thread-free)
                                             (= (aref *sched-notice-grant* hslot) 0)
                                             (/= (aref *sched-notice-grant* 1) 0)
                                             (sched-notice-active-p))
                                        1 0)))
                  (declare (type (unsigned-byte 8) h-self-clean))
                  (thread-exit 1 0)
                  (let ((zombie-clean (if (and (= (aref *thr-state* 1) thread-zombie)
                                               (= (aref *sched-notice-grant* 1) 0)
                                               (not (sched-notice-active-p)))
                                          1 0)))
                    (declare (type (unsigned-byte 8) zombie-clean))
                    (setq *hle-stop* hle-stop-none
                          *gcm-vblank-handler* 0 *gcm-vblank-handlers* 0)
                    (setf (aref *thr-state* 1) thread-free (aref *thr-join* 1) join-detached)
                    (rsx-run *gcm-rsx* 64)
                    (host-sched-unlock)
                    (show-word "far notice skips deferral" far-no-defer)
                    (show-word "mid-batch label visible before fifo end" mid-batch)
                    (show-word "mid-batch vblank handler deferred" deferred-mid)
                    (show-word "mid-batch sleeper saw label 2" saw-two)
                    (show-word "mid-batch vblank handler ran after turn" ran-after)
                    (show-word "handler release skips self grant" h-self-clean)
                    (show-word "joinable zombie exit clears grant" zombie-clean)))))))))))

#-ctil (main)
