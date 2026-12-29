;;;; audioper.lisp - cellAudio platform deadlines, host catch-up, drift-free forget, and unlocked sink.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.ps3.lv2)

(hle-reset)
(sched-host-set 0)

(defparameter *m* #x00300000)

;;; ---- 8.1: plat-next-deadline includes active cellAudio periods ----
(let* ((cpu (make-cpu)) (au (hle-module "cellAudio"))
       (param *m*) (portp (+ *m* #x40))
       (qid (+ *m* #x80)) (attr (+ *m* #x90))
       (key #x8000A0D100000001))
  (check "uninit audio gives no-deadline" (plat-next-deadline) no-deadline)
  (call cpu au (nid "cellAudioInit"))
  (check "init without port or notify gives no-deadline" (plat-next-deadline) no-deadline)
  ;; opened port (not started) still needs no deadline
  (mem-write 64 param 2) (mem-write 64 (+ param 8) 8) (mem-write 64 (+ param 16) 0)
  (call cpu au (nid "cellAudioPortOpen") param portp)
  (check "opened port gives no-deadline" (plat-next-deadline) no-deadline)
  ;; started port arms next audio period deadline (5333 us)
  (call cpu au (nid "cellAudioPortStart") 0)
  (check "started port returns next period deadline"
         (plat-next-deadline) (audio-period-start (+ *audio-counter* 1)))
  ;; combined with vblank: earliest deadline wins
  (setq *gcm-vblank-handler* 1)
  (check "audio period beats later vblank"
         (plat-next-deadline) (audio-period-start (+ *audio-counter* 1)))
  ;; advance past 3 periods (16000 us); next audio period is 21333 us > vblank 16683 us
  (clock-advance-to 16000)
  (audio-update)
  (check "earlier vblank beats later audio period"
         (plat-next-deadline) (vblank-time (+ *plat-vblanks* 1)))
  (setq *gcm-vblank-handler* 0)
  ;; stopping port clears deadline
  (call cpu au (nid "cellAudioPortStop") 0)
  (check "stopped port gives no-deadline" (plat-next-deadline) no-deadline)
  ;; notify queue with NOMIX does not arm deadline; live mix queue does
  (mem-write 32 attr sys_sync_fifo) (mem-write 32 (+ attr 4) sys_ppu_queue) (mem-write 64 (+ attr 8) 0)
  (sc cpu 128 qid attr key 8)
  (call cpu au (nid "cellAudioSetNotifyEventQueueEx") key cell_audio_eventflag_nomix)
  (check "NOMIX notify queue gives no-deadline" (plat-next-deadline) no-deadline)
  (call cpu au (nid "cellAudioRemoveNotifyEventQueueEx") key cell_audio_eventflag_nomix)
  (call cpu au (nid "cellAudioSetNotifyEventQueue") key)
  (check "active notify queue arms period deadline"
         (plat-next-deadline) (audio-period-start (+ *audio-counter* 1)))
  ;; once threads have been created, exited process (no ready/waiting/busy) drops audio deadline
  (setq *thr-created* 1)
  (check "exited process drops audio deadline" (plat-next-deadline) no-deadline)
  ;; a waiting thread restores the audio deadline so notify events wake it
  (setf (aref *thr-state* 0) thread-waiting
        (aref *thr-waiting-bits* 0) 1)
  (check "waiting thread keeps audio deadline"
         (plat-next-deadline) (audio-period-start (+ *audio-counter* 1)))
  (setf (aref *thr-state* 0) thread-free
        (aref *thr-waiting-bits* 0) 0)
  (setq *thr-created* 0)
  ;; host-mode gap throttle prevents 1-us spin when next period is behind now
  (sched-host-set 1)
  (let ((saved-last *audio-last-usec*))
    (setq *audio-last-usec* 50000)
    (check "host gap floors overdue audio deadline"
           (plat-next-deadline) (+ 50000 (floor (+ audio-host-gap-usec-x3 2) 3)))
    (setq *audio-last-usec* saved-last))
  (sched-host-set 0)
  (call cpu au (nid "cellAudioQuit")))
