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

;;; ---- 8.2: proportional empty catch-up and drift-free x3 audio-forget ----
(let* ((cpu (make-cpu)) (au (hle-module "cellAudio"))
       (param *m*) (portp (+ *m* #x40)))
  (hle-reset)
  (sched-host-set 0)
  (call cpu au (nid "cellAudioInit"))
  ;; exact audio-periods-due at boundary floor(2 * 16000 / 3) = 10666
  (check "exact periods-due at period 2 boundary" (audio-periods-due 10666) 2)
  (check "exact periods-due 1 us before period 2" (audio-periods-due 10665) 1)
  ;; exact drift-free audio-forget: 300 single forgets == period 300 with 0 us drift
  (let ((expected-301 (audio-period-start 301))
        (expected-302 (audio-period-start 302))
        (expected-303 (audio-period-start 303)))
    (dotimes (i 300) (audio-forget 1))
    (check "300 single forgets keep exact period 301..303 timestamps"
           (list (audio-period-start 1) (audio-period-start 2) (audio-period-start 3) *audio-start-rem*)
           (list expected-301 expected-302 expected-303 0)))
  ;; repeated forgets of 2 (mod 3 remainder 2): 150 * 2 = 300 more periods
  (let ((expected-601 (audio-period-start 301)))
    (dotimes (i 150) (audio-forget 2))
    (check "150 double forgets keep exact timestamp" (audio-period-start 1) expected-601))
  (call cpu au (nid "cellAudioQuit"))
  ;; host-mode proportional catch-up without premature audio-forget
  (hle-reset)
  (sched-host-set 1)
  (setq sched::*ref-sched-usec* 1000000 sched::*clock-host0* 1000000)
  (call cpu au (nid "cellAudioInit"))
  (mem-write 64 param 2) (mem-write 64 (+ param 8) 8) (mem-write 64 (+ param 16) 0)
  (call cpu au (nid "cellAudioPortOpen") param portp)
  (call cpu au (nid "cellAudioPortStart") 0)
  ;; 40 ms stall with silent port: all 7 due periods drain in one update (not clamped to 1!)
  (setq sched::*ref-sched-usec* 1040000)
  (audio-update)
  (check "40 ms silent stall drains all 7 periods with 0 forgotten"
         (list *audio-counter* *audio-forgotten* (audio-periods-due 40000))
         '(7 0 0))
  ;; ten consecutive 40 ms silent stalls never overflow into audio-forget
  (dotimes (i 10)
    (setq sched::*ref-sched-usec* (+ sched::*ref-sched-usec* 40000))
    (audio-update))
  (check "ten 40 ms silent stalls forget 0 periods"
         (list *audio-forgotten* (audio-periods-due (- sched::*ref-sched-usec* sched::*clock-host0*)))
         '(0 0))
  ;; partial gap step: 3 written blocks then 9 periods due leaves 6 owed; 5500 us later drains 2
  (let ((base (- sched::*ref-sched-usec* sched::*clock-host0*))
        (before *audio-counter*))
    (dotimes (i 3)
      (mem-write 32 (+ (audio-port-addr 0) (* (mod (+ (aref *audio-port-pos* 0) i) 8) (audio-block-bytes 0)))
                 (f32-bits 0.25)))
    (setq sched::*ref-sched-usec* (+ sched::*clock-host0* base 48000))
    (audio-update)
    (check "3 written blocks drain 3 and hold empty block 4"
           (list (- *audio-counter* before) (>= (audio-periods-due (+ base 48000)) 6))
           '(3 t))
    (let ((mid *audio-counter*))
      (setq sched::*ref-sched-usec* (+ sched::*clock-host0* base 53500))
      (audio-update)
      (check "5500 us elapsed drains exactly 2 empty periods at 2667 us gap"
             (- *audio-counter* mid) 2))
    ;; consecutive separate updates keep at least 2667 us between empty periods
    (let ((prev-c *audio-counter*) (min-gap 1000000) (last-t (aref *audio-port-stamp* 0)))
      (dotimes (i 3)
        (setq sched::*ref-sched-usec* (+ sched::*ref-sched-usec* 2666))
        (audio-update)
        (when (= *audio-counter* prev-c)
          (setq sched::*ref-sched-usec* (+ sched::*ref-sched-usec* 1))
          (audio-update))
        (setq min-gap (min min-gap (- (aref *audio-port-stamp* 0) last-t))
              last-t (aref *audio-port-stamp* 0)
              prev-c *audio-counter*))
      (check "separate empty-period polls stay at least 2667 us apart" (>= min-gap 2667) t)))
  (sched-host-set 0)
  (call cpu au (nid "cellAudioQuit")))
