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

;;; ---- 8.3: unlocked host-audio-block/period (#5210), fast dirty/hash check, bounded burst ----
(let* ((cpu (make-cpu)) (au (hle-module "cellAudio"))
       (param *m*) (portp (+ *m* #x40)) (src (+ *m* #x1000))
       (orig-block (symbol-function 'lib:host-audio-block))
       (orig-period (symbol-function 'lib:host-audio-period))
       (orig-wait (symbol-function 'sched:host-sched-wait))
       (orig-self (symbol-function 'sched:host-sched-self))
       (block-log nil) (period-log nil) (quit-waits 0))
  (hle-reset)
  (sched-host-set 1)
  (setq sched::*ref-sched-usec* 0 sched::*clock-host0* 0
        sched::*ref-sched-held* 1 *sched-stop* sched-stop-running *thr-current* 5)
  (setf (symbol-function 'sched:host-sched-self) (lambda () 5)
        (symbol-function 'sched:host-sched-wait)
        (lambda (who usec)
          (declare (ignore who usec))
          (when (/= *audio-host-busy* 0)
            (setq quit-waits (+ quit-waits 1) *audio-host-busy* 0))
          nil)
        (symbol-function 'lib:host-audio-block)
        (lambda (port ea channels level)
          (push (list port (host-sched-held) sched::*sched-unlocked* *audio-host-busy*
                      (aref sched::*thr-turn* 5)
                      (mem-read 32 ea) (mem-read 32 (+ ea (* 37 4)))
                      (mem-read 32 (audio-port-addr port))
                      (aref *audio-port-pos* port) channels level)
                block-log)
          (funcall orig-block port ea channels level))
        (symbol-function 'lib:host-audio-period)
        (lambda (counter)
          (push (list counter (host-sched-held) sched::*sched-unlocked* *audio-host-busy*
                      (aref sched::*thr-turn* 5) *audio-counter*)
                period-log)
          (funcall orig-period counter)))
  (setf (aref sched::*thr-turn* 5) 1)
  (call cpu au (nid "cellAudioInit"))
  (mem-write 64 param 2) (mem-write 64 (+ param 8) 8) (mem-write 64 (+ param 16) 0)
  (call cpu au (nid "cellAudioPortOpen") param portp)
  (call cpu au (nid "cellAudioPortStart") 0)
  ;; 1. cellAudioAddData sets dirty bit; unlocked host-audio-block sees staged samples while
  ;;    sched_lock is released, guest block already zeroed, and read index already advanced
  (dotimes (i 512) (mem-write 32 (+ src (* 4 i)) (f32-bits 0.5)))
  (setf (aref (ppu-fpr cpu) 1) (f64-bits 1.0d0))
  (call cpu au (nid "cellAudioAddData") 0 src 256)
  (check "AddData sets dirty bit" (logbitp 0 (aref *audio-port-dirty* 0)) t)
  (setq sched::*ref-sched-usec* 6000 block-log nil period-log nil)
  (audio-update)
  (check "host-audio-block ran unlocked with staged sample and cleared guest block"
         (first block-log)
         (list 0 0 1 1 0 (f32-bits 0.5) (f32-bits 0.5) 0 1 2 (f32-bits 1.0)))
  (check "host-audio-period ran unlocked after counter advance"
         (first period-log)
         (list 0 0 1 1 0 1))
  (check "sched_lock, turn, dirty bit, and busy restored after period"
         (list (host-sched-held) sched::*sched-unlocked* (aref sched::*thr-turn* 5)
               *thr-current* *audio-host-busy* (aref *audio-port-dirty* 0))
         (list 1 0 1 5 0 0))
  ;; 2. Direct RAM write at interior sample 37 (misses 3-word probe -> exercises host-mem-hash)
  (let ((b1 (audio-block-addr 0)))
    (mem-write 32 (+ b1 (* 37 4)) (f32-bits 0.75))
    (check "interior write detected via host-mem-hash" (audio-port-block-written-p 0) t)
    (setq sched::*ref-sched-usec* 11000 block-log nil period-log nil)
    (audio-update)
    (check "interior write staged and cleared cleanly"
           (list (nth 6 (first block-log)) (mem-read 32 (+ b1 (* 37 4))))
           (list (f32-bits 0.75) 0)))
  ;; 3. Silent block uses zero-stage address (no copy/fill) and still invokes host-audio-block
  (check "silent block reports not written" (audio-port-block-written-p 0) nil)
  (setq sched::*ref-sched-usec* 17000 block-log nil period-log nil)
  (audio-update)
  (check "silent block emits zero samples unlocked"
         (list (length block-log) (nth 5 (first block-log)) (nth 1 (first period-log)))
         '(1 0 0))
  ;; 4. Bounded catch-up burst: 200 ms stall drains AUDIO-HOST-BURST-MAX (16) and leaves 16 owed
  (let ((before *audio-counter*) (f0 *audio-forgotten*))
    (setq sched::*ref-sched-usec* (+ sched::*ref-sched-usec* 200000))
    (audio-update)
    (check "200 ms stall caps burst at 16 periods with 16 still owed"
           (list (- *audio-counter* before)
                 (audio-periods-due sched::*ref-sched-usec*)
                 (> (- *audio-forgotten* f0) 0))
           (list audio-host-burst-max (- audio-max-catch-up audio-host-burst-max) t)))
  ;; 5. cellAudioQuit waits for in-flight unlocked host flush before freeing *audio-area*
  (setq *audio-host-busy* 1 quit-waits 0)
  (call cpu au (nid "cellAudioQuit"))
  (check "quit waited for in-flight host audio before freeing"
         (list (r3 cpu) quit-waits *audio-init* *audio-area*)
         (list cell_ok 1 0 0))
  ;; 6. Regression: started ch=0 port (no OOB, not-written, respects AUDIO-HOST-GAP), 8ch/32-block
  ;;    zero-block hash, Add2chData/Add6chData dirty bits including block index 31
  (setq sched::*ref-sched-usec* 0 sched::*clock-host0* 0)
  (call cpu au (nid "cellAudioInit"))
  (mem-write 64 param 0) (mem-write 64 (+ param 8) 8) (mem-write 64 (+ param 16) 0)
  (call cpu au (nid "cellAudioPortOpen") param portp)
  (call cpu au (nid "cellAudioPortStart") 0)
  (mem-write 32 (audio-port-addr 0) (f32-bits 1.0))
  (check "ch=0 port reports not written without OOB"
         (list (audio-port-block-written-p 0) (audio-block-written-p))
         '(nil nil))
  (setq sched::*ref-sched-usec* 6000 block-log nil period-log nil)
  (audio-update)
  (check "ch=0 port advances index without invoking host-audio-block"
         (list (length block-log) (length period-log) (aref *audio-port-pos* 0))
         '(0 1 1))
  ;; 8ch / 32-block port: zero-block hash (8192 B), interior write, Add2chData & Add6chData at block 31
  (mem-write 64 param 8) (mem-write 64 (+ param 8) 32) (mem-write 64 (+ param 16) 0)
  (call cpu au (nid "cellAudioPortOpen") param portp)
  (call cpu au (nid "cellAudioPortStart") 1)
  (check "8ch silent port matches audio-zero-hash-8192" (audio-port-block-written-p 1) nil)
  (let ((b8 (audio-block-addr 1)))
    (mem-write 32 (+ b8 (* 77 4)) (f32-bits 0.25))
    (check "8ch interior write detected via host-mem-hash" (audio-port-block-written-p 1) t)
    (mem-write 32 (+ b8 (* 77 4)) 0)
    (check "8ch cleared interior returns silent" (audio-port-block-written-p 1) nil))
  (dotimes (i (* 256 6)) (mem-write 32 (+ src (* 4 i)) (f32-bits 0.5)))
  (setf (aref (ppu-fpr cpu) 1) (f64-bits 1.0d0))
  (call cpu au (nid "cellAudioAdd2chData") 1 src 256)
  (check "Add2chData sets dirty bit on block 0" (logbitp 0 (aref *audio-port-dirty* 1)) t)
  (setf (aref *audio-port-dirty* 1) 0 (aref *audio-port-pos* 1) 31)
  (call cpu au (nid "cellAudioAdd6chData") 1 src)
  (check "Add6chData sets dirty bit on block 31"
         (list (r3 cpu) (logbitp 31 (aref *audio-port-dirty* 1)))
         (list cell_ok t))
  (let ((b31 (audio-block-addr 1)))
    (setq sched::*ref-sched-usec* 12000 block-log nil period-log nil)
    (audio-update)
    (check "block 31 staged, cleared, dirty bit 31 cleared, pos wraps to 0"
           (list (nth 5 (first block-log)) (mem-read 32 b31)
                 (aref *audio-port-dirty* 1) (aref *audio-port-pos* 1))
           (list (f32-bits 0.5) 0 0 0)))
  ;; 7. Regression: concurrent audio-update & audio-period under *audio-host-busy* = 1 do not
  ;;    advance a future period after the in-flight owner finishes
  (let ((on-wait nil) (on-period nil) (wait-hits 0))
    (setf (symbol-function 'sched:host-sched-wait)
          (lambda (who usec)
            (declare (ignore who usec))
            (setq wait-hits (+ wait-hits 1))
            (when on-wait
              (let ((fn on-wait))
                (setq on-wait nil)
                (funcall fn)))
            nil)
          (symbol-function 'lib:host-audio-period)
          (lambda (counter)
            (push (list counter (host-sched-held) sched::*sched-unlocked* *audio-host-busy*
                        (aref sched::*thr-turn* 5) *audio-counter*)
                  period-log)
            (when on-period
              (let ((fn on-period))
                (setq on-period nil)
                (funcall fn)))
            (funcall orig-period counter)))
    (let ((c0 *audio-counter*))
      (setq *audio-host-busy* 1 wait-hits 0 period-log nil
            sched::*ref-sched-usec* (+ (audio-period-start (+ c0 1)) 100)
            on-wait (lambda ()
                      (setq *audio-counter* (+ *audio-counter* 1)
                            *audio-host-busy* 0)))
      (audio-update)
      (check "concurrent audio-update waits idle and skips already-run period"
             (list wait-hits *audio-counter* (length period-log))
             (list 1 (+ c0 1) 0)))
    (let ((c0 *audio-counter*))
      (setq *audio-host-busy* 1 wait-hits 0 period-log nil
            on-wait (lambda ()
                      (setq *audio-counter* (+ *audio-counter* 1)
                            *audio-host-busy* 0)))
      (let ((ran-p (audio-period (+ (audio-period-start (+ c0 1)) 100))))
        (check "concurrent audio-period skips future period after acquire"
               (list ran-p wait-hits *audio-counter* (length period-log) *audio-host-busy*)
               (list nil 1 (+ c0 1) 0 0))))
    ;; 8. Regression: post-(audio-update) TOCTOU re-checks on concurrent PortClose and Quit
    (let ((stamp (+ *m* #xC0)))
      (setq sched::*ref-sched-usec* (+ (audio-period-start (+ *audio-counter* 1)) 100)
            on-period (lambda () (setf (aref *audio-port-state* 1) audio-closed)))
      (call cpu au (nid "cellAudioGetPortTimestamp") 1 0 stamp)
      (check "GetPortTimestamp detects concurrent PortClose during audio-update"
             (r3 cpu) cell_audio_error_port_not_open))
    (setq sched::*ref-sched-usec* (+ (audio-period-start (+ *audio-counter* 1)) 100)
          on-period (lambda () (setq *audio-init* 0 *audio-area* 0)))
    (call cpu au (nid "cellAudioPortOpen") param portp)
    (check "PortOpen detects concurrent Quit during audio-update"
           (r3 cpu) cell_audio_error_not_init))
  (setf (symbol-function 'lib:host-audio-block) orig-block
        (symbol-function 'lib:host-audio-period) orig-period
        (symbol-function 'sched:host-sched-wait) orig-wait
        (symbol-function 'sched:host-sched-self) orig-self)
  (setf (aref sched::*thr-turn* 5) 0)
  (sched-host-set 0))
