;;;; audio.lisp - cellAudio: ports, the mixer period, block counters and tags.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The audio server runs a period every 256 samples at 48 kHz (5333 us).
;;;; Each period takes the current block of every started port (256 frames
;;;; of big-endian f32, one per channel), hands it to the host, clears it,
;;;; advances the port to its next block and stores that block's number in
;;;; the port's read index (a u64 in guest memory, which games poll). Games
;;;; write the block ahead of the read index or add to the current one with
;;;; cellAudioAddData.
;;;;
;;;; Periods are counted on the virtual clock (CLOCK-NOW, the time the
;;;; scheduler keeps and sys_time_get_system_time reads) by AUDIO-UPDATE:
;;;; every cellAudio function calls it, and the platform tick (plat.lisp)
;;;; calls it as time passes (a game polling the read index calls nothing).
;;;;
;;;; An update that comes late finds several periods due. On the
;;;; deterministic scheduler that is the game sleeping through them on the
;;;; virtual clock, and they all run at once (AUDIO-MAX-CATCH-UP at a time).
;;;; On host threads the clock is the host's, and a late update is the run
;;;; loop held up, the game's mixer with it: its port holds only the blocks
;;;; it had written ahead, and periods run at once past those read empty
;;;; blocks (cuts in the sound). There a period that is due runs when its
;;;; block is written (dirty bit, 3-word probe, or HOST-MEM-HASH), so the
;;;; server catches up at once through what the game wrote; past it, empty
;;;; periods drain proportionally at one period per AUDIO-HOST-GAP elapsed
;;;; (half a period) since the last update, capped to AUDIO-HOST-BURST-MAX
;;;; (16 periods = 4096 frames) per update so WSOLA keeps headroom, while
;;;; separate updates keep at least AUDIO-HOST-GAP between empty periods.
;;;; Up to AUDIO-MAX-CATCH-UP (32) owed periods are kept; older ones are
;;;; forgotten while preserving the exact 1/3 us remainder (*AUDIO-START-REM*).
;;;;
;;;; In each period, active port blocks are copied into static staging slots
;;;; (silent started ports share a permanently zeroed 8 KiB slot), guest
;;;; counters/read indices/notify queues advance under sched_lock, and
;;;; HOST-AUDIO-BLOCK + HOST-AUDIO-PERIOD flush outside sched_lock via
;;;; SCHED-HOST-AWAY (serialised by *AUDIO-HOST-BUSY*, drained by cellAudioQuit).
;;;;
;;;; Guest memory: one HLE arena block holds the 8 port buffers (256 KiB
;;;; each, the largest port: 8 channels x 32 blocks), the read indices
;;;; (16 bytes apart), 8 per-port 8 KiB staging slots, and one zeroed 8 KiB
;;;; slot for silent started ports.

(in-package :sys.ps3.lv2)

(defconstant cell_audio_error_already_init #x80310701)
(defconstant cell_audio_error_audiosystem #x80310702)
(defconstant cell_audio_error_not_init #x80310703)
(defconstant cell_audio_error_param #x80310704)
(defconstant cell_audio_error_port_full #x80310705)
(defconstant cell_audio_error_port_already_run #x80310706)
(defconstant cell_audio_error_port_not_open #x80310707)
(defconstant cell_audio_error_port_not_run #x80310708)
(defconstant cell_audio_error_trans_event #x80310709)
(defconstant cell_audio_error_port_open #x8031070A)
(defconstant cell_audio_error_event_queue #x8031070D)
(defconstant cell_audio_error_tag_not_found #x8031070F)

(defconstant cell_audio_block_samples 256)
(defconstant cell_audio_portattr_initlevel #x1000)
(defconstant cell_audio_status_close #x1010)
(defconstant cell_audio_status_ready 1)
(defconstant cell_audio_status_run 2)

(defconstant audio-port-count 8)
(defconstant audio-port-stride #x40000)          ; 256 samples x 32 blocks x 8 channels x 4
(defconstant audio-index-offset #x200000)        ; read indices after the 8 port buffers
(defconstant audio-stage-stride #x2000)          ; 1 block max: 256 samples x 8 channels x 4 = 8 KiB
(defconstant audio-stage-offset #x201000)        ; 8 per-port staging slots for unlocked host mixing (64 KiB)
(defconstant audio-zero-stage-offset #x211000)   ; permanently zeroed 8 KiB block for silent started ports
(defconstant audio-area-size #x213000)
(defconstant audio-period-usec-x3 16000)         ; a period is 16000/3 us
(defconstant audio-max-catch-up 32)              ; periods owed at most per update
;; host threads: cap one update's catch-up burst at half the port ring (16 periods = 4096 frames),
;; keeping headroom below AUD_STRETCH_MAX_BUF (8192 frames; default 8000 at 48 kHz)
(defconstant audio-host-burst-max (ash audio-max-catch-up -1))
(defconstant audio-host-gap-usec-x3 8000)        ; host threads: half a period between periods whose block is empty

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun audio-zero-block-hash (bytes)
    "exact HOST-MEM-HASH of BYTES zero bytes (BYTES a multiple of 8)"
    (let ((h #xCBF29CE484222325))
      (dotimes (i (ash bytes -3) h)
        (setq h (ldb (byte 64 0) (* h #x9E3779B97F4A7C15)))
        (setq h (logxor h (ash h -32)))))))
(defconstant audio-zero-hash-1024 (audio-zero-block-hash 1024))
(defconstant audio-zero-hash-2048 (audio-zero-block-hash 2048))
(defconstant audio-zero-hash-8192 (audio-zero-block-hash 8192))

(defconstant audio-closed 0)
(defconstant audio-opened 1)
(defconstant audio-started 2)

(define-guest-struct cell-audio-port-param
  (n-channel u64) (n-block u64) (attr u64) (level u32))

(define-guest-struct cell-audio-port-config
  (read-index-addr u32) (status u32) (n-channel u64) (n-block u64) (port-size u32) (port-addr u32))

;;; ---- host interfaces ------------------------------------------------------------

;; host-audio-block and host-audio-period: the platform's audio sink,
;; declared once for every machine (src/lib/hosts.lisp)

;;; ---- state ------------------------------------------------------------------------

(declaim (type (simple-array (unsigned-byte 8) (8)) *audio-port-state*)
         (type (simple-array (unsigned-byte 32) (8)) *audio-port-channels* *audio-port-blocks*
               *audio-port-level* *audio-port-pos* *audio-port-dirty*)
         (type (simple-array (unsigned-byte 64) (8)) *audio-port-attr* *audio-port-counter*
               *audio-port-stamp*)
         (type (unsigned-byte 32) *audio-init* *audio-area*)
         (type (unsigned-byte 8) *audio-said* *audio-start-rem*)
         (type (unsigned-byte 64) *audio-counter* *audio-start-usec* *audio-forgotten* *audio-last-usec*))
(defparameter *audio-port-state* (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *audio-port-channels* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *audio-port-blocks* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *audio-port-level* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *audio-port-pos* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *audio-port-dirty* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *audio-port-attr* (make-array 8 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *audio-port-counter* (make-array 8 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *audio-port-stamp* (make-array 8 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *audio-init* 0)
(defparameter *audio-area* 0)
(defparameter *audio-said* 0)          ; one-time notices bitmask
(defparameter *audio-start-rem* 0)     ; exact 1/3 us remainder of *audio-start-usec* (0..2)
(defparameter *audio-counter* 0)       ; periods since cellAudioInit
(defparameter *audio-start-usec* 0)    ; the clock at period 0
(defparameter *audio-forgotten* 0)     ; periods due that no update ran, since cellAudioInit
(defparameter *audio-last-usec* 0)     ; the clock at the last period run

;; transient host-sink serialisation and staging metadata for unlocked host-audio-block/period (#5210)
(declaim (type (unsigned-byte 32) *audio-host-busy* *audio-host-waiters*)
         (type (simple-array (unsigned-byte 32) (8)) *audio-stage-port* *audio-stage-ea*
               *audio-stage-ch* *audio-stage-level*))
(defparameter *audio-host-busy* 0)
(defparameter *audio-host-waiters* 0)
(defparameter *audio-stage-port* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *audio-stage-ea* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *audio-stage-ch* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *audio-stage-level* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))
(define-run-variables *audio-host-busy* *audio-host-waiters*
  *audio-stage-port* *audio-stage-ea* *audio-stage-ch* *audio-stage-level*)

;;; ---- notify event queues ----------------------------------------------------------
;;;; A game names event queues (by their IPC key) that the audio server
;;;; sends an event to at the end of each period, to pace the thread that
;;;; fills the ports: source = a number the server gives the registration
;;;; (the process id above an event port id, the ids 0x100 apart), data1 =
;;;; CELL_AUDIO_EVENT_MIX (0), data2 = 0, data3 = the source again for a
;;;; queue set with CELL_AUDIO_EVENTFLAG_BEFOREMIX, else 0. The flags of
;;;; cellAudioSetNotifyEventQueueEx thin the events out to one period in 2
;;;; (DECIMATE_2), 4 (DECIMATE_4) or 8 (both), counted from the period it
;;;; was set in, or stop them (NOMIX). A queue that is full loses the
;;;; event. The checks, codes, flags, sources and the keys and depths of
;;;; the queues cellAudioCreateNotifyEventQueue makes follow RPCS3's
;;;; Modules/cellAudio.cpp and cellAudio.h [RPCS3] (facts only).

(defconstant cell_audio_event_mix 0)
(defconstant cell_audio_eventflag_beforemix #x80000000)
(defconstant cell_audio_eventflag_nomix #x40000000)
(defconstant cell_audio_eventflag_decimate_4 #x10000000)
(defconstant cell_audio_eventflag_decimate_2 #x08000000)
(defconstant audio-eventflag-unknown #x07FFFFFF)   ; the bits no flag has
(defconstant cell_audio_createeventflag_spu 1)
(defconstant audio-notify-max 64)                 ; the queues set at a time, and the keys tried for a new one
(defconstant audio-notify-key #x80004D494F323221) ; the first key of a queue the server makes
(defconstant audio-notify-source-count 8192)      ; the sources before they repeat

;; a registration: the queue's slot + 1 (0: a free entry) and serial, its
;; flags, its source and the period it was set in
(declaim (type (simple-array (unsigned-byte 32) (64)) *audio-notify-queue* *audio-notify-flags*
               *audio-notify-start*)
         (type (simple-array (unsigned-byte 64) (64)) *audio-notify-source* *audio-notify-serial*)
         (type (unsigned-byte 32) *audio-notify-next* *audio-event-period*))
(defparameter *audio-notify-queue* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *audio-notify-flags* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *audio-notify-start* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *audio-notify-source* (make-array 64 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *audio-notify-serial* (make-array 64 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *audio-notify-next* 0)     ; the number of the next source
(defparameter *audio-event-period* 0)    ; the periods that sent their events

(defun audio-notify-reset ()
  (setq *audio-notify-next* 0 *audio-event-period* 0)
  (dotimes (i audio-notify-max) (setf (aref *audio-notify-queue* i) 0)))

(defun audio-notify-live (i)
  "the queue's slot when entry I names a queue that still is, else OBJ-MAX"
  (declare (type (unsigned-byte 32) i))
  (let ((q (aref *audio-notify-queue* i)))
    (if (and (/= q 0) (= (aref *obj-kind* (- q 1)) obj-equeue)
             (= (aref *obj-serial* (- q 1)) (aref *audio-notify-serial* i)))
        (- q 1)
        obj-max)))

(defun audio-notify-send ()
  "the events of the period that just ended"
  (setq *audio-event-period* (wrap 32 (+ *audio-event-period* 1)))
  (dotimes (i audio-notify-max)
    (let ((q (audio-notify-live i)) (flags (aref *audio-notify-flags* i)))
      (when (and (< q obj-max) (not (logtest flags cell_audio_eventflag_nomix)))
        (let ((every (* (if (logtest flags cell_audio_eventflag_decimate_2) 2 1)
                        (if (logtest flags cell_audio_eventflag_decimate_4) 4 1))))
          (when (= (logand (logxor *audio-event-period* (aref *audio-notify-start* i)) (- every 1)) 0)
            (eq-send q (aref *audio-notify-source* i) cell_audio_event_mix 0
                     (if (logtest flags cell_audio_eventflag_beforemix) (aref *audio-notify-source* i) 0))))))))

(defun audio-reset ()
  (setq *audio-init* 0 *audio-area* 0 *audio-said* 0 *audio-start-rem* 0
        *audio-counter* 0 *audio-start-usec* 0 *audio-forgotten* 0 *audio-last-usec* 0
        *audio-host-busy* 0 *audio-host-waiters* 0)
  (audio-notify-reset)
  (dotimes (p audio-port-count)
    (setf (aref *audio-port-state* p) audio-closed
          (aref *audio-port-dirty* p) 0)))

(defun audio-port-addr (p)
  (declare (type (unsigned-byte 32) p))
  (+ *audio-area* (* p audio-port-stride)))

(defun audio-index-addr (p)
  (declare (type (unsigned-byte 32) p))
  (+ *audio-area* audio-index-offset (* 16 p)))

(defun audio-block-bytes (p)
  "the size of one block of port P"
  (declare (type (unsigned-byte 32) p))
  (* (max 1 (aref *audio-port-channels* p)) cell_audio_block_samples 4))

(defun audio-block-addr (p)
  "the current block of port P"
  (declare (type (unsigned-byte 32) p))
  (+ (audio-port-addr p) (* (aref *audio-port-pos* p) (audio-block-bytes p))))

(defun audio-port-size (p)
  (declare (type (unsigned-byte 32) p))
  (* (aref *audio-port-blocks* p) (audio-block-bytes p)))

;;; ---- the period -------------------------------------------------------------------

(defun audio-port-block-written-p (p)
  "T when port P's current block has a sample that is not zero (dirty bit, 3-word probe, then HOST-MEM-HASH)"
  (declare (type (unsigned-byte 32) p))
  (when (= (aref *audio-port-channels* p) 0)
    (return-from audio-port-block-written-p nil))
  (let ((bytes (audio-block-bytes p)))
    (declare (type (unsigned-byte 32) bytes))
    (when (< bytes 8)
      (return-from audio-port-block-written-p nil))
    (let ((pos (aref *audio-port-pos* p)))
      (declare (type (unsigned-byte 32) pos))
      (when (logbitp pos (aref *audio-port-dirty* p))
        (return-from audio-port-block-written-p t))
      (let ((b (audio-block-addr p)))
        (declare (type (unsigned-byte 32) b))
        (if (or (/= (mem-read 64 b) 0)
                (/= (mem-read 64 (+ b (ash bytes -1))) 0)
                (/= (mem-read 64 (+ b (- bytes 8))) 0))
            t
            (let ((zh (cond ((= bytes 8192) audio-zero-hash-8192)
                            ((= bytes 2048) audio-zero-hash-2048)
                            (t audio-zero-hash-1024))))
              (declare (type (unsigned-byte 64) zh))
              (/= (host-mem-hash b bytes) zh)))))))

(defun audio-wait-world-stop ()
  "Park until any active stop-the-world completes before releasing or resuming after sched_lock."
  (let* ((saved-cur *thr-current*)
         (me (host-sched-self))
         (who (if (< me thread-max) me thread-max)))
    (declare (type (unsigned-byte 32) saved-cur me who))
    (loop while (/= *sched-world-stop* 0) do
      (sched-park-world-wait who +sched-lc-step+)
      (setq *thr-current* saved-cur)))
  nil)

(defun audio-host-wait-idle ()
  "Under sched_lock: wait until any in-flight unlocked host audio period completes."
  (when (and (sched-host-mode-p) (= (host-sched-held) 1))
    (let* ((saved-cur *thr-current*)
           (me (host-sched-self))
           (who (if (< me thread-max) me thread-max)))
      (declare (type (unsigned-byte 32) saved-cur me who))
      (when (or (/= *audio-host-busy* 0) (/= *sched-world-stop* 0))
        (setq *audio-host-waiters* (wrap 32 (+ *audio-host-waiters* 1)))
        (loop while (or (/= *audio-host-busy* 0) (/= *sched-world-stop* 0)) do
          (if (/= *sched-world-stop* 0)
              (sched-park-world-wait who +sched-lc-step+)
              (sched-host-away-wait 0))
          (setq *thr-current* saved-cur))
        (setq *audio-host-waiters* (wrap 32 (- *audio-host-waiters* 1))))))
  nil)

(defun audio-host-acquire ()
  "Serialise access to the shared audio staging area and host mixer sink across unlocked periods."
  (audio-host-wait-idle)
  (setq *audio-host-busy* 1)
  nil)

(defun audio-host-release ()
  (setq *audio-host-busy* 0)
  (when (and (> *audio-host-waiters* 0) (sched-host-mode-p) (= (host-sched-held) 1))
    (sched-lock-broadcast))
  nil)

(defun audio-host-flush (count counter)
  "Unlocked (no machine lock): feed COUNT staged port blocks and end period COUNTER on the host sink."
  (declare (type (unsigned-byte 32) count) (type (unsigned-byte 64) counter))
  (dotimes (i count)
    (host-audio-block (aref *audio-stage-port* i)
                      (aref *audio-stage-ea* i)
                      (aref *audio-stage-ch* i)
                      (aref *audio-stage-level* i)))
  (host-audio-period counter)
  nil)

(defun audio-period (now)
  "run one mixer period at the clock NOW: stage active blocks and advance guest state under
   sched_lock, then mix and flush to the host audio sink outside sched_lock (#5210) -> T when run,
   NIL if audio quit or another thread already advanced past NOW while waiting"
  (declare (type (unsigned-byte 64) now))
  (audio-host-acquire)
  (when (or (= *audio-init* 0)
            (< now (audio-period-start (+ *audio-counter* 1))))
    (audio-host-release)
    (return-from audio-period nil))
  (let ((count 0) (counter *audio-counter*))
    (declare (type (unsigned-byte 32) count) (type (unsigned-byte 64) counter))
    (dotimes (p audio-port-count)
      (when (= (aref *audio-port-state* p) audio-started)
        (let* ((pos (aref *audio-port-pos* p))
               (b (audio-block-addr p))
               (bytes (audio-block-bytes p))
               (ch (aref *audio-port-channels* p))
               (written (audio-port-block-written-p p)))
          (declare (type (unsigned-byte 32) pos b bytes ch))
          (when (/= ch 0)
            (let ((sea (if written
                           (+ *audio-area* audio-stage-offset (* p audio-stage-stride))
                           (+ *audio-area* audio-zero-stage-offset))))
              (declare (type (unsigned-byte 32) sea))
              (when written
                (guest-copy sea b bytes))
              (setf (aref *audio-stage-port* count) p
                    (aref *audio-stage-ea* count) sea
                    (aref *audio-stage-ch* count) ch
                    (aref *audio-stage-level* count) (aref *audio-port-level* p))
              (setq count (+ count 1))))
          (when written
            (guest-fill b bytes 0)
            (setf (aref *audio-port-dirty* p)
                  (logand (aref *audio-port-dirty* p)
                          (logxor #xFFFFFFFF (ldb (byte 32 0) (ash 1 pos)))))))))
    (setq *audio-counter* (wrap 64 (+ *audio-counter* 1)))
    (dotimes (p audio-port-count)
      (when (= (aref *audio-port-state* p) audio-started)
        (setf (aref *audio-port-counter* p) *audio-counter*
              (aref *audio-port-stamp* p) now
              (aref *audio-port-pos* p) (mod (+ (aref *audio-port-pos* p) 1) (aref *audio-port-blocks* p)))
        (mem-write 64 (audio-index-addr p) (aref *audio-port-pos* p))))
    (audio-notify-send)
    (if (and (sched-host-mode-p) (= (host-sched-held) 1))
        (let ((saved-cur *thr-current*))
          (declare (type (unsigned-byte 32) saved-cur))
          (when (/= *sched-world-stop* 0)
            (audio-wait-world-stop))
          (sched-host-away (saved-cur)
            (audio-host-flush count counter))
          (when (/= *sched-world-stop* 0)
            (audio-wait-world-stop)))
        (without-lock (machine)
          (audio-host-flush count counter))))
  (audio-host-release)
  t)

(defun audio-period-start (k)
  "the clock at which period K begins (preserving the exact 1/3 us remainder in *AUDIO-START-REM*)"
  (declare (type (unsigned-byte 64) k))
  (wrap 64 (+ *audio-start-usec*
              (floor (+ *audio-start-rem* (* (ldb (byte 48 0) k) audio-period-usec-x3)) 3))))

(defun audio-deadline-needed-p ()
  "T when the audio server needs a platform deadline: initialised, at least one started port
   or live non-NOMIX notify queue, and (once guest threads exist) at least one thread or unit alive"
  (and (/= *audio-init* 0)
       (or (= *thr-created* 0) (sched-ready-p) (sched-waiting-p) (os-busy-p))
       (or (dotimes (p audio-port-count nil)
             (when (= (aref *audio-port-state* p) audio-started) (return t)))
           (dotimes (i audio-notify-max nil)
             (let ((q (audio-notify-live i)))
               (when (and (< q obj-max)
                          (not (logtest (aref *audio-notify-flags* i) cell_audio_eventflag_nomix)))
                 (return t)))))))

(defun audio-next-deadline ()
  "the next moment the audio server owes a period, or NO-DEADLINE"
  (if (not (audio-deadline-needed-p))
      no-deadline
      (let ((next (audio-period-start (+ *audio-counter* 1))))
        (declare (type (unsigned-byte 64) next))
        (if (and (sched-host-mode-p) (/= *audio-last-usec* 0))
            (max next (wrap 64 (+ *audio-last-usec* (floor (+ audio-host-gap-usec-x3 2) 3))))
            next))))

(defun audio-periods-due (now)
  "the periods due at the clock NOW and not run yet"
  (declare (type (unsigned-byte 64) now))
  (let* ((k (ldb (byte 48 0) (+ *audio-counter* 1)))
         (num (+ *audio-start-rem* (* k audio-period-usec-x3)))
         (next (wrap 64 (+ *audio-start-usec* (floor num 3)))))
    (declare (type (unsigned-byte 64) k num next))
    (if (< now next)
        0
        (+ 1 (floor (+ (* (- now next) 3) (- 2 (mod num 3))) audio-period-usec-x3)))))

(defun audio-forget (n)
  "the N periods due first are not run: the ones after them keep their exact times"
  (declare (type (unsigned-byte 64) n))
  (let ((num (+ *audio-start-rem* (* (ldb (byte 48 0) n) audio-period-usec-x3))))
    (declare (type (unsigned-byte 64) num))
    (setq *audio-forgotten* (wrap 64 (+ *audio-forgotten* n))
          *audio-start-usec* (wrap 64 (+ *audio-start-usec* (floor num 3)))
          *audio-start-rem* (ldb (byte 8 0) (mod num 3))))
  nil)

(defun audio-block-written-p ()
  "T when the block some started port is at has a sample that is not zero: the game wrote it"
  (dotimes (p audio-port-count nil)
    (when (and (= (aref *audio-port-state* p) audio-started)
               (audio-port-block-written-p p))
      (return t))))

(defun audio-update-host (now)
  "host threads: periods due whose block is written run at once; periods whose block is empty
   drain proportionally at one period per AUDIO-HOST-GAP elapsed since the last period, capped
   to AUDIO-HOST-BURST-MAX periods per update so WSOLA keeps headroom; periods past
   AUDIO-MAX-CATCH-UP are forgotten"
  (declare (type (unsigned-byte 64) now))
  (when (= (audio-periods-due now) 0)
    (return-from audio-update-host nil))
  ;; Wait for any in-flight unlocked host period before reading due/written/gap or calling
  ;; audio-forget so a concurrent waiter never races ahead of NOW or double-forgets.
  (audio-host-wait-idle)
  (when (= *audio-init* 0)
    (return-from audio-update-host nil))
  (let ((due (audio-periods-due now)) (ran 0)
        (last-us *audio-last-usec*) (last-rem 0))
    (declare (type (unsigned-byte 64) due last-us) (type (unsigned-byte 32) ran)
             (type (unsigned-byte 8) last-rem))
    (when (> due audio-max-catch-up)
      (audio-forget (- due audio-max-catch-up))
      (setq due audio-max-catch-up))
    (loop while (and (> due 0) (< ran audio-host-burst-max) (/= *audio-init* 0)) do
      (let ((written (audio-block-written-p)))
        (unless (or written
                    (and (>= now last-us)
                         (>= (* (- now last-us) 3) (+ audio-host-gap-usec-x3 last-rem))))
          (return))
        (unless (audio-period now)
          (return))
        (when (= *audio-init* 0) (return))
        (setq *audio-last-usec* now
              ran (+ ran 1)
              due (min (- due 1) (audio-periods-due now)))
        (if (or written (= due 0) (>= ran audio-host-burst-max) (< now last-us))
            (setq last-us now last-rem 0)
            (let ((g (+ last-rem audio-host-gap-usec-x3)))
              (declare (type (unsigned-byte 64) g))
              (setq last-us (wrap 64 (+ last-us (floor g 3)))
                    last-rem (ldb (byte 8 0) (mod g 3))))))))
  nil)

(defun audio-update-all (now)
  "the deterministic scheduler: every period due, AUDIO-MAX-CATCH-UP at most; the ones past those forgotten"
  (declare (type (unsigned-byte 64) now))
  (let ((n 0))
    (declare (type (unsigned-byte 32) n))
    (loop while (and (< n audio-max-catch-up) (/= *audio-init* 0)
                     (>= now (audio-period-start (+ *audio-counter* 1)))) do
      (unless (audio-period now) (return))
      (setq n (+ n 1)))
    ;; far behind (the emulator was stopped): forget the missed periods without losing phase
    (when (and (/= *audio-init* 0) (>= now (audio-period-start (+ *audio-counter* 1))))
      (audio-forget (audio-periods-due now))))
  nil)

;; run the periods that are due by the clock
(defun audio-update ()
  (when (/= *audio-init* 0)
    (if (sched-host-mode-p)
        (audio-update-host (clock-now))
        (audio-update-all (clock-now))))
  nil)

(defun audio-say-forgotten ()
  "the run's summary line of the periods no update ran, when there are any"
  (unless (= *audio-forgotten* 0)
    (if (sched-host-mode-p)
        (lib:say 0 "run: audio: " (udec *audio-forgotten*) " of " (udec (wrap 64 (+ *audio-counter* *audio-forgotten*)))
                 " periods forgotten (a late update owes " (udec audio-max-catch-up) " at most on host threads)")
        (lib:say 0 "run: audio: " (udec *audio-forgotten*) " of " (udec (wrap 64 (+ *audio-counter* *audio-forgotten*)))
                 " periods forgotten (a late update owes " (udec audio-max-catch-up)
                 " at most on the deterministic scheduler)")))
  nil)

;;; ---- functions ------------------------------------------------------------------

(defhle "cellAudio" "cellAudioInit" ()
  (when (/= *audio-init* 0) (return-from hle cell_audio_error_already_init))
  (let ((a (hle-alloc audio-area-size #x10000)))
    (when (= a 0) (return-from hle cell_audio_error_audiosystem))
    (let ((now (clock-now)))
      (declare (type (unsigned-byte 64) now))
      (setq *audio-area* a *audio-init* 1 *audio-counter* 0 *audio-start-usec* now *audio-start-rem* 0
            *audio-forgotten* 0 *audio-last-usec* now))
    (audio-notify-reset)
    (dotimes (p audio-port-count)
      (setf (aref *audio-port-state* p) audio-closed
            (aref *audio-port-dirty* p) 0))
    cell_ok))

(defhle "cellAudio" "cellAudioQuit" ()
  (when (= *audio-init* 0) (return-from hle cell_audio_error_not_init))
  (audio-host-wait-idle)
  (when (= *audio-init* 0) (return-from hle cell_audio_error_not_init))
  (dotimes (p audio-port-count)
    (setf (aref *audio-port-state* p) audio-closed
          (aref *audio-port-dirty* p) 0))
  (arena-free *sys-arena* *audio-area*)
  (setq *audio-init* 0 *audio-area* 0)
  cell_ok)

(defhle "cellAudio" "cellAudioPortOpen" ((param u32) (port-num u32))
  (when (= *audio-init* 0) (return-from hle cell_audio_error_not_init))
  (when (or (= param 0) (= port-num 0)) (return-from hle cell_audio_error_param))
  (audio-update)
  (when (= *audio-init* 0) (return-from hle cell_audio_error_not_init))
  (let ((ch (guest-ref cell-audio-port-param n-channel param))
        (nb (guest-ref cell-audio-port-param n-block param))
        (attr (guest-ref cell-audio-port-param attr param))
        (p audio-port-count))
    (unless (or (= ch 0) (= ch 2) (= ch 8)) (return-from hle cell_audio_error_param))
    (unless (or (= nb 2) (= nb 4) (= nb 8) (= nb 16) (= nb 32)) (return-from hle cell_audio_error_param))
    ;; TODO: the BGM, secondary, personal and no-route outputs (attributes)
    (dotimes (i audio-port-count)
      (when (and (= p audio-port-count) (= (aref *audio-port-state* i) audio-closed)) (setq p i)))
    (when (= p audio-port-count) (return-from hle cell_audio_error_port_full))
    (setf (aref *audio-port-state* p) audio-opened
          (aref *audio-port-channels* p) ch
          (aref *audio-port-blocks* p) nb
          (aref *audio-port-attr* p) attr
          (aref *audio-port-pos* p) 0
          (aref *audio-port-dirty* p) 0
          (aref *audio-port-counter* p) *audio-counter*
          (aref *audio-port-stamp* p) (audio-period-start *audio-counter*)
          (aref *audio-port-level* p) (if (logtest attr cell_audio_portattr_initlevel)
                                          (guest-ref cell-audio-port-param level param)
                                          (f32-bits 1.0)))
    (guest-fill (audio-port-addr p) (audio-port-size p) 0)
    (mem-write 64 (audio-index-addr p) 0)
    (mem-write 32 port-num p)
    cell_ok))

(defun audio-port-error (p)
  "CELL_OK when P names an open port of an initialised audio system"
  (declare (type (unsigned-byte 32) p))
  (cond ((= *audio-init* 0) cell_audio_error_not_init)
        ((>= p audio-port-count) cell_audio_error_param)
        ((= (aref *audio-port-state* p) audio-closed) cell_audio_error_port_not_open)
        (t cell_ok)))

(defhle "cellAudio" "cellAudioGetPortConfig" ((port-num u32) (config u32))
  (when (= *audio-init* 0) (return-from hle cell_audio_error_not_init))
  (when (or (= config 0) (>= port-num audio-port-count)) (return-from hle cell_audio_error_param))
  (audio-update)
  (when (= *audio-init* 0) (return-from hle cell_audio_error_not_init))
  (let ((p port-num))
    (guest-set cell-audio-port-config read-index-addr config (audio-index-addr p))
    (guest-set cell-audio-port-config status config
               (case (aref *audio-port-state* p)
                 (0 cell_audio_status_close)
                 (1 cell_audio_status_ready)
                 (t cell_audio_status_run)))
    (guest-set cell-audio-port-config n-channel config (aref *audio-port-channels* p))
    (guest-set cell-audio-port-config n-block config (aref *audio-port-blocks* p))
    (guest-set cell-audio-port-config port-size config (audio-port-size p))
    (guest-set cell-audio-port-config port-addr config (audio-port-addr p))
    cell_ok))

(defhle "cellAudio" "cellAudioPortStart" ((port-num u32))
  (when (= *audio-init* 0) (return-from hle cell_audio_error_not_init))
  (when (>= port-num audio-port-count) (return-from hle cell_audio_error_param))
  (audio-update)
  (when (= *audio-init* 0) (return-from hle cell_audio_error_not_init))
  (case (aref *audio-port-state* port-num)
    (0 cell_audio_error_port_not_open)
    (2 cell_audio_error_port_already_run)
    (t (guest-fill (audio-port-addr port-num) (audio-port-size port-num) 0)
       (setf (aref *audio-port-state* port-num) audio-started
             (aref *audio-port-dirty* port-num) 0)
       cell_ok)))

(defhle "cellAudio" "cellAudioPortStop" ((port-num u32))
  (when (= *audio-init* 0) (return-from hle cell_audio_error_not_init))
  (when (>= port-num audio-port-count) (return-from hle cell_audio_error_param))
  (audio-update)
  (when (= *audio-init* 0) (return-from hle cell_audio_error_not_init))
  (if (= (aref *audio-port-state* port-num) audio-started)
      (progn (setf (aref *audio-port-state* port-num) audio-opened) cell_ok)
      cell_audio_error_port_not_run))

(defhle "cellAudio" "cellAudioPortClose" ((port-num u32))
  (let ((e (audio-port-error port-num)))
    (when (/= e cell_ok) (return-from hle e)))
  (audio-update)
  (let ((e (audio-port-error port-num)))
    (when (/= e cell_ok) (return-from hle e)))
  (setf (aref *audio-port-state* port-num) audio-closed
        (aref *audio-port-dirty* port-num) 0)
  cell_ok)

(defhle "cellAudio" "cellAudioGetPortTimestamp" ((port-num u32) (tag u64) (stamp u32))
  (let ((e (audio-port-error port-num)))
    (when (/= e cell_ok) (return-from hle e)))
  (audio-update)
  (let ((e (audio-port-error port-num)))
    (when (/= e cell_ok) (return-from hle e)))
  (let ((c (aref *audio-port-counter* port-num)))
    (cond ((< c tag) cell_audio_error_tag_not_found)
          (t (when (/= stamp 0)
               (mem-write 64 stamp
                          (wrap 64 (- (aref *audio-port-stamp* port-num)
                                      (floor (* (ldb (byte 48 0) (- c tag)) audio-period-usec-x3) 3)))))
             cell_ok))))

(defhle "cellAudio" "cellAudioGetPortBlockTag" ((port-num u32) (block-no u64) (tag u32))
  (let ((e (audio-port-error port-num)))
    (when (/= e cell_ok) (return-from hle e)))
  (audio-update)
  (let ((e (audio-port-error port-num)))
    (when (/= e cell_ok) (return-from hle e)))
  (cond ((>= block-no (aref *audio-port-blocks* port-num)) cell_audio_error_param)
        (t (when (/= tag 0)
             (mem-write 64 tag (wrap 64 (- (+ (aref *audio-port-counter* port-num) block-no)
                                           (aref *audio-port-pos* port-num)))))
           cell_ok)))

(defhle "cellAudio" "cellAudioSetPortLevel" ((port-num u32) (level f32))
  (let ((e (audio-port-error port-num)))
    (when (/= e cell_ok) (return-from hle e)))
  ;; TODO: the PS3 ramps to the new level over a few periods; a negative level is ignored
  (when (>= level 0.0)
    (setf (aref *audio-port-level* port-num) (f32-bits level)))
  cell_ok)

(defun f32-nan-p (x)
  (declare (type single-float x))
  (/= x x))

(defun audio-volume (v)
  "VOLUME clamped to [-16, 16]; NaN becomes 0"
  (declare (type single-float v))
  (if (f32-nan-p v) 0.0 (max -16.0 (min 16.0 v))))

(defhle "cellAudio" "cellAudioAddData" ((port-num u32) (src u32) (samples u32) (volume f32))
  (when (= *audio-init* 0) (return-from hle cell_audio_error_not_init))
  (when (or (>= port-num audio-port-count) (= src 0) (/= (logand src 3) 0)
            (/= samples cell_audio_block_samples))
    (return-from hle cell_audio_error_param))
  (audio-update)
  (when (= *audio-init* 0) (return-from hle cell_audio_error_not_init))
  (let ((ch (aref *audio-port-channels* port-num)))
    (when (or (= ch 0) (= (aref *audio-port-state* port-num) audio-closed)) (return-from hle cell_ok))
    (let ((dst (audio-block-addr port-num)) (v (audio-volume volume)))
      (dotimes (i (* samples ch))
        (let ((d (+ dst (* 4 i))))
          (mem-write 32 d (f32-bits (+ (bits-f32 (mem-read 32 d))
                                       (* (bits-f32 (mem-read 32 (+ src (* 4 i)))) v))))))
      (when (/= v 0.0)
        (setf (aref *audio-port-dirty* port-num)
              (ldb (byte 32 0) (logior (aref *audio-port-dirty* port-num)
                                       (ash 1 (aref *audio-port-pos* port-num))))))
      cell_ok)))

(defun audio-notify-create (cpu id key type)
  "an event queue of TYPE for the server's events, its id at ID and its key at KEY"
  (declare (type ppu cpu) (type (unsigned-byte 32) id key type))
  (when (or (= id 0) (= key 0)) (return-from audio-notify-create cell_audio_error_param))
  (let ((attr (prx-scratch))
        ;; 2 events deep for a game of an SDK up to 3.5x once the audio is on, else 8
        (depth (if (and (/= *audio-init* 0) (<= *process-sdk-version* #x35FFFF)) 2 8)))
    (guest-set sys-event-queue-attribute protocol attr sys_sync_fifo)
    (guest-set sys-event-queue-attribute type attr type)
    (guest-set sys-event-queue-attribute name attr 0)
    (dotimes (i audio-notify-max cell_audio_error_event_queue)
      (let ((r (call-lv2 "sys_event_queue_create" cpu id attr (+ audio-notify-key i) depth)))
        (cond ((= r cell_ok) (mem-write 64 key (+ audio-notify-key i)) (return cell_ok))
              ((/= r cell_eexist) (return r)))))))

(defhle "cellAudio" "cellAudioCreateNotifyEventQueue" ((id u32) (key u32))
  (audio-notify-create cpu id key sys_ppu_queue))

(defhle "cellAudio" "cellAudioCreateNotifyEventQueueEx" ((id u32) (key u32) (flags u32))
  (if (/= (logand flags (logxor #xFFFFFFFF cell_audio_createeventflag_spu)) 0)
      cell_audio_error_param
      (audio-notify-create cpu id key (if (logtest flags cell_audio_createeventflag_spu) sys_spu_queue sys_ppu_queue))))

(defun audio-notify-set (key flags)
  (declare (type (unsigned-byte 64) key) (type (unsigned-byte 32) flags))
  (when (= *audio-init* 0) (return-from audio-notify-set cell_audio_error_not_init))
  (audio-update)
  (when (= *audio-init* 0) (return-from audio-notify-set cell_audio_error_not_init))
  (let ((q (eq-find-key key)) (free audio-notify-max))
    (when (= q obj-max) (return-from audio-notify-set cell_audio_error_trans_event))
    (dotimes (i audio-notify-max)
      (let ((live (audio-notify-live i)))
        (cond ((= live q) (return-from audio-notify-set cell_audio_error_trans_event))   ; set already
              ((= live obj-max)
               ;; a queue that is no more gives its entry back
               (setf (aref *audio-notify-queue* i) 0)
               (when (= free audio-notify-max) (setq free i))))))
    (when (= free audio-notify-max)
      (lib:say 0 "audio: the notify event queue of key " (hex key 16) " is not set: " (udec audio-notify-max)
               " queues are set already, the most the HLE keeps")
      (return-from audio-notify-set cell_audio_error_event_queue))
    (setf (aref *audio-notify-queue* free) (+ q 1)
          (aref *audio-notify-serial* free) (aref *obj-serial* q)
          (aref *audio-notify-flags* free) flags
          (aref *audio-notify-start* free) *audio-event-period*
          (aref *audio-notify-source* free) (+ (ash process-pid 32) #x0E000000 (* #x100 *audio-notify-next*)))
    (setq *audio-notify-next* (mod (+ *audio-notify-next* 1) audio-notify-source-count))
    cell_ok))

(defhle "cellAudio" "cellAudioSetNotifyEventQueue" ((key u64))
  (audio-notify-set key 0))

(defhle "cellAudio" "cellAudioSetNotifyEventQueueEx" ((key u64) (flags u32))
  (if (logtest flags audio-eventflag-unknown) cell_audio_error_param (audio-notify-set key flags)))

(defun audio-notify-remove (key flags)
  (declare (type (unsigned-byte 64) key) (type (unsigned-byte 32) flags))
  (when (= *audio-init* 0) (return-from audio-notify-remove cell_audio_error_not_init))
  (audio-update)
  (when (= *audio-init* 0) (return-from audio-notify-remove cell_audio_error_not_init))
  (dotimes (i audio-notify-max cell_audio_error_trans_event)
    (let ((live (audio-notify-live i)))
      (when (and (< live obj-max) (= (aref *obj-key* live) key))
        ;; set with other flags: it stays
        (when (/= (aref *audio-notify-flags* i) flags) (return cell_audio_error_trans_event))
        (setf (aref *audio-notify-queue* i) 0)
        (return cell_ok)))))

(defhle "cellAudio" "cellAudioRemoveNotifyEventQueue" ((key u64))
  (audio-notify-remove key 0))

(defhle "cellAudio" "cellAudioRemoveNotifyEventQueueEx" ((key u64) (flags u32))
  (if (logtest flags audio-eventflag-unknown) cell_audio_error_param (audio-notify-remove key flags)))

;; the game's word that it took an event: the server keeps the time of it,
;; which nothing of the guest reads
(defhle "cellAudio" "cellAudioSendAck" ((data3 u64))
  (if (= *audio-init* 0) cell_audio_error_not_init cell_ok))

;; 2ch/6ch mixing helpers ([RPCS3] Modules/cellAudio.cpp, [CHONKYPS3], facts only).
(defun audio-add-ch-data (port-num src samples volume src-ch)
  (declare (type (unsigned-byte 32) port-num src samples src-ch) (type single-float volume))
  (when (= *audio-init* 0) (return-from audio-add-ch-data cell_audio_error_not_init))
  (when (or (>= port-num audio-port-count) (= src 0) (/= (logand src 3) 0)
            (/= samples cell_audio_block_samples))
    (return-from audio-add-ch-data cell_audio_error_param))
  (audio-update)
  (when (= *audio-init* 0) (return-from audio-add-ch-data cell_audio_error_not_init))
  (let ((ch (aref *audio-port-channels* port-num)))
    (when (or (= ch 0) (= (aref *audio-port-state* port-num) audio-closed))
      (return-from audio-add-ch-data cell_ok))
    (let ((dst (audio-block-addr port-num)) (v (audio-volume volume)))
      (declare (type (unsigned-byte 32) dst) (type single-float v))
      (dotimes (f samples)
        (dotimes (c src-ch)
          ;; 6ch source order is (L, C, R, SL, SR, LFE) -> 8ch port order (0, 2, 1, 4, 5, 3)
          (let ((dc (if (= src-ch 6)
                        (case c (0 0) (1 2) (2 1) (3 4) (4 5) (t 3))
                        c)))
            (declare (type (unsigned-byte 32) dc))
            (when (< dc ch)
              (let ((d (+ dst (* 4 (+ (* f ch) dc))))
                    (s (+ src (* 4 (+ (* f src-ch) c)))))
                (mem-write 32 d (f32-bits (+ (bits-f32 (mem-read 32 d))
                                             (* (bits-f32 (mem-read 32 s)) v)))))))))
      (when (/= v 0.0)
        (setf (aref *audio-port-dirty* port-num)
              (ldb (byte 32 0) (logior (aref *audio-port-dirty* port-num)
                                       (ash 1 (aref *audio-port-pos* port-num))))))
      cell_ok)))

(defhle "cellAudio" "cellAudioAdd2chData" ((port-num u32) (src u32) (samples u32) (volume f32))
  (audio-add-ch-data port-num src samples volume 2))

(defhle "cellAudio" "cellAudioAdd6chData" ((port-num u32) (src u32) (volume f32))
  (audio-add-ch-data port-num src cell_audio_block_samples volume 6))

(defhle "cellAudio" "cellAudioMiscSetAccessoryVolume" ((dev-num u32) (volume f32))
  (declare (ignorable dev-num volume))
  (cond ((= *audio-init* 0) cell_audio_error_not_init)
        (t (unless (logbitp 0 *audio-said*)
             (setq *audio-said* (logior *audio-said* 1))
             (lib:say 0 "lv2: cellAudioMiscSetAccessoryVolume: accessory audio devices are not modelled (answered CELL_OK)"))
           cell_ok)))

(defhle "cellAudio" "cellAudioSetPersonalDevice" ((i-personal-stream u32) (i-device u32))
  (declare (ignorable i-personal-stream i-device))
  (cond ((= *audio-init* 0) cell_audio_error_not_init)
        (t (unless (logbitp 1 *audio-said*)
             (setq *audio-said* (logior *audio-said* 2))
             (lib:say 0 "lv2: cellAudioSetPersonalDevice: personal audio devices are not modelled (answered CELL_OK)"))
           cell_ok)))

(defhle "cellAudio" "cellAudioUnsetPersonalDevice" ((i-personal-stream u32))
  (declare (ignorable i-personal-stream))
  (cond ((= *audio-init* 0) cell_audio_error_not_init)
        (t (unless (logbitp 2 *audio-said*)
             (setq *audio-said* (logior *audio-said* 4))
             (lib:say 0 "lv2: cellAudioUnsetPersonalDevice: personal audio devices are not modelled (answered CELL_OK)"))
           cell_ok)))
