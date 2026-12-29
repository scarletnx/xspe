;;;; thread.lisp - Cafe OS guest threads on xspe's shared thread machinery (src/core/sched) [WUT].
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Each Cafe OS OSThread occupies a slot (0..+cafe-thread-max+-1) of src/core/sched's thread
;;;; table (*thr-state*, *thr-prio*, *thr-mask*, *thr-fresh*, *thr-current*, sched-block/wake).
;;;; Slot 0 is the main thread (Core 1); worker threads created via OSCreateThread take slots
;;;; 1..63 and swap their Espresso PPU register state into the board's active CPU on switch.
;;;;
;;;; Blocking Cafe OS calls (OSWaitEvent, OSWaitSemaphore, OSReceiveMessage, OSJoinThread)
;;;; block the caller via sched:sched-block and rewind pc/npc by 4 back to the thunk's sc so
;;;; waking re-executes the call with its original PowerPC EABI argument registers intact.

(in-package :os.cafe)

(defconstant +cafe-thread-max+ 64)
(defconstant +cafe-mtx-track-max+ 256)
(defconstant +os-thread-tag+  #x74487244) ; "tHrD" [WUT]

;; Wait object kinds (nonzero; sched:wait-none is 0)
(defconstant +cafe-wait-event+ 1)
(defconstant +cafe-wait-sema+  2)
(defconstant +cafe-wait-msgq-recv+ 3)
(defconstant +cafe-wait-msgq-send+ 4)
(defconstant +cafe-wait-join+  5)
(defconstant +cafe-wait-mutex+ 6)
(defconstant +cafe-wait-cond+  7)
(defconstant +cafe-wait-sleep+ 8)
(defconstant +cafe-wait-rendez+ 9)
(defconstant +cafe-wait-vsync+ 10)

;; Saved Espresso PPU state per Cafe OS thread slot (64 slots x 32 GPR/FPR/PS1 + SPRs)
(declaim (type (simple-array (unsigned-byte 64) (2048)) *ct-gpr* *ct-fpr* *ct-ps1*)
         (type (simple-array (unsigned-byte 64) (64)) *ct-pc* *ct-npc* *ct-lr* *ct-ctr* *ct-xer* *ct-fpscr*
               *ct-sleep-until*)
         (type (simple-array (unsigned-byte 32) (64))
               *ct-cr* *ct-pir* *ct-obj* *ct-entry* *ct-argc* *ct-argv*
               *ct-stack* *ct-stack-size* *ct-suspend* *ct-exit* *ct-r2* *ct-r13* *ct-cond-count*
               *ct-tls-base*)
         (type (simple-array (unsigned-byte 8) (64)) *ct-detached* *ct-timed-out*)
         (type (simple-array (unsigned-byte 8) (256)) *ct-mtx-slot*)
         (type (simple-array (unsigned-byte 32) (256)) *ct-mtx-addr*)
         (type u32 *cafe-threads-created* *cafe-context-switches* *cafe-last-core* *cafe-deadlock-said*)
         (type u64 *ct-sleep-bits*))
(defparameter *ct-gpr* (make-array 2048 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *ct-fpr* (make-array 2048 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *ct-ps1* (make-array 2048 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *ct-pc* (make-array 64 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *ct-npc* (make-array 64 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *ct-lr* (make-array 64 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *ct-ctr* (make-array 64 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *ct-xer* (make-array 64 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *ct-fpscr* (make-array 64 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *ct-sleep-until* (make-array 64 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *ct-cr* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ct-pir* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 1))
(defparameter *ct-obj* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ct-entry* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ct-argc* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ct-argv* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ct-stack* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ct-stack-size* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ct-suspend* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ct-exit* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ct-r2* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ct-r13* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ct-cond-count* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ct-tls-base* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ct-detached* (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *ct-timed-out* (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *ct-mtx-slot* (make-array 256 :element-type '(unsigned-byte 8) :initial-element 255))
(defparameter *ct-mtx-addr* (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *cafe-threads-created* 0)
(defparameter *cafe-context-switches* 0)
(defparameter *cafe-last-core* 1)
(defparameter *cafe-deadlock-said* 0)
(defparameter *ct-sleep-bits* 0)

(defun cafe-thunk-addr (id)
  "Guest address of Cafe OS HLE thunk slot ID."
  (declare (type u32 id))
  (+ +hle-thunk-base+ (* id 8)))

(defun cafe-sched-reset (main-thread-obj)
  "Reset Cafe OS thread table on src/core/sched with slot 0 as the main thread on Core 1."
  (declare (type u32 main-thread-obj))
  (sched:sched-threads-reset)
  (sched:sched-reset)
  (setq *cafe-threads-created* 0 *cafe-context-switches* 0 *cafe-last-core* 1 *cafe-deadlock-said* 0
        *ct-sleep-bits* 0)
  (dotimes (i +cafe-mtx-track-max+)
    (setf (aref *ct-mtx-slot* i) 255 (aref *ct-mtx-addr* i) 0))
  (dotimes (i +cafe-thread-max+)
    (setf (aref *ct-obj* i) 0 (aref *ct-entry* i) 0 (aref *ct-argc* i) 0 (aref *ct-argv* i) 0
          (aref *ct-stack* i) 0 (aref *ct-stack-size* i) 0 (aref *ct-suspend* i) 0
          (aref *ct-exit* i) 0 (aref *ct-r2* i) 0 (aref *ct-r13* i) 0 (aref *ct-cond-count* i) 0
          (aref *ct-tls-base* i) 0 (aref *ct-sleep-until* i) 0 (aref *ct-pir* i) 1
          (aref *ct-detached* i) 0 (aref *ct-timed-out* i) 0))
  (setf (aref sched:*thr-state* 0) sched:thread-ready
        (aref sched:*thr-fresh* 0) 0
        (aref sched:*thr-prio* 0) 16
        (aref sched:*thr-mask* 0) 2
        (aref *ct-obj* 0) main-thread-obj
        (aref *ct-pir* 0) 1
        sched:*thr-current* 0
        sched:*sched-switch* 0)
  (sched:sched-ready-bit-set 0)
  nil)

(defun ct-save (slot cpu)
  "Save Espresso CPU registers into thread SLOT."
  (declare (type u32 slot) (type ppu cpu))
  (let ((base (* slot 32))
        (gpr (ppu-gpr cpu))
        (fpr (ppu-fpr cpu))
        (ps1 (ppu-ps1 cpu)))
    (declare (type u32 base))
    (dotimes (i 32)
      (setf (aref *ct-gpr* (+ base i)) (aref gpr i)
            (aref *ct-fpr* (+ base i)) (aref fpr i)
            (aref *ct-ps1* (+ base i)) (aref ps1 i)))
    (setf (aref *ct-pc* slot) (ppu-pc cpu)
          (aref *ct-npc* slot) (ppu-npc cpu)
          (aref *ct-lr* slot) (ppu-lr cpu)
          (aref *ct-ctr* slot) (ppu-ctr cpu)
          (aref *ct-xer* slot) (ppu-xer cpu)
          (aref *ct-fpscr* slot) (ppu-fpscr cpu)
          (aref *ct-cr* slot) (ppu-cr cpu)
          (aref *ct-pir* slot) (wrap 32 (aref (ppu-spr cpu) +spr-pir+))))
  nil)

(defun ct-load (slot cpu)
  "Load thread SLOT's saved Espresso registers into CPU."
  (declare (type u32 slot) (type ppu cpu))
  (let ((base (* slot 32))
        (gpr (ppu-gpr cpu))
        (fpr (ppu-fpr cpu))
        (ps1 (ppu-ps1 cpu)))
    (declare (type u32 base))
    (dotimes (i 32)
      (setf (aref gpr i) (aref *ct-gpr* (+ base i))
            (aref fpr i) (aref *ct-fpr* (+ base i))
            (aref ps1 i) (aref *ct-ps1* (+ base i))))
    (setf (ppu-pc cpu) (aref *ct-pc* slot)
          (ppu-npc cpu) (aref *ct-npc* slot)
          (ppu-lr cpu) (aref *ct-lr* slot)
          (ppu-ctr cpu) (aref *ct-ctr* slot)
          (ppu-xer cpu) (aref *ct-xer* slot)
          (ppu-fpscr cpu) (aref *ct-fpscr* slot)
          (ppu-cr cpu) (aref *ct-cr* slot)
          (ppu-reserve-valid cpu) 0
          (ppu-exc cpu) 0
          (aref (ppu-spr cpu) +spr-pir+) (aref *ct-pir* slot)
          (aref (ppu-spr cpu) +spr-upir+) (aref *ct-pir* slot)))
  nil)

(defun ct-setup-fresh (slot cpu)
  "Initialise Espresso CPU registers for SLOT's first run per PowerPC EABI and Cafe OS [WUT]."
  (declare (type u32 slot) (type ppu cpu))
  (let ((gpr (ppu-gpr cpu))
        (fpr (ppu-fpr cpu))
        (ps1 (ppu-ps1 cpu))
        (sp (logand (wrap 32 (- (aref *ct-stack* slot) 16)) #xFFFFFFF0))
        (entry (aref *ct-entry* slot))
        (pir (aref *ct-pir* slot)))
    (declare (type u32 sp entry pir))
    (dotimes (i 32)
      (setf (aref gpr i) 0 (aref fpr i) 0 (aref ps1 i) 0))
    ;; Clear initial EABI backchain word on the new thread's stack
    (when (/= sp 0) (cafe-hw-write32 sp 0))
    (setf (aref gpr 1) sp
          (aref gpr 2) (aref *ct-r2* slot)
          (aref gpr 3) (aref *ct-argc* slot)
          (aref gpr 4) (aref *ct-argv* slot)
          (aref gpr 13) (aref *ct-r13* slot)
          (ppu-cr cpu) 0
          (ppu-xer cpu) 0
          (ppu-ctr cpu) 0
          (ppu-fpscr cpu) 0
          (ppu-lr cpu) (cafe-thunk-addr +cafe-os-exit-thread+)
          (ppu-pc cpu) entry
          (ppu-npc cpu) entry
          (ppu-msr cpu) #x0000B000
          (ppu-hid2 cpu) #xE0000000
          (ppu-reserve-valid cpu) 0
          (ppu-exc cpu) 0
          (aref (ppu-spr cpu) +spr-pir+) pir
          (aref (ppu-spr cpu) +spr-upir+) pir)
    (setf (aref sched:*thr-fresh* slot) 0))
  nil)

(defun cafe-find-thread-slot (thread-obj)
  "Find slot index for guest OSThread* THREAD-OBJ, or +cafe-thread-max+ if absent."
  (declare (type u32 thread-obj))
  (when (= thread-obj 0) (return-from cafe-find-thread-slot +cafe-thread-max+))
  (dotimes (i +cafe-thread-max+ +cafe-thread-max+)
    (when (and (/= (aref sched:*thr-state* i) sched:thread-free)
               (= (aref *ct-obj* i) thread-obj))
      (return-from cafe-find-thread-slot i))))

(defun cafe-alloc-thread-slot (thread-obj)
  "Reuse THREAD-OBJ's existing slot or allocate a free worker slot (1..63), else +cafe-thread-max+."
  (declare (type u32 thread-obj))
  (let ((existing (cafe-find-thread-slot thread-obj)))
    (declare (type u32 existing))
    (when (< existing +cafe-thread-max+)
      (return-from cafe-alloc-thread-slot existing)))
  (let ((i 1))
    (declare (type u32 i))
    (loop while (< i +cafe-thread-max+) do
      (when (= (aref sched:*thr-state* i) sched:thread-free)
        (return-from cafe-alloc-thread-slot i))
      (setq i (+ i 1))))
  ;; Reclaim any detached zombie slot if full
  (let ((i 1))
    (declare (type u32 i))
    (loop while (< i +cafe-thread-max+) do
      (when (and (= (aref sched:*thr-state* i) sched:thread-zombie)
                 (= (aref *ct-detached* i) 1))
        (setf (aref sched:*thr-state* i) sched:thread-free)
        (return-from cafe-alloc-thread-slot i))
      (setq i (+ i 1))))
  +cafe-thread-max+)

(defun cafe-current-thread-obj ()
  "Guest OSThread* of the currently running Cafe OS thread."
  (aref *ct-obj* sched:*thr-current*))

(defun ct-sleep-set (slot due)
  "Store timebase deadline DUE for thread SLOT and maintain *CT-SLEEP-BITS*."
  (declare (type u32 slot) (type u64 due))
  (setf (aref *ct-sleep-until* slot) due)
  (let ((bit (wrap 64 (ash (the u64 1) (logand slot 63)))))
    (declare (type u64 bit))
    (if (/= due 0)
        (setq *ct-sleep-bits* (logior *ct-sleep-bits* bit))
        (setq *ct-sleep-bits* (logand *ct-sleep-bits* (lognot bit)))))
  nil)

(defun cafe-sched-ready-bits ()
  "64-bit mask of ready Cafe OS thread slots (0..63), syncing *THR-READY-BITS* if dirty."
  (when (/= sched:*thr-ready-dirty* 0)
    (sched:sched-ready-bits-sync))
  (aref sched:*thr-ready-bits* 0))

(defun cafe-sched-ready-count ()
  "Number of Cafe OS threads currently in sched:thread-ready."
  (wrap 32 (popcnt 64 (cafe-sched-ready-bits))))

(defun cafe-other-ready-p ()
  "1 when at least one Cafe OS thread other than *thr-current* is ready, else 0."
  (let* ((cur sched:*thr-current*)
         (bits (cafe-sched-ready-bits))
         (other (if (< cur +cafe-thread-max+)
                    (let ((bit (wrap 64 (ash (the u64 1) (logand cur 63)))))
                      (declare (type u64 bit))
                      (logand bits (lognot bit)))
                    bits)))
    (declare (type u32 cur) (type u64 bits other))
    (if (/= other 0) 1 0)))

(defun cafe-sched-need-switch-p ()
  "1 when the board run loop should invoke CAFE-SCHED-SWITCH, else 0."
  (if (or (/= sched:*sched-switch* 0)
          (/= (aref sched:*thr-state* sched:*thr-current*) sched:thread-ready))
      1
      0))

(defun cafe-sched-wake-due ()
  "Wake sleeping or timed-out Cafe OS threads whose timebase deadline has passed."
  (let ((bits (logand *ct-sleep-bits* (aref sched:*thr-waiting-bits* 0))))
    (declare (type u64 bits))
    (when (= bits 0) (return-from cafe-sched-wake-due nil))
    (let ((now (ppu-timebase)))
      (declare (type u64 now))
      (loop while (/= bits 0) do
        (let ((i (ctz 64 bits)))
          (declare (type u32 i))
          (setq bits (logand bits (- bits 1)))
          (if (= (aref sched:*thr-state* i) sched:thread-waiting)
              (let ((due (aref *ct-sleep-until* i)))
                (declare (type u64 due))
                (when (and (> due 0) (>= now due))
                  (let ((sobj (aref *ct-obj* i)))
                    (declare (type u32 sobj))
                    (when (/= sobj 0)
                      (cafe-hw-write8 (wrap 32 (+ sobj #x324)) 1)) ; OS_THREAD_STATE_READY
                    (when (/= (aref sched:*thr-wait* i) +cafe-wait-sleep+)
                      (setf (aref *ct-timed-out* i) 1))
                    (ct-sleep-set i 0)
                    (sched:sched-wake i 0))))
              (sched:sched-wait-bit-clear i))))))
  nil)

(defun cafe-sched-next-deadline ()
  "Earliest nonzero timebase deadline across waiting Cafe OS threads, or 0 if none have a deadline."
  (let ((bits (logand *ct-sleep-bits* (aref sched:*thr-waiting-bits* 0)))
        (best #xFFFFFFFFFFFFFFFF)
        (found 0))
    (declare (type u64 bits best) (type u8 found))
    (loop while (/= bits 0) do
      (let ((i (ctz 64 bits)))
        (declare (type u32 i))
        (setq bits (logand bits (- bits 1)))
        (if (= (aref sched:*thr-state* i) sched:thread-waiting)
            (let ((due (aref *ct-sleep-until* i)))
              (declare (type u64 due))
              (when (and (> due 0) (< due best))
                (setq best due found 1)))
            (sched:sched-wait-bit-clear i))))
    (if (= found 1) best 0)))

(defun cafe-sched-has-vsync-waiter-p ()
  "1 if any waiting Cafe OS thread is blocked on GX2WaitForVsync (+cafe-wait-vsync+), else 0."
  (let ((bits (aref sched:*thr-waiting-bits* 0)))
    (declare (type u64 bits))
    (loop while (/= bits 0) do
      (let ((i (ctz 64 bits)))
        (declare (type u32 i))
        (setq bits (logand bits (- bits 1)))
        (if (= (aref sched:*thr-state* i) sched:thread-waiting)
            (when (= (aref sched:*thr-wait* i) +cafe-wait-vsync+)
              (return-from cafe-sched-has-vsync-waiter-p 1))
            (sched:sched-wait-bit-clear i)))))
  0)

(defun cafe-say-wait-kind (kind)
  "Write the human-readable name for Cafe OS wait kind KIND."
  (declare (type u8 kind))
  (case kind
    (1 (host-write-string "event"))
    (2 (host-write-string "sema"))
    (3 (host-write-string "msgq-recv"))
    (4 (host-write-string "msgq-send"))
    (5 (host-write-string "join"))
    (6 (host-write-string "mutex"))
    (7 (host-write-string "cond"))
    (8 (host-write-string "sleep"))
    (9 (host-write-string "rendez"))
    (10 (host-write-string "vsync"))
    (t (host-write-string "unknown")))
  nil)

(defun cafe-sched-say-deadlock ()
  "Print a one-time diagnostic listing every waiting Cafe OS thread when all threads block with no deadline."
  (when (= *cafe-deadlock-said* 0)
    (setq *cafe-deadlock-said* 1)
    (host-write-string "cafe: deadlock (all threads waiting with no deadline):")
    (host-newline)
    (dotimes (i +cafe-thread-max+)
      (when (= (aref sched:*thr-state* i) sched:thread-waiting)
        (host-write-string "cafe:   slot ")
        (host-write-udec i)
        (host-write-string " thread ")
        (host-write-hex (aref *ct-obj* i) 8)
        (host-write-string " wait ")
        (cafe-say-wait-kind (aref sched:*thr-wait* i))
        (host-write-string " obj ")
        (host-write-hex (wrap 32 (aref sched:*thr-wobj* i)) 8)
        (host-newline))))
  nil)

(defun cafe-mtx-track-acquire (slot mtx)
  "Record that thread SLOT owns guest mutex MTX so exit/cancel unlocks it [DECAF]."
  (declare (type u32 slot mtx))
  (when (or (= mtx 0) (>= slot +cafe-thread-max+))
    (return-from cafe-mtx-track-acquire nil))
  (let ((free +cafe-mtx-track-max+))
    (declare (type u32 free))
    (dotimes (i +cafe-mtx-track-max+)
      (let ((s (aref *ct-mtx-slot* i)))
        (declare (type u8 s))
        (when (and (= s slot) (= (aref *ct-mtx-addr* i) mtx))
          (return-from cafe-mtx-track-acquire nil))
        (when (and (= free +cafe-mtx-track-max+) (= s 255))
          (setq free i))))
    (when (< free +cafe-mtx-track-max+)
      (setf (aref *ct-mtx-slot* free) (ldb (byte 8 0) slot)
            (aref *ct-mtx-addr* free) mtx)))
  nil)

(defun cafe-mtx-track-release (slot mtx)
  "Forget ownership of guest mutex MTX by thread SLOT."
  (declare (type u32 slot mtx))
  (dotimes (i +cafe-mtx-track-max+)
    (when (and (= (aref *ct-mtx-slot* i) slot) (= (aref *ct-mtx-addr* i) mtx))
      (setf (aref *ct-mtx-slot* i) 255 (aref *ct-mtx-addr* i) 0)))
  nil)

(defun cafe-sched-release-mutexes (slot obj)
  "Unlock every mutex owned by exiting/cancelled thread SLOT (guest OSThread* OBJ) and wake waiters [DECAF]."
  (declare (type u32 slot obj))
  (when (= obj 0) (return-from cafe-sched-release-mutexes nil))
  (dotimes (i +cafe-mtx-track-max+)
    (when (= (aref *ct-mtx-slot* i) slot)
      (let ((mtx (aref *ct-mtx-addr* i)))
        (declare (type u32 mtx))
        (setf (aref *ct-mtx-slot* i) 255 (aref *ct-mtx-addr* i) 0)
        (when (and (/= mtx 0) (= (cafe-hw-read32 (wrap 32 (+ mtx #x1C))) obj))
          (cafe-hw-write32 (wrap 32 (+ mtx #x20)) 0)
          (cafe-hw-write32 (wrap 32 (+ mtx #x1C)) 0)
          (cafe-sched-wake-all +cafe-wait-mutex+ mtx)))))
  ;; Also unlock any mutex actively waited on by another thread if the tracking table overflowed
  (dotimes (j +cafe-thread-max+)
    (when (and (= (aref sched:*thr-state* j) sched:thread-waiting)
               (= (aref sched:*thr-wait* j) +cafe-wait-mutex+))
      (let ((mtx (wrap 32 (aref sched:*thr-wobj* j))))
        (declare (type u32 mtx))
        (when (and (/= mtx 0) (= (cafe-hw-read32 (wrap 32 (+ mtx #x1C))) obj))
          (cafe-hw-write32 (wrap 32 (+ mtx #x20)) 0)
          (cafe-hw-write32 (wrap 32 (+ mtx #x1C)) 0)
          (cafe-sched-wake-all +cafe-wait-mutex+ mtx)))))
  nil)

(defun cafe-sched-sleep (ticks)
  "OSSleepTicks: sleep the current thread for TICKS timebase ticks, letting time advance when all threads wait [WUT]."
  (declare (type u64 ticks))
  (let ((cur sched:*thr-current*)
        (cobj (aref *ct-obj* sched:*thr-current*)))
    (declare (type u32 cur cobj))
    (cond ((> ticks 0)
           (let ((due (wrap 64 (+ (ppu-timebase) ticks))))
             (declare (type u64 due))
             (ct-sleep-set cur (if (= due 0) 1 due))
             (setf (aref *ct-timed-out* cur) 0))
           (when (/= cobj 0)
             (cafe-hw-write8 (wrap 32 (+ cobj #x324)) 4)) ; OS_THREAD_STATE_WAITING
           (sched:sched-block cur +cafe-wait-sleep+ 0 sched:no-deadline))
          ((/= (cafe-other-ready-p) 0)
           (setq sched:*sched-switch* 1))))
  nil)

(defun cafe-sched-pick-on-core (core excl)
  "Pick the highest-priority ready Cafe OS thread whose affinity mask includes CORE (0..2), excluding EXCL."
  (declare (type u32 core excl))
  (let* ((bit (ash 1 core))
         (raw (cafe-sched-ready-bits))
         (bits (if (< excl +cafe-thread-max+)
                   (let ((ebit (wrap 64 (ash (the u64 1) (logand excl 63)))))
                     (declare (type u64 ebit))
                     (logand raw (lognot ebit)))
                   raw))
         (best +cafe-thread-max+))
    (declare (type u64 bit raw bits) (type u32 best))
    (loop while (/= bits 0) do
      (let ((i (ctz 64 bits)))
        (declare (type u32 i))
        (setq bits (logand bits (- bits 1)))
        (when (and (= (aref sched:*thr-state* i) sched:thread-ready)
                   (/= (logand (aref sched:*thr-mask* i) bit) 0))
          (when (or (= best +cafe-thread-max+)
                    (< (aref sched:*thr-prio* i) (aref sched:*thr-prio* best))
                    (and (= (aref sched:*thr-prio* i) (aref sched:*thr-prio* best))
                         (sched:sched-runs-before i best)))
            (setq best i)))))
    best))

(defun cafe-sched-pick ()
  "Tri-core Espresso scheduler: advance across cores (0, 1, 2) without assigning the same ready thread to two cores."
  (let* ((cur sched:*thr-current*)
         (cur-ready (if (and (< cur +cafe-thread-max+)
                             (= (aref sched:*thr-state* cur) sched:thread-ready))
                        cur
                        +cafe-thread-max+)))
    (declare (type u32 cur cur-ready))
    ;; First try the other two Espresso cores, excluding cur if cur is still runnable on *cafe-last-core*
    (dotimes (step 2)
      (let* ((core (mod (+ *cafe-last-core* step 1) 3))
             (cand (cafe-sched-pick-on-core core cur-ready)))
        (declare (type u32 core cand))
        (when (< cand +cafe-thread-max+)
          (setq *cafe-last-core* core)
          (setf (aref *ct-pir* cand) core)
          (return-from cafe-sched-pick cand))))
    ;; Otherwise schedule on *cafe-last-core* (then any other core if cur blocked/exited)
    (let ((cand (cafe-sched-pick-on-core *cafe-last-core* +cafe-thread-max+)))
      (declare (type u32 cand))
      (when (< cand +cafe-thread-max+)
        (setf (aref *ct-pir* cand) *cafe-last-core*)
        (return-from cafe-sched-pick cand)))
    (dotimes (step 2)
      (let* ((core (mod (+ *cafe-last-core* step 1) 3))
             (cand (cafe-sched-pick-on-core core +cafe-thread-max+)))
        (declare (type u32 core cand))
        (when (< cand +cafe-thread-max+)
          (setq *cafe-last-core* core)
          (setf (aref *ct-pir* cand) core)
          (return-from cafe-sched-pick cand)))))
  ;; Fallback if a ready thread has an empty affinity mask
  (let ((bits (cafe-sched-ready-bits))
        (best +cafe-thread-max+))
    (declare (type u64 bits) (type u32 best))
    (loop while (/= bits 0) do
      (let ((i (ctz 64 bits)))
        (declare (type u32 i))
        (setq bits (logand bits (- bits 1)))
        (when (= (aref sched:*thr-state* i) sched:thread-ready)
          (when (or (= best +cafe-thread-max+)
                    (< (aref sched:*thr-prio* i) (aref sched:*thr-prio* best))
                    (and (= (aref sched:*thr-prio* i) (aref sched:*thr-prio* best))
                         (sched:sched-runs-before i best)))
            (setq best i)))))
    best))

(defun cafe-sched-switch (cpu)
  "Context-switch Espresso CPU to the next ready Cafe OS thread chosen by src/core/sched."
  (declare (type ppu cpu))
  (setq sched:*sched-switch* 0)
  (cafe-sched-wake-due)
  (let ((cur sched:*thr-current*)
        (next (cafe-sched-pick)))
    (declare (type u32 cur next))
    (when (= next +cafe-thread-max+)
      (return-from cafe-sched-switch 0))
    (when (= next cur)
      (let ((pir (aref *ct-pir* cur)))
        (declare (type u32 pir))
        (setf (aref (ppu-spr cpu) +spr-pir+) pir
              (aref (ppu-spr cpu) +spr-upir+) pir))
      (setq sched:*sched-stamp* (+ sched:*sched-stamp* 1))
      (setf (aref sched:*thr-stamp* cur) sched:*sched-stamp*)
      (return-from cafe-sched-switch 0))
    ;; Save outgoing thread state (and update guest OSThread state byte)
    (ct-save cur cpu)
    (let ((cobj (aref *ct-obj* cur)))
      (declare (type u32 cobj))
      (when (and (/= cobj 0) (= (aref sched:*thr-state* cur) sched:thread-ready))
        (cafe-hw-write8 (wrap 32 (+ cobj #x324)) 1))) ; OS_THREAD_STATE_READY
    ;; Load or initialise incoming thread
    (if (= (aref sched:*thr-fresh* next) 1)
        (ct-setup-fresh next cpu)
        (ct-load next cpu))
    (let ((nobj (aref *ct-obj* next)))
      (declare (type u32 nobj))
      (when (/= nobj 0)
        (cafe-hw-write8 (wrap 32 (+ nobj #x324)) 2))) ; OS_THREAD_STATE_RUNNING
    (setq sched:*thr-current* next
          sched:*sched-stamp* (+ sched:*sched-stamp* 1)
          *cafe-context-switches* (+ *cafe-context-switches* 1))
    (setf (aref sched:*thr-stamp* next) sched:*sched-stamp*)
    1))

(defun cafe-sched-terminate-slot (slot code)
  "Terminate non-main thread SLOT with exit value CODE, releasing owned mutexes and waking joiners [WUT][DECAF]."
  (declare (type u32 slot code))
  (let ((obj (aref *ct-obj* slot)))
    (declare (type u32 obj))
    (when (= (aref sched:*thr-state* slot) sched:thread-waiting)
      (sched:sched-wake slot 0))
    (cafe-sched-release-mutexes slot obj)
    (ct-sleep-set slot 0)
    (setf (aref *ct-exit* slot) code
          (aref *ct-timed-out* slot) 0)
    (when (/= obj 0)
      (cafe-hw-write32 (wrap 32 (+ obj #x334)) code)
      (cafe-hw-write8 (wrap 32 (+ obj #x324)) 8)) ; OS_THREAD_STATE_MORIBUND
    (setf (aref sched:*thr-state* slot)
          (if (= (aref *ct-detached* slot) 1) sched:thread-free sched:thread-zombie))
    (sched:sched-ready-bit-clear slot)
    (cafe-sched-wake-all +cafe-wait-join+ obj))
  nil)

(defun cafe-sched-block-call-until (cpu kind obj deadline)
  "Block the current thread on (KIND, OBJ) with optional timebase DEADLINE (0 = none) and rewind pc/npc by 4."
  (declare (type ppu cpu) (type u8 kind) (type u32 obj) (type u64 deadline))
  (let ((cur sched:*thr-current*)
        (cobj (aref *ct-obj* sched:*thr-current*)))
    (declare (type u32 cur cobj))
    ;; Honour a pending OSCancelThread request at a blocking cancellation point [DECAF]
    (when (and (/= cur 0) (/= cobj 0)
               (= (cafe-hw-read32 (wrap 32 (+ cobj #x5D8))) 2)
               (= (cafe-hw-read32 (wrap 32 (+ cobj #x5D4))) 0))
      (cafe-sched-terminate-slot cur #xFFFFFFFF)
      (setq sched:*sched-switch* 1)
      (return-from cafe-sched-block-call-until nil))
    ;; Rewind pc/npc from blr (+4) back to sc (+0) so waking re-runs the Cafe OS call with intact args
    (let ((sc-pc (wrap 32 (- (wrap 32 (ppu-pc cpu)) 4))))
      (declare (type u32 sc-pc))
      (setf (ppu-pc cpu) sc-pc
            (ppu-npc cpu) sc-pc))
    (ct-sleep-set cur deadline)
    (setf (aref *ct-timed-out* cur) 0)
    (when (/= cobj 0)
      (cafe-hw-write8 (wrap 32 (+ cobj #x324)) 4)) ; OS_THREAD_STATE_WAITING
    (sched:sched-block cur kind (the u64 obj) sched:no-deadline))
  nil)

(defun cafe-sched-block-call (cpu kind obj)
  "Block the current thread on (KIND, OBJ) and rewind pc/npc by 4 to re-execute the thunk sc on wake."
  (declare (type ppu cpu) (type u8 kind) (type u32 obj))
  (cafe-sched-block-call-until cpu kind obj 0)
  nil)

(defun cafe-sched-wake-one (kind obj)
  "Wake the highest-priority waiter blocked on (KIND, OBJ) -> 1 if woken, else 0."
  (declare (type u8 kind) (type u32 obj))
  (let ((slot (sched:sched-waiter kind (the u64 obj) 1)))
    (declare (type u32 slot))
    (if (< slot sched:thread-max)
        (let ((sobj (aref *ct-obj* slot)))
          (declare (type u32 sobj))
          (when (/= sobj 0)
            (cafe-hw-write8 (wrap 32 (+ sobj #x324)) 1)) ; OS_THREAD_STATE_READY
          (ct-sleep-set slot 0)
          (setf (aref *ct-timed-out* slot) 0)
          (sched:sched-wake slot 0)
          1)
        0)))

(defun cafe-sched-wake-all (kind obj)
  "Wake every waiter blocked on (KIND, OBJ)."
  (declare (type u8 kind) (type u32 obj))
  (loop
    (when (= (cafe-sched-wake-one kind obj) 0) (return)))
  nil)

(defun cafe-sched-wait-vsync ()
  "Block the current thread until the next 60 Hz VSync event (caller returns directly on wake)."
  (let ((cur sched:*thr-current*)
        (cobj (aref *ct-obj* sched:*thr-current*)))
    (declare (type u32 cur cobj))
    (when (/= cobj 0)
      (cafe-hw-write8 (wrap 32 (+ cobj #x324)) 4)) ; OS_THREAD_STATE_WAITING
    (sched:sched-block cur +cafe-wait-vsync+ 0 sched:no-deadline))
  nil)

(defun cafe-sched-wake-vsync ()
  "Wake all Cafe OS threads waiting in GX2WaitForVsync."
  (cafe-sched-wake-all +cafe-wait-vsync+ 0)
  nil)

(defun cafe-sched-create (cpu thread entry argc argv stack stack-size prio attr)
  "OSCreateThread on src/core/sched: initialise guest OSThread and reserve a suspended slot [WUT]."
  (declare (type ppu cpu) (type u32 thread entry argc argv stack stack-size prio attr))
  (when (or (= thread 0) (= entry 0) (= stack 0))
    (return-from cafe-sched-create 0))
  (let ((slot (cafe-alloc-thread-slot thread)))
    (declare (type u32 slot))
    (when (>= slot +cafe-thread-max+)
      (return-from cafe-sched-create 0))
    (let* ((aff (logand attr 7))
           (mask (if (/= aff 0) aff 2))
           (core (cond ((/= (logand mask 1) 0) 0)
                       ((/= (logand mask 2) 0) 1)
                       (t 2)))
           (p (sext 32 prio)))
      (declare (type u32 aff mask core) (type (signed-byte 32) p))
      (sched:sched-ready-bit-clear slot)
      (ct-sleep-set slot 0)
      (setf (aref sched:*thr-state* slot) sched:thread-created
            (aref sched:*thr-fresh* slot) 1
            (aref sched:*thr-prio* slot) (if (and (>= p 0) (<= p 31)) p 16)
            (aref sched:*thr-mask* slot) (the u64 mask)
            (aref *ct-obj* slot) thread
            (aref *ct-entry* slot) entry
            (aref *ct-argc* slot) argc
            (aref *ct-argv* slot) argv
            (aref *ct-stack* slot) stack
            (aref *ct-stack-size* slot) stack-size
            (aref *ct-suspend* slot) 1
            (aref *ct-exit* slot) 0
            (aref *ct-pir* slot) core
            (aref *ct-r2* slot) (wrap 32 (aref (ppu-gpr cpu) 2))
            (aref *ct-r13* slot) (wrap 32 (aref (ppu-gpr cpu) 13))
            (aref *ct-cond-count* slot) 0
            (aref *ct-tls-base* slot) 0
            (aref *ct-timed-out* slot) 0
            (aref *ct-detached* slot) (if (/= (logand attr 8) 0) 1 0)
            *cafe-threads-created* (+ *cafe-threads-created* 1))
      ;; Zero and populate guest 0x6A0-byte OSThread struct [WUT]
      (dotimes (j #x1A8)
        (cafe-hw-write32 (wrap 32 (+ thread (* j 4))) 0))
      (cafe-hw-write32 (wrap 32 (+ thread #x320)) +os-thread-tag+)
      (cafe-hw-write8 (wrap 32 (+ thread #x324)) 1)          ; OS_THREAD_STATE_READY (suspended)
      (cafe-hw-write8 (wrap 32 (+ thread #x325)) (ldb (byte 8 0) attr))
      (cafe-hw-write32 (wrap 32 (+ thread #x328)) 1)          ; suspendCounter = 1
      (cafe-hw-write32 (wrap 32 (+ thread #x32C)) (wrap 32 (aref sched:*thr-prio* slot)))
      (cafe-hw-write32 (wrap 32 (+ thread #x330)) (wrap 32 (aref sched:*thr-prio* slot)))
      (cafe-hw-write32 (wrap 32 (+ thread #x334)) 0)          ; exitValue
      (cafe-hw-write32 (wrap 32 (+ thread #x394)) stack)      ; stackStart
      (cafe-hw-write32 (wrap 32 (+ thread #x398)) (wrap 32 (- stack stack-size))) ; stackEnd
      (cafe-hw-write32 (wrap 32 (+ thread #x39C)) entry)      ; entryPoint
      (cafe-hw-write32 (wrap 32 (+ thread #x5BC)) 2)          ; OS_THREAD_TYPE_APP
      1)))

(defun cafe-sched-resume (thread)
  "OSResumeThread: decrement suspendCounter and ready thread when it reaches 0 -> prior count [WUT]."
  (declare (type u32 thread))
  (let ((slot (cafe-find-thread-slot thread)))
    (declare (type u32 slot))
    (when (>= slot +cafe-thread-max+)
      (return-from cafe-sched-resume 0))
    (let ((old (aref *ct-suspend* slot)))
      (declare (type u32 old))
      (when (> old 0)
        (let ((nw (- old 1)))
          (declare (type u32 nw))
          (setf (aref *ct-suspend* slot) nw)
          (cafe-hw-write32 (wrap 32 (+ thread #x328)) nw)
          (when (and (= nw 0) (= (aref sched:*thr-state* slot) sched:thread-created))
            (setf (aref sched:*thr-state* slot) sched:thread-ready)
            (sched:sched-ready-bit-set slot)
            (when (< (aref sched:*thr-prio* slot) (aref sched:*thr-prio* sched:*thr-current*))
              (setq sched:*sched-switch* 1)))))
      old)))

(defun cafe-sched-suspend (thread)
  "OSSuspendThread: increment suspendCounter and pause slot -> prior count [WUT]."
  (declare (type u32 thread))
  (let ((slot (cafe-find-thread-slot thread)))
    (declare (type u32 slot))
    (when (>= slot +cafe-thread-max+)
      (return-from cafe-sched-suspend 0))
    (let ((old (aref *ct-suspend* slot)))
      (declare (type u32 old))
      (setf (aref *ct-suspend* slot) (+ old 1))
      (cafe-hw-write32 (wrap 32 (+ thread #x328)) (+ old 1))
      (when (= (aref sched:*thr-state* slot) sched:thread-ready)
        (setf (aref sched:*thr-state* slot) sched:thread-created)
        (sched:sched-ready-bit-clear slot)
        (when (= slot sched:*thr-current*)
          (setq sched:*sched-switch* 1)))
      old)))

(defun cafe-sched-cancel (thread)
  "OSCancelThread: set OS_THREAD_REQUEST_CANCEL and terminate a waiting cancellable thread [WUT][DECAF]."
  (declare (type u32 thread))
  (when (= thread 0) (return-from cafe-sched-cancel nil))
  (cafe-hw-write32 (wrap 32 (+ thread #x5D8)) 2) ; OS_THREAD_REQUEST_CANCEL
  (let ((slot (cafe-find-thread-slot thread)))
    (declare (type u32 slot))
    (when (and (< slot +cafe-thread-max+)
               (/= slot 0)
               (= (aref sched:*thr-state* slot) sched:thread-waiting)
               (= (cafe-hw-read32 (wrap 32 (+ thread #x5D4))) 0))
      (cafe-sched-terminate-slot slot #xFFFFFFFF)))
  nil)

(defun cafe-sched-exit (code)
  "OSExitThread: exit current thread (slot 0 exits process; worker unlocks mutexes, wakes joiners and switches) [WUT][DECAF]."
  (declare (type u32 code))
  (let ((cur sched:*thr-current*))
    (declare (type u32 cur))
    (if (= cur 0)
        (cafe-hw-exit code)
        (progn
          (cafe-sched-terminate-slot cur code)
          (setq sched:*sched-switch* 1))))
  nil)

(defun cafe-sched-join (cpu thread res-ptr)
  "OSJoinThread: wait until THREAD terminates, write its exit value to RES-PTR -> 1 [WUT]."
  (declare (type ppu cpu) (type u32 thread res-ptr))
  (let ((slot (cafe-find-thread-slot thread)))
    (declare (type u32 slot))
    (cond ((or (>= slot +cafe-thread-max+)
               (= slot sched:*thr-current*)
               (= (aref sched:*thr-state* slot) sched:thread-free))
           0)
          ((= (aref sched:*thr-state* slot) sched:thread-zombie)
           (when (/= res-ptr 0) (cafe-hw-write32 res-ptr (aref *ct-exit* slot)))
           (setf (aref sched:*thr-state* slot) sched:thread-free
                 (aref *ct-obj* slot) 0)
           1)
          (t
           (cafe-sched-block-call cpu +cafe-wait-join+ thread)
           0))))

(defun cafe-sched-run-thread (cpu thread entry argc argv)
  "OSRunThread: assign ENTRY(ARGC, ARGV) to an idle/created thread and ready it [WUT]."
  (declare (type ppu cpu) (type u32 thread entry argc argv))
  (let ((slot (cafe-find-thread-slot thread)))
    (declare (type u32 slot))
    (if (or (>= slot +cafe-thread-max+)
            (and (/= (aref sched:*thr-state* slot) sched:thread-created)
                 (/= (aref sched:*thr-state* slot) sched:thread-zombie)))
        0
        (progn
          (ct-sleep-set slot 0)
          (setf (aref *ct-entry* slot) entry
                (aref *ct-argc* slot) argc
                (aref *ct-argv* slot) argv
                (aref *ct-r2* slot) (wrap 32 (aref (ppu-gpr cpu) 2))
                (aref *ct-r13* slot) (wrap 32 (aref (ppu-gpr cpu) 13))
                (aref *ct-cond-count* slot) 0
                (aref *ct-timed-out* slot) 0
                (aref *ct-suspend* slot) 0
                (aref sched:*thr-fresh* slot) 1
                (aref sched:*thr-state* slot) sched:thread-ready)
          (sched:sched-ready-bit-set slot)
          (cafe-hw-write32 (wrap 32 (+ thread #x328)) 0)
          (cafe-hw-write32 (wrap 32 (+ thread #x39C)) entry)
          (setq sched:*sched-switch* 1)
          1))))
