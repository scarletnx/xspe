;;;; equeue.lisp - libkernel's event queues (kqueue-like): user events, and the display's and the GPU's.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A queue holds registered events, each identified by (ident, filter): a
;;;; user event (filter -11), VideoOut's flip and vblank (-13, ident 6 and
;;;; 7), the GPU's interrupts (-14, ident the Gnm event type: #x40 end of
;;;; pipe). Libraries trigger them with (equeue-trigger ident filter data),
;;;; on every queue that has the event; sceKernelWaitEqueue hands out the
;;;; triggered ones, as struct kevent {u64 ident; s16 filter; u16 flags;
;;;; u32 fflags; u64 data; u64 udata} (32 bytes), and clears them. A
;;;; display event's data counts its triggers in bits 15:12 (at most 15)
;;;; and keeps its argument above (the flip argument << 16); a GPU event's
;;;; data is its event type; a user event's trigger sets its user data.
;;;;
;;;; Blocking: a wait with nothing triggered goes through EQUEUE-BLOCK,
;;;; the one seam with threads: it
;;;; blocks the calling thread (thread.lisp's scheduler) until a trigger
;;;; wakes it (EQUEUE-TRIGGER) or the timeout, then SCE_KERNEL_ERROR_ETIMEDOUT.
;;;;
;;;; Names, NIDs, filters and flags as shadPS4's
;;;; src/core/libraries/kernel/equeue.{h,cpp} declare them [SHADPS4]; the
;;;; structure is FreeBSD's kevent(2).

(in-package :os.orbis)

(defconstant +eq-max+ 64)               ; queues ([FPPS4] ps4_queue.pas)
(defconstant +eq-events+ 32)            ; events per queue
(defconstant +eq-slots+ 2048)           ; +eq-max+ * +eq-events+
(defconstant +eq-handle-base+ #x100)
(defconstant +filter-timer+ #xFFF9)     ; -7  EVFILT_TIMER
(defconstant +filter-user+ #xFFF5)      ; -11 EVFILT_USER
(defconstant +filter-video-out+ #xFFF3) ; -13 EVFILT_DISPLAY
(defconstant +filter-graphics+ #xFFF2)  ; -14 EVFILT_GRAPHICS_CORE
(defconstant +filter-hrtimer+ #xFFF1)   ; -15 EVFILT_HRTIMER
(defconstant +ev-add+ 1)
(defconstant +ev-clear+ #x20)
(defconstant +ev-error+ #x4000)
(defconstant +note-trigger+ #x01000000)
(defconstant +kernel-etimedout+ #x8002003C)
(defconstant +kernel-ebadf+ #x80020009)
(defconstant +kernel-enoent+ #x80020002)
(defconstant +kernel-enomem+ #x8002000C)

(declaim (type (simple-array u8 (64)) *eq-used*)
         (type (simple-array u8 (2048)) *ev-used* *ev-triggered*)
         (type (simple-array u64 (2048)) *ev-ident* *ev-data* *ev-udata* *ev-period* *ev-deadline*)
         (type (simple-array u32 (2048)) *ev-filter* *ev-flags* *ev-fflags*))
(defparameter *eq-used* (make-array 64 :element-type 'u8 :initial-element 0))
(defparameter *ev-used* (make-array 2048 :element-type 'u8 :initial-element 0))
(defparameter *ev-triggered* (make-array 2048 :element-type 'u8 :initial-element 0))
(defparameter *ev-ident* (make-array 2048 :element-type 'u64 :initial-element 0))
(defparameter *ev-data* (make-array 2048 :element-type 'u64 :initial-element 0))
(defparameter *ev-udata* (make-array 2048 :element-type 'u64 :initial-element 0))
(defparameter *ev-period* (make-array 2048 :element-type 'u64 :initial-element 0))
(defparameter *ev-deadline* (make-array 2048 :element-type 'u64 :initial-element 0))
(defparameter *ev-filter* (make-array 2048 :element-type 'u32 :initial-element 0))
(defparameter *ev-flags* (make-array 2048 :element-type 'u32 :initial-element 0))
(defparameter *ev-fflags* (make-array 2048 :element-type 'u32 :initial-element 0))

(defun eq-index (handle)
  "the queue of HANDLE -> its index, or +eq-max+ when there is none"
  (declare (type u64 handle))
  (let ((i (- handle +eq-handle-base+)))
    (if (and (>= handle +eq-handle-base+) (< i +eq-max+) (= (aref *eq-used* i) 1)) i +eq-max+)))

(defun eq-find (q ident filter)
  "the slot of event (IDENT, FILTER) in queue Q -> its index, or +eq-slots+"
  (declare (type u64 q ident filter))
  (dotimes (k +eq-events+ +eq-slots+)
    (let ((s (+ (* q +eq-events+) k)))
      (when (and (= (aref *ev-used* s) 1) (= (aref *ev-ident* s) ident) (= (aref *ev-filter* s) filter))
        (return s)))))

(defun equeue-add (handle ident filter flags udata)
  "register event (IDENT, FILTER) in the queue HANDLE (again: its flags and user data replaced) -> 0 or an error"
  (declare (type u64 handle ident filter flags udata))
  (let ((q (eq-index handle)))
    (when (= q +eq-max+) (return-from equeue-add +kernel-ebadf+))
    (let ((s (eq-find q ident filter)))
      (when (= s +eq-slots+)
        (dotimes (k +eq-events+)
          (let ((t2 (+ (* q +eq-events+) k)))
            (when (= (aref *ev-used* t2) 0)
              (setf (aref *ev-used* t2) 1 (aref *ev-triggered* t2) 0 (aref *ev-data* t2) 0 (aref *ev-fflags* t2) 0
                    (aref *ev-period* t2) 0 (aref *ev-deadline* t2) 0)
              (setq s t2)
              (return)))))
      (when (= s +eq-slots+) (return-from equeue-add +kernel-enomem+))
      (setf (aref *ev-ident* s) ident (aref *ev-filter* s) (wrap 32 filter) (aref *ev-flags* s) (wrap 32 flags)
            (aref *ev-udata* s) udata (aref *ev-period* s) 0 (aref *ev-deadline* s) 0)
      0)))

(defun equeue-add-timer (handle ident filter period-insns udata)
  "register periodic timer event (IDENT, FILTER) with PERIOD-INSNS guest instructions -> 0 or an error ([FPPS4])"
  (declare (type u64 handle ident filter period-insns udata))
  (let ((r (equeue-add handle ident filter (logior +ev-add+ +ev-clear+) udata)))
    (declare (type u64 r))
    (when (= r 0)
      (let* ((q (eq-index handle)) (s (eq-find q ident filter)) (p (max 1 period-insns)))
        (declare (type u64 q s p))
        (when (< s +eq-slots+)
          (setf (aref *ev-period* s) p (aref *ev-deadline* s) (wrap 64 (+ *cpu-insns* p))
                (aref *ev-data* s) 0 (aref *ev-triggered* s) 0))))
    r))

(defun equeue-delete (handle ident filter)
  (declare (type u64 handle ident filter))
  (let ((q (eq-index handle)))
    (if (= q +eq-max+)
        +kernel-ebadf+
        (let ((s (eq-find q ident filter)))
          (if (= s +eq-slots+)
              +kernel-enoent+
              (progn (setf (aref *ev-used* s) 0 (aref *ev-triggered* s) 0 (aref *ev-period* s) 0 (aref *ev-deadline* s) 0)
                     0))))))

(defun equeue-check-timers (q)
  "fire any periodic timer / hrtimer events in queue Q whose deadline has passed on the guest clock"
  (declare (type u64 q))
  (dotimes (k +eq-events+)
    (let ((s (+ (* q +eq-events+) k)))
      (when (and (= (aref *ev-used* s) 1) (/= (aref *ev-period* s) 0)
                 (<= (aref *ev-deadline* s) *cpu-insns*))
        (let* ((p (aref *ev-period* s)) (fires (+ 1 (floor (- *cpu-insns* (aref *ev-deadline* s)) p))))
          (declare (type u64 p fires))
          (setf (aref *ev-deadline* s) (wrap 64 (+ (aref *ev-deadline* s) (* fires p)))
                (aref *ev-data* s) (+ (aref *ev-data* s) fires)
                (aref *ev-triggered* s) 1)))))
  nil)

(defun equeue-next-timer-usec (q)
  "microseconds until the earliest active timer deadline in queue Q, or 0 when none"
  (declare (type u64 q))
  (let ((best 0))
    (declare (type u64 best))
    (dotimes (k +eq-events+)
      (let ((s (+ (* q +eq-events+) k)))
        (when (and (= (aref *ev-used* s) 1) (/= (aref *ev-period* s) 0) (> (aref *ev-deadline* s) *cpu-insns*))
          (let ((dl (aref *ev-deadline* s)))
            (when (or (= best 0) (< dl best)) (setq best dl))))))
    (if (= best 0) 0 (max 1 (floor (+ (- best *cpu-insns*) 1599) 1600)))))

(defun equeue-trigger (ident filter data)
  "trigger event (IDENT, FILTER) in every queue that has it -> the number of queues; DATA as the event's data
   (user events), or its argument with a trigger count (display and GPU events)"
  (declare (type u64 ident filter data))
  (let ((n 0))
    (declare (type u32 n))
    (dotimes (s +eq-slots+)
      (when (and (= (aref *ev-used* s) 1) (= (aref *ev-ident* s) ident) (= (aref *ev-filter* s) filter))
        (if (/= filter +filter-video-out+)
            (if (= filter +filter-user+)
                (setf (aref *ev-udata* s) data (aref *ev-fflags* s) +note-trigger+)
                (setf (aref *ev-data* s) data))
            (let ((count (if (= (aref *ev-triggered* s) 1) (min 15 (+ 1 (ldb (byte 4 12) (aref *ev-data* s)))) 1)))
              (setf (aref *ev-data* s) (logior (logand data (lognot #xF000)) (ash count 12)))))
        (setf (aref *ev-triggered* s) 1)
        ;; a thread waiting on the slot's queue runs again (its wait is made again: thread.lisp)
        (thread-wake +wait-equeue+ (+ +eq-handle-base+ (floor s +eq-events+)))
        (setq n (+ n 1))))
    n))

(defun equeue-block (handle timeout)
  "wait on queue HANDLE until an event triggers, a queue timer expires, or TIMEOUT (a guest pointer to
   microseconds, 0: forever) -> 0 when the thread blocked (the call is made again when woken, RIP at the
   thunk), else ETIMEDOUT"
  (declare (type u64 handle timeout))
  (let* ((q (eq-index handle))
         (t-us (if (< q +eq-max+) (equeue-next-timer-usec q) 0))
         (req (if (= timeout 0) 0 (mem-read 32 timeout :le))))
    (declare (type u64 q t-us req))
    (cond ((and (/= timeout 0) (= (thread-timed-out-p) 1))
           (setf (aref *thr-timed-out* *cur-thread*) 0)
           +kernel-etimedout+)
          ((and (/= timeout 0) (= req 0))
           +kernel-etimedout+)
          (t
           ;; if infinite wait woke from a timer deadline with nothing collected, clear timed-out and re-wait
           (when (= (thread-timed-out-p) 1) (setf (aref *thr-timed-out* *cur-thread*) 0))
           (let ((wait-us (cond ((and (/= t-us 0) (or (= req 0) (< t-us req))) t-us) (t req))))
             (declare (type u64 wait-us))
             (if (= (thread-block +wait-equeue+ handle wait-us) 1) 0 +kernel-etimedout+))))))

(defun equeue-collect (q ev num)
  "copy up to NUM triggered events of queue Q to EV, clearing them -> how many"
  (declare (type u64 q ev num))
  (let ((n 0))
    (declare (type u64 n))
    (dotimes (k +eq-events+)
      (let ((s (+ (* q +eq-events+) k)))
        (when (and (< n num) (= (aref *ev-used* s) 1) (= (aref *ev-triggered* s) 1))
          (let ((at (+ ev (* 32 n))))
            (mem-write 64 at (aref *ev-ident* s) :le)
            (mem-write 16 (+ at 8) (aref *ev-filter* s) :le)
            (mem-write 16 (+ at 10) (aref *ev-flags* s) :le)
            (mem-write 32 (+ at 12) (aref *ev-fflags* s) :le)
            (mem-write 64 (+ at 16) (aref *ev-data* s) :le)
            (mem-write 64 (+ at 24) (aref *ev-udata* s) :le))
          (setf (aref *ev-triggered* s) 0)
          (when (/= (logand (aref *ev-flags* s) +ev-clear+) 0) (setf (aref *ev-fflags* s) 0))
          (when (or (= (aref *ev-filter* s) +filter-video-out+)
                    (= (aref *ev-filter* s) +filter-timer+)
                    (= (aref *ev-filter* s) +filter-hrtimer+))
            (setf (aref *ev-data* s) 0))
          (setq n (+ n 1)))))
    n))

;; (*eq name)
(defhle "libkernel" "sceKernelCreateEqueue" :ret :i32 :args ((out :addr) (name :addr))
  (if (= out 0)
      #x80020016
      (let ((q +eq-max+))
        (dotimes (i +eq-max+)
          (when (= (aref *eq-used* i) 0) (setq q i) (return)))
        (if (= q +eq-max+)
            +kernel-enomem+
            (progn
              (setf (aref *eq-used* q) 1)
              (dotimes (k +eq-events+)
                (let ((s (+ (* q +eq-events+) k)))
                  (setf (aref *ev-used* s) 0 (aref *ev-triggered* s) 0 (aref *ev-period* s) 0 (aref *ev-deadline* s) 0)))
              (mem-write 64 out (+ +eq-handle-base+ q) :le)
              0)))))

(defhle "libkernel" "sceKernelDeleteEqueue" :ret :i32 :args ((eq :i64))
  (let ((q (eq-index eq)))
    (if (= q +eq-max+)
        +kernel-ebadf+
        (progn
          (setf (aref *eq-used* q) 0)
          (dotimes (k +eq-events+) (setf (aref *ev-used* (+ (* q +eq-events+) k)) 0))
          (thread-wake +wait-equeue+ eq)
          0))))

;; (eq *ev num *out *timo)
(defhle "libkernel" "sceKernelWaitEqueue" :ret :i32 :args ((eq :i64) (ev :addr) (num :i32) (out :addr) (timo :addr))
  (let ((q (eq-index eq)) (nmax (sext 32 (wrap 32 num))))
    (declare (type (signed-byte 64) nmax))
    (cond ((= q +eq-max+) +kernel-ebadf+)
          ((or (= ev 0) (<= nmax 0)) #x80020016)
          (t (equeue-check-timers q)
             (let ((n (equeue-collect q ev (wrap 32 nmax))) (r 0))
               (declare (type u64 n r))
               ;; blocked (r 0): the call is made again when the thread is woken, and collects then (collecting
               ;; here too would take the events from that call: a trigger while switching, the scheduler's timer)
               (when (= n 0)
                 (setq r (equeue-block eq timo)))
               (unless (= out 0) (mem-write 32 out n :le))
               (if (> n 0) 0 r))))))

(defhle "libkernel" "sceKernelAddUserEvent" :ret :i32 :args ((eq :i64) (id :i32)) (equeue-add eq id +filter-user+ +ev-add+ 0))
(defhle "libkernel" "sceKernelAddUserEventEdge" :ret :i32 :args ((eq :i64) (id :i32)) (equeue-add eq id +filter-user+ (logior +ev-add+ +ev-clear+) 0))
(defhle "libkernel" "sceKernelTriggerUserEvent" :ret :i32 :args ((eq :i64) (id :i32) (udata :addr))
  (let ((q (eq-index eq)))
    (if (= q +eq-max+)
        +kernel-ebadf+
        (let ((s (eq-find q id +filter-user+)))
          (if (= s +eq-slots+)
              +kernel-enoent+
              (progn (setf (aref *ev-udata* s) udata (aref *ev-fflags* s) +note-trigger+ (aref *ev-triggered* s) 1)
                     (thread-wake +wait-equeue+ eq)
                     0))))))
(defhle "libkernel" "sceKernelDeleteUserEvent" :ret :i32 :args ((eq :i64) (id :i32)) (equeue-delete eq id +filter-user+))

(defhle "libkernel" "sceKernelGetEventUserData" :ret :addr :args ((ev :addr)) (if (= ev 0) 0 (mem-read 64 (+ ev 24) :le)))
(defhle "libkernel" "sceKernelGetEventId" :ret :u64 :args ((ev :addr)) (if (= ev 0) 0 (mem-read 64 ev :le)))
(defhle "libkernel" "sceKernelGetEventFilter" :ret :i32 :args ((ev :addr)) (if (= ev 0) 0 (sext 16 (mem-read 16 (+ ev 8) :le))))
(defhle "libkernel" "sceKernelGetEventData" :ret :i64 :args ((ev :addr)) (if (= ev 0) 0 (mem-read 64 (+ ev 16) :le)))
(defhle "libkernel" "sceKernelGetEventFflags" :ret :i64 :args ((ev :addr)) (if (= ev 0) 0 (mem-read 32 (+ ev 12) :le)))
(defhle "libkernel" "sceKernelGetEventError" :ret :i32 :args ((ev :addr))
  (if (and (/= ev 0) (/= (logand (mem-read 16 (+ ev 10) :le) +ev-error+) 0))
      (wrap 32 (mem-read 64 (+ ev 16) :le))
      0))
(defhle "libkernel" "sceKernelGetKqueueFromEqueue" :ret :i32 :args ((eq :i64))
  (let ((q (eq-index eq))) (if (= q +eq-max+) +kernel-ebadf+ q)))
