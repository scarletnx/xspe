;;;; gcmstream.lisp - Default-off RSX-WORK inline check (#5288) and threaded vblank->flip visibility ordering (#5169).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.ps3.lv2)

(defparameter *test-self* thread-max)
(defparameter *test-vb-ev-held* 99)
(defparameter *test-rs-ev-held* 99)
(defparameter *test-rs-ev-addr* 0)
(defparameter *test-rs-ev-count* 0)

(defparameter *test-label-before-sync* 0)

(setq lib:*fmt-verbose* 0)                ; the log names a move of the RSX's unit with the time it measured

(defun check-report-stops (mode)
  ;; Unit 16 and the inline host path run the same pushbuffer. The presenter below
  ;; supplies a captured count so the guest can poll without a report API call.
  (let ((r *gcm-rsx*) (a (+ *gcm-labels* #x1480)) (label (+ *gcm-labels* #x40)))
    (dolist (stop '(:idle :spin :blocked :texture))
      (mem-write 64 a 0)
      (mem-write 64 (+ a 8) #xAAAAAAAAAAAAAAAA)
      (mem-write 32 label 0)
      (setq *test-rs-ev-held* 99 *test-label-before-sync* 99 *test-rs-ev-count* 0)
      (let ((at #x4000))
        (setq at (rsx-emit-method1 r at #x01A8 #x66626660))
        (when (eq stop :texture)
          (setq at (rsx-emit-method1 r at #x01A4 #x66606660)
                at (rsx-emit-method1 r at #x1D6C #x40)))
        (when (eq stop :blocked)
          (setq at (rsx-emit-method1 r at #x0060 #x66606660)
                at (rsx-emit-method1 r at #x0064 #x40)))
        (setq at (rsx-emit-method1 r at #x1800 #x01000080))
        (case stop
          (:spin (setq at (rsx-emit-jump r at at)))
          (:blocked (setq at (rsx-emit-method1 r at #x0068 1)))
          (:texture (setq at (rsx-emit-method1 r at #x1D74 7))))
        (mem-write 32 (+ *gcm-control* 4) #x4000)
        (mem-write 32 *gcm-control* at)
        (gcm-service)
        (check (format nil "~A direct report at ~A" mode stop)
               (list (rsx-status r) *test-rs-ev-held* *test-rs-ev-count* *test-label-before-sync*
                     (mem-read 32 label) (> (mem-read 64 a) 0) (mem-read 32 (+ a 8))
                     (mem-read 32 (+ a 12)) (host-sched-held))
               (list (case stop (:spin +rsx-spin+) (:blocked +rsx-blocked+) (t +rsx-idle+))
                     0 1 0 (if (eq stop :texture) 7 0) t 37 0 1))))))

(let ((orig-start (symbol-function 'sched::host-sched-start))
      (orig-wait (symbol-function 'sched:host-sched-wait))
      (orig-self (symbol-function 'sched:host-sched-self))
      (orig-ev (symbol-function 'isa.rsx:rsx-event)))
  (declare (ignorable orig-start orig-wait orig-self orig-ev))
  (setf (symbol-function 'sched:host-sched-self) (lambda () *test-self*))
  (setf (symbol-function 'sched::host-sched-start) (lambda (who) (declare (ignore who)) 0))
  (setf (symbol-function 'sched:host-sched-wait)
        (lambda (who usec)
          (declare (ignore who usec))
          (if (os-unit-ready-p 16)
              (progn
                (os-unit-begin 16)
                (sched-lock-leave)
                (let ((*test-self* (unit-who (aref *unit-worker* 16))))
                  (let ((n (os-unit-run 16 0)))
                    (sched-lock-enter +sched-lc-unit-sync+)
                    (os-unit-end 16 n))))
              (error "gcmstream: host-sched-wait with unit 16 idle"))))
  (setf (symbol-function 'isa.rsx:rsx-event)
        (lambda (rsx kind)
          (when (= kind +rsx-event-vblank+)
            (setq *test-vb-ev-held* (host-sched-held)))
          (when (= kind +rsx-event-zpass-report+)
            (rsx-zpass-enqueue rsx 37))
          (when (= kind +rsx-event-report-sync+)
            (when (> *rsx-zpass-n* 0)
              (setq *test-label-before-sync* (mem-read 32 (+ *gcm-labels* #x40)))
              (rsx-zpass-publish))
            (setq *test-rs-ev-held* (host-sched-held)
                  *test-rs-ev-addr* *rsx-report-addr*
                  *test-rs-ev-count* (+ *test-rs-ev-count* 1)))
          (funcall orig-ev rsx kind)))

  (flet ((pump-rsx-unit-16 ()
           (loop while (os-unit-ready-p 16) do
             (os-unit-begin 16)
             (sched-lock-leave)
             (let ((*test-self* (unit-who (aref *unit-worker* 16))))
               (let ((n (os-unit-run 16 0)))
                 (sched-lock-enter +sched-lc-unit-sync+)
                 (os-unit-end 16 n)))))
         (setup-4core-host (det)
           (hle-reset)
           (sched-host-set 1)
           (sched-conc-set-deterministic det)
           (setf (ccrt-nclusters *sched-conc-table*) 1
                 (ccrt-total-cores *sched-conc-table*) 4)
           (sched-conc-set-cluster 0 0 4 4000 15 0))
         (setup-gcm-with-eq (cpu gcm m io mask)
           (setq *sched-stop* sched-stop-running)
           (call cpu gcm (compute-nid "_cellGcmInitBody") (+ m #x700) #x10000 #x100000 io)
           (let ((ring (hle-alloc (* 32 (guest-sizeof sys-event)) 16)))
             (obj-create obj-equeue sys_sync_priority (+ lv2-rsx-driver-info #x12D0)
               (setf (aref *obj-attr* slot) sys_ppu_queue
                     (eq-size slot) 32 (eq-ring slot) ring)
               (setq *rsx-ctx-eq-slot* slot))
             (mem-write 32 (+ lv2-rsx-driver-info #x12C0) mask)
             (call cpu gcm (compute-nid "cellGcmSetDisplayBuffer") 0 0 256 64 32)
             (call cpu gcm (compute-nid "cellGcmSetDisplayBuffer") 1 #x8000 256 64 32)
             (call cpu gcm (compute-nid "cellGcmResetFlipStatus"))
             ring)))

    ;; 1. Deterministic mode on 4-core host stays inline (zero worker threads)
    (setup-4core-host 1)
    (gcm-unit-prepare)
    (check "det rsx-work-thread is 0" *rsx-work-thread* 0)
    (check "det unit-host is 0" (aref *unit-host* (aref *unit-worker* 16)) 0)

    (let ((cpu (make-cpu))
          (gcm (hle-module "cellGcmSys"))
          (m #x00200000)
          (io #x30100000))
      (sched-lock-enter +sched-lc-unit-sync+)
      (call cpu gcm (compute-nid "_cellGcmInitBody") (+ m #x700) #x10000 #x100000 io)
      (call cpu gcm (compute-nid "cellGcmSetDisplayBuffer") 0 0 256 64 32)
      (call cpu gcm (compute-nid "cellGcmSetDisplayBuffer") 1 #x8000 256 64 32)
      (call cpu gcm (compute-nid "cellGcmResetFlipStatus"))
      (call cpu gcm (compute-nid "cellGcmSetFlip") (mem-read 32 (+ m #x700)) 1)
      (gcm-vblank 16683)
      (check "det inline mode does not spawn worker"
             (list *rsx-work-thread* (aref *unit-host* (aref *unit-worker* 16)) *gcm-flip-status* *gcm-shown-buffer*
                   (mem-read 32 (+ *gcm-labels* #x10)) (rsx-flips *gcm-rsx*))
             (list 0 0 cell_gcm_display_flip_status_done 1 0 1))
      (sched-lock-leave))

    ;; 2. Default-ON 4-core non-deterministic host (#5381): vblank -> flip visibility ordering in threaded gcm-vblank
    (setup-4core-host 0)
    (gcm-unit-prepare)
    (check "default-on rsx-work-thread is 1" *rsx-work-thread* 1)

    (let ((cpu (make-cpu))
          (gcm (hle-module "cellGcmSys"))
          (m #x00200000)
          (io #x30100000)
          (buf-id-ptr (+ #x00200000 #x150)))
      (sched-lock-enter +sched-lc-unit-sync+)
      (setup-gcm-with-eq cpu gcm m io #x12)
      (check "lv2 rsx eq slot created" (< *rsx-ctx-eq-slot* obj-max) t)
      ;; Install flip and vblank handlers so we can also assert flip handler precedes vblank handler
      (setq *gcm-flip-handler* #x10000 *gcm-vblank-handler* #x20000
            *gcm-flip-handlers* 0 *gcm-vblank-handlers* 0)
      ;; Queue VSYNC flip to buffer 1 and run unit 16 until flip waits for vblank
      (call cpu gcm (compute-nid "cellGcmSetFlip") (mem-read 32 (+ m #x700)) 1)
      (pump-rsx-unit-16)
      (check "vsync flip waiting before vblank"
             (list *gcm-flip-wait* *gcm-flip-status* *gcm-shown-buffer* (mem-read 32 (+ *gcm-labels* #x10)))
             (list 1 cell_gcm_display_flip_status_waiting 0 #xFFFFFFFF))

      (let ((vb0 *gcm-vblank-count*)
            (drv-vb0 (mem-read 64 (+ lv2-rsx-driver-info #x10B8 #x30)))
            (eq0 (eq-count *rsx-ctx-eq-slot*)))
        (setq *test-vb-ev-held* 99)
        ;; Fire gcm-vblank under sched_lock; worker has NOT executed +rsx-op-vblank+ yet
        (gcm-vblank 16683)
        (call cpu gcm (compute-nid "cellGcmGetCurrentDisplayBufferId") buf-id-ptr)
        (call cpu gcm (compute-nid "cellGcmGetFlipStatus"))
        (check "before +rsx-op-vblank+ executes: no vblank visible ahead of flip"
               (list *rsx-work-q-count*
                     *gcm-vblank-count*
                     (mem-read 64 (+ lv2-rsx-driver-info #x10B8 #x30))
                     (eq-count *rsx-ctx-eq-slot*)
                     (r3 cpu)
                     (mem-read 8 buf-id-ptr)
                     (mem-read 32 (+ *gcm-labels* #x10))
                     (gcm-next-handler))
               (list 1 vb0 drv-vb0 eq0 cell_gcm_display_flip_status_waiting 0 #xFFFFFFFF 0))

        ;; Execute +rsx-op-vblank+ on unit 16 outside sched_lock
        (pump-rsx-unit-16)
        (call cpu gcm (compute-nid "cellGcmGetCurrentDisplayBufferId") buf-id-ptr)
        (call cpu gcm (compute-nid "cellGcmGetFlipStatus"))
        (check "after +rsx-op-vblank+ commits: vblank and flip visible atomically in order"
               (list *test-vb-ev-held*
                     *gcm-vblank-count*
                     (mem-read 64 (+ lv2-rsx-driver-info #x10B8 #x30))
                     (r3 cpu)
                     (mem-read 8 buf-id-ptr)
                     (mem-read 32 (+ *gcm-labels* #x10))
                     (mem-read 32 (+ lv2-rsx-driver-info #x10B8 #x40 16))
                     (eq-count *rsx-ctx-eq-slot*)
                     (< *plat-handler* ppu-thread-max)
                     (aref *thr-entry* *plat-handler*)
                     (gcm-next-handler))
               (list 0 (+ vb0 1) (+ drv-vb0 1) cell_gcm_display_flip_status_done 1 0 1 (+ eq0 2)
                     t #x10000 #x20000)))
      (sched-lock-leave))

    ;; 3. Follow-up cellGcmSetWaitFlip + second VSYNC flip in +rsx-op-vblank+ preserves label 1 and flip order
    (setup-4core-host 0)
    (gcm-unit-prepare)
    (let ((cpu (make-cpu))
          (gcm (hle-module "cellGcmSys"))
          (m #x00200000)
          (io #x30100000))
      (sched-lock-enter +sched-lc-unit-sync+)
      (let ((ring (setup-gcm-with-eq cpu gcm m io #x12)))
        ;; Flip #1 (VSYNC -> buffer 1) waits at vblank
        (call cpu gcm (compute-nid "cellGcmSetFlip") (mem-read 32 (+ m #x700)) 1)
        (pump-rsx-unit-16)
        ;; Queue WaitFlip + Flip #2 (VSYNC -> buffer 0) in follow-up FIFO, stopped on label 1 = #xFFFFFFFF
        (call cpu gcm (compute-nid "cellGcmSetWaitFlip") (mem-read 32 (+ m #x700)))
        (call cpu gcm (compute-nid "cellGcmSetFlip") (mem-read 32 (+ m #x700)) 0)
        (pump-rsx-unit-16)
        (check "follow-up fifo stopped at WaitFlip before vblank"
               (list (rsx-flips *gcm-rsx*) (mem-read 32 (+ *gcm-labels* #x10)))
               (list 1 #xFFFFFFFF))
        ;; Vblank #1 completes Flip #1, commits buffer 1 before follow-up FIFO runs WaitFlip + Flip #2
        (let ((eq0 (eq-count *rsx-ctx-eq-slot*)))
          (gcm-vblank 16683)
          (pump-rsx-unit-16)
          (check "follow-up WaitFlip + second VSYNC flip preserves label 1 and flip order"
                 (list (mem-read 32 (+ *gcm-labels* #x10))
                       *gcm-flip-wait*
                       *gcm-flip-status*
                       *gcm-shown-buffer*
                       (rsx-flips *gcm-rsx*)
                       (mem-read 32 (+ lv2-rsx-driver-info #x10B8 #x40 16))
                       (eq-count *rsx-ctx-eq-slot*)
                       (guest-ref sys-event data2 (+ ring (* eq0 (guest-sizeof sys-event))))
                       (guest-ref sys-event data2 (+ ring (* (+ eq0 1) (guest-sizeof sys-event)))))
                 (list #xFFFFFFFF 1 cell_gcm_display_flip_status_done 1 2 1 (+ eq0 2)
                       rsx-event-vblank (ash rsx-event-flip-base 1)))
          ;; Vblank #2 completes Flip #2 (buffer 0)
          (call cpu gcm (compute-nid "cellGcmResetFlipStatus"))
          (gcm-vblank 33366)
          (pump-rsx-unit-16)
          (check "second vblank completes follow-up VSYNC flip"
                 (list (mem-read 32 (+ *gcm-labels* #x10))
                       *gcm-flip-wait*
                       *gcm-flip-status*
                       *gcm-shown-buffer*
                       (mem-read 32 (+ lv2-rsx-driver-info #x10B8 #x40 16))
                       (eq-count *rsx-ctx-eq-slot*))
                 (list 0 0 cell_gcm_display_flip_status_done 0 0 (+ eq0 4)))))
      (sched-lock-leave))

    ;; 3b. CORE:CONCPLAN moves the RSX's unit between its thread and inline at a run's start, by the work it measured.
    ;; A handler call that waits then for the running one to end stays owed: a game's flip handler releases the label
    ;; that its next frame's commands wait for, so a call that is lost stands the game still for good
    (dolist (to-inline '(t nil))
      (setup-4core-host 0)
      (setq *rsx-work-work-ns* (if to-inline 1000000 500))
      (gcm-unit-prepare)
      (check "3b the unit's place before" *rsx-work-thread* (if to-inline 1 0))
      (let ((cpu (make-cpu))
            (gcm (hle-module "cellGcmSys"))
            (m #x00200000)
            (io #x30100000))
        (sched-lock-enter +sched-lc-unit-sync+)
        (setq *sched-stop* sched-stop-running)
        (call cpu gcm (compute-nid "_cellGcmInitBody") (+ m #x700) #x10000 #x100000 io)
        (call cpu gcm (compute-nid "cellGcmSetDisplayBuffer") 0 0 256 64 32)
        (call cpu gcm (compute-nid "cellGcmSetDisplayBuffer") 1 #x8000 256 64 32)
        (call cpu gcm (compute-nid "cellGcmSetFlipMode") cell_gcm_display_hsync)
        (setq *gcm-queue-handler* #x30000 *gcm-flip-handler* #x10000 *gcm-user-handler* #x40000
              *plat-handler* 0)                       ; another handler call runs
        (call cpu gcm (compute-nid "cellGcmSetPrepareFlip") (mem-read 32 (+ m #x700)) 1)
        (call cpu gcm (compute-nid "cellGcmSetUserCommand") (mem-read 32 (+ m #x700)) #x1234)
        (call cpu gcm (compute-nid "cellGcmSetFlip") (mem-read 32 (+ m #x700)) 1)
        (when to-inline (pump-rsx-unit-16))
        (setq *rsx-work-work-ns* (if to-inline 500 1000000))
        (sched-lock-leave)
        (gcm-unit-prepare)
        (sched-lock-enter +sched-lc-unit-sync+)
        (setq *plat-handler* ppu-thread-max)          ; it ends
        (check (if to-inline "3b calls owed by the thread are made once the unit is inline"
                   "3b calls owed inline are made once the unit has its thread")
               (list *rsx-work-thread*
                     (gcm-next-handler) *gcm-handler-arg*
                     (gcm-next-handler)
                     (gcm-next-handler) *gcm-handler-arg*
                     (gcm-next-handler))
               (list (if to-inline 0 1) #x30000 1 #x10000 #x40000 #x1234 0))
        (setq *rsx-work-work-ns* 0)
        (sched-lock-leave)))

    ;; 3c. An item that only looked is no sample of the RSX's work: no report was asked for, or the FIFO still waits at an
    ;; acquire. An item that ran commands is one
    (dolist (threaded '(t nil))
      (setup-4core-host (if threaded 0 1))
      (setq *rsx-work-work-ns* 0)
      (gcm-unit-prepare)
      (let ((cpu (make-cpu))
            (gcm (hle-module "cellGcmSys"))
            (m #x00200000)
            (io #x30100000)
            (at #x4000))
        (sched-lock-enter +sched-lc-unit-sync+)
        (setq *sched-stop* sched-stop-running)
        (call cpu gcm (compute-nid "_cellGcmInitBody") (+ m #x700) #x10000 #x100000 io)
        (when threaded (pump-rsx-unit-16))
        (setq *rsx-work-work-samples* 0)              ; the first eight are all taken
        (flet ((item (op arg)
                 (let ((n *rsx-work-work-samples*))
                   (rsx-work-push-locked op arg)
                   (when threaded (pump-rsx-unit-16))
                   (- *rsx-work-work-samples* n))))
          (mem-write 32 (+ *gcm-labels* #x40) 0)
          (setq at (rsx-emit-method1 *gcm-rsx* at #x0060 #x66606660)
                at (rsx-emit-method1 *gcm-rsx* at #x0064 #x40)
                at (rsx-emit-method1 *gcm-rsx* at #x0068 1))
          (mem-write 32 (+ *gcm-control* 4) #x4000)
          (mem-write 32 *gcm-control* at)
          (check (if threaded "3c the thread's looks are no samples" "3c inline looks are no samples")
                 (list *rsx-work-thread*
                       (item +rsx-op-report-sync+ 0)
                       (item +rsx-op-run+ gcm-service-budget)          ; two commands, then the acquire
                       (rsx-status *gcm-rsx*)
                       (item +rsx-op-run+ gcm-service-budget)
                       (item +rsx-op-run+ gcm-service-budget)
                       (progn (mem-write 32 (+ *gcm-labels* #x40) 1)
                              (item +rsx-op-run+ gcm-service-budget))
                       (rsx-status *gcm-rsx*))
                 (list (if threaded 1 0) 0 1 +rsx-blocked+ 0 0 1 +rsx-idle+)))
        (setq *rsx-work-work-ns* 0 *rsx-work-work-samples* 0)
        (sched-lock-leave)))

    ;; A flush is a PUT store. The first sleep hands it to the worker
    ;; before another platform tick. Further polls coalesce at the tail.
    (setup-4core-host 0)
    (gcm-unit-prepare)
    (let ((cpu (make-cpu)) (*thr-current* 0))
      (sched-lock-enter +sched-lc-unit-sync+)
      (setq *sched-stop* sched-stop-running)
      (call cpu (hle-module "cellGcmSys") (compute-nid "_cellGcmInitBody") #x200700 #x10000 #x100000 #x30100000)
      (pump-rsx-unit-16)
      (let* ((start #x4000)
             (end (rsx-emit-method1 *gcm-rsx* start #x50 17)))
        (mem-write 32 (+ *gcm-control* 4) start)
        (mem-write 32 *gcm-control* end)
        (sc cpu 141 0)
        (sc cpu 141 30)
        (check "pending PUT queued once before the sleeper yields"
               (list *rsx-work-q-count* (mem-read 32 (+ *gcm-control* 4)))
               (list 1 start))
        (pump-rsx-unit-16)
        (check "worker publishes reference without a platform tick"
               (list *rsx-work-q-count* (mem-read 32 (+ *gcm-control* 8)))
               (list 0 17)))
      (sched-lock-leave))

    ;; 4. Failed lazy host-sched-start fallback (-1) delivers RSX flip/queue/user handlers and LV2 events
    (setf (symbol-function 'sched::host-sched-start) (lambda (who) (declare (ignore who)) -1))
    ;; With no worker yet, a sleeper must leave the first kick to the
    ;; platform. If that start fails, only the platform drains inline.
    (let ((cpu (make-cpu)) (*thr-current* 0))
      (sched-lock-enter +sched-lc-unit-sync+)
      (setf (aref *unit-host* (aref *unit-worker* 16)) 0)
      (let* ((start (mem-read 32 *gcm-control*))
             (end (rsx-emit-method1 *gcm-rsx* start #x50 23)))
        (mem-write 32 *gcm-control* end)
        (sc cpu 141 0)
        (check "sleep leaves lazy worker startup to the platform"
               (list *rsx-work-thread* *rsx-work-q-count* (mem-read 32 (+ *gcm-control* 8)))
               '(1 0 17))
        (gcm-service-kick)
        (check "platform publishes reference after worker start fails"
               (list *rsx-work-thread* *rsx-work-q-count* (mem-read 32 (+ *gcm-control* 8)))
               '(0 0 23)))
      (sched-lock-leave))
    ;; 4a. Without LV2 event queue: queue, flip, and user handlers all delivered via *gcm-rsx*
    (setup-4core-host 0)
    (gcm-unit-prepare)
    (setf (aref *unit-host* (aref *unit-worker* 16)) 0)
    (check "failed-start test armed rsx-work-thread = 1" *rsx-work-thread* 1)
    (let ((cpu (make-cpu))
          (gcm (hle-module "cellGcmSys"))
          (m #x00200000)
          (io #x30100000))
      (sched-lock-enter +sched-lc-unit-sync+)
      (setq *sched-stop* sched-stop-running)
      (call cpu gcm (compute-nid "_cellGcmInitBody") (+ m #x700) #x10000 #x100000 io)
      (call cpu gcm (compute-nid "cellGcmSetDisplayBuffer") 0 0 256 64 32)
      (call cpu gcm (compute-nid "cellGcmSetDisplayBuffer") 1 #x8000 256 64 32)
      (call cpu gcm (compute-nid "cellGcmResetFlipStatus"))
      (call cpu gcm (compute-nid "cellGcmSetFlipMode") cell_gcm_display_hsync)
      (setq *gcm-queue-handler* #x30000 *gcm-flip-handler* #x10000 *gcm-user-handler* #x40000
            *gcm-flip-handlers* 0 *gcm-user-head* 0 *gcm-user-count* 0)
      (call cpu gcm (compute-nid "cellGcmSetPrepareFlip") (mem-read 32 (+ m #x700)) 1)
      (call cpu gcm (compute-nid "cellGcmSetUserCommand") (mem-read 32 (+ m #x700)) #x1234)
      ;; Flush triggers lazy host-sched-start -> -1 -> inline fallback inside rsx-work-exec
      (call cpu gcm (compute-nid "cellGcmSetFlip") (mem-read 32 (+ m #x700)) 1)
      (check "failed lazy start falls back inline and delivers queue/flip/user handlers"
             (list *rsx-work-thread*
                   *rsx-work-q-count*
                   *gcm-shown-buffer*
                   *gcm-flip-status*
                   (< *plat-handler* ppu-thread-max)
                   (if (< *plat-handler* ppu-thread-max) (aref *thr-entry* *plat-handler*) :none)
                   *gcm-handler-arg*
                   (gcm-next-handler)
                   (gcm-next-handler)
                   *gcm-handler-arg*
                   (gcm-next-handler))
             (list 0 0 1 cell_gcm_display_flip_status_done
                   t #x30000 1 #x10000 #x40000 #x1234 0))
      (sched-lock-leave))

    ;; 4b. With LV2 event queue: flip/queue/user LV2 events and flip handler all delivered
    (setup-4core-host 0)
    (gcm-unit-prepare)
    (setf (aref *unit-host* (aref *unit-worker* 16)) 0)
    (let ((cpu (make-cpu))
          (gcm (hle-module "cellGcmSys"))
          (m #x00200000)
          (io #x30100000))
      (sched-lock-enter +sched-lc-unit-sync+)
      (let ((ring (setup-gcm-with-eq cpu gcm m io
                                     (logior rsx-event-vblank (ash rsx-event-flip-base 1)
                                             (ash rsx-event-queue-base 1) rsx-event-user-cmd))))
        (call cpu gcm (compute-nid "cellGcmSetFlipMode") cell_gcm_display_hsync)
        (setq *gcm-queue-handler* #x30000 *gcm-flip-handler* #x10000 *gcm-user-handler* #x40000
              *gcm-flip-handlers* 0 *gcm-user-head* 0 *gcm-user-count* 0)
        (call cpu gcm (compute-nid "cellGcmSetPrepareFlip") (mem-read 32 (+ m #x700)) 1)
        (call cpu gcm (compute-nid "cellGcmSetUserCommand") (mem-read 32 (+ m #x700)) #x1234)
        ;; Flush triggers lazy host-sched-start -> -1 -> inline fallback inside rsx-work-exec
        (call cpu gcm (compute-nid "cellGcmSetFlip") (mem-read 32 (+ m #x700)) 1)
        (check "failed lazy start falls back inline and delivers LV2 events"
               (list *rsx-work-thread*
                     *rsx-work-q-count*
                     (< *plat-handler* ppu-thread-max)
                     (if (< *plat-handler* ppu-thread-max) (aref *thr-entry* *plat-handler*) :none)
                     (gcm-next-handler)
                     (eq-count *rsx-ctx-eq-slot*)
                     (mem-read 32 (+ lv2-rsx-driver-info #x12CC))
                     (guest-ref sys-event data2 ring)
                     (guest-ref sys-event data2 (+ ring (guest-sizeof sys-event)))
                     (guest-ref sys-event data2 (+ ring (* 2 (guest-sizeof sys-event)))))
               (list 0 0 t #x10000 0 3 #x1234
                     (ash rsx-event-flip-base 1) (ash rsx-event-queue-base 1) rsx-event-user-cmd)))
      (sched-lock-leave))

    ;; 5. ZPASS +rsx-event-report-sync+ runs outside sched_lock on threaded unit 16 and inline host-mode fallback
    (setf (symbol-function 'sched::host-sched-start) (lambda (who) (declare (ignore who)) 0))
    ;; 5a. Threaded mode (4-core non-det): cellGcmGetReportDataLocation routes through unit 16 outside sched_lock
    (setup-4core-host 0)
    (gcm-unit-prepare)
    (let ((cpu (make-cpu))
          (gcm (hle-module "cellGcmSys"))
          (m #x00200000)
          (io #x30100000))
      (sched-lock-enter +sched-lc-unit-sync+)
      (setq *sched-stop* sched-stop-running)
      (call cpu gcm (compute-nid "_cellGcmInitBody") (+ m #x700) #x10000 #x100000 io)
      (setq *test-rs-ev-held* 99 *test-rs-ev-addr* 0 *test-rs-ev-count* 0)
      (call cpu gcm (compute-nid "cellGcmGetReportDataLocation") 3 cell_gcm_location_local)
      (check "threaded report-sync runs on unit 16 outside sched_lock"
             (list *rsx-work-thread* *test-rs-ev-held*
                   (= *test-rs-ev-addr* (+ *gcm-labels* #x1400 (* 16 3)))
                   (> *test-rs-ev-count* 0) (host-sched-held))
             (list 1 0 t t 1))
      (check-report-stops "threaded")
      (sched-lock-leave))

    ;; 5b. Inline host-mode fallback (1-core / det): cellGcmGetReport releases sched_lock via rsx-work-inline-locked
    (setup-4core-host 1)
    (gcm-unit-prepare)
    (let ((cpu (make-cpu))
          (gcm (hle-module "cellGcmSys"))
          (m #x00200000)
          (io #x30100000))
      (sched-lock-enter +sched-lc-unit-sync+)
      (setq *sched-stop* sched-stop-running)
      (call cpu gcm (compute-nid "_cellGcmInitBody") (+ m #x700) #x10000 #x100000 io)
      (setq *test-rs-ev-held* 99 *test-rs-ev-addr* 0 *test-rs-ev-count* 0)
      (call cpu gcm (compute-nid "cellGcmGetReport") 1 5)
      (check "inline host-mode report-sync releases sched_lock"
             (list *rsx-work-thread* *test-rs-ev-held*
                   (= *test-rs-ev-addr* (+ *gcm-labels* #x1400 (* 16 5)))
                   (> *test-rs-ev-count* 0) (host-sched-held))
             (list 0 0 t t 1))
      (check-report-stops "inline")
      (sched-lock-leave))

    ;; Restore default before returning
    (sched-conc-set-deterministic 0)
    (setf (symbol-function 'sched:host-sched-self) orig-self
          (symbol-function 'sched::host-sched-start) orig-start
          (symbol-function 'sched:host-sched-wait) orig-wait
          (symbol-function 'isa.rsx:rsx-event) orig-ev)))
