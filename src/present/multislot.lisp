;;;; multislot.lisp - runtime multi-slot compute driving (docs/multigpu.md, Step 2).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loaded ONLY when XSPE_GPU_MULTI=ON (1-slot builds pay zero code and zero memory).
;;;; Written strictly in ctil's static subset (zero runtime strings, zero heap allocation).
;;;;
;;;; Drives runtime multi-slot execution across secondary Vulkan compute devices
;;;; (host-vkp-slot-open/dispatch/wait/probe-ns/last-ns/close, one VkDevice per slot
;;;; matched strictly by PCI BDF via VK_EXT_pci_bus_info) and CPU sw worker slots
;;;; (pinned to topo-place / runtime-probed cluster affinity masks):
;;;;
;;;;   1. PRESENT-MULTISLOT-REGISTER-PCI  binds integer (domain, bus, dev, fn) to a slot
;;;;   2. PRESENT-MULTISLOT-OPEN          opens secondary Vulkan compute slots by PCI BDF
;;;;   3. PRESENT-MULTISLOT-CALIBRATE-GPU measures launch + per-item fs on :dynamic GPU slots
;;;;   4. PRESENT-MULTISLOT-CALIBRATE-CPU records measured CPU sw per-item fs on :dynamic CPU slots
;;;;   5. PRESENT-MULTISLOT-PLAN          splits N items via CORE:RT-GPU-PLAN-SPLIT (GPU-SPLIT + CONTEND-TOGETHER-P)
;;;;   6. PRESENT-MULTISLOT-LAUNCH-GPU    dispatches all GPU slot slices asynchronously
;;;;   7. (caller runs sw CPU slices concurrently, optionally on independent CPU workers)
;;;;   8. PRESENT-MULTISLOT-WAIT-GPU      waits on all in-flight GPU slices and accounts completed items
;;;;   9. WITH-PRESENT-MULTISLOT-DISPATCH static-subset macro tying steps 5..8 together with transparent CPU fallback

(in-package :present)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun parse-pci-bdf-hex (s start len)
    (let ((v 0))
      (dotimes (k len v)
        (let* ((c (char s (+ start k)))
               (d (digit-char-p c 16)))
          (unless d (return-from parse-pci-bdf-hex nil))
          (setq v (+ (* v 16) d))))))

  (defun parse-pci-bdf-string (s)
    "Compile-time parser for canonical \"DDDD:BB:DD.F\" PCI BDF strings -> (values ok dom bus dev fn)."
    (if (and (stringp s) (= (length s) 12)
             (char= (char s 4) #\:) (char= (char s 7) #\:) (char= (char s 10) #\.))
        (let ((dom (parse-pci-bdf-hex s 0 4))
              (bus (parse-pci-bdf-hex s 5 2))
              (dev (parse-pci-bdf-hex s 8 2))
              (fn  (parse-pci-bdf-hex s 11 1)))
          (if (and dom bus dev fn (< dev 32) (< fn 8))
              (values t dom bus dev fn)
              (values nil 0 0 0 0)))
        (values nil 0 0 0 0))))

(declaim (type (simple-array u64 (8)) *mslot-shares*)
         (type (simple-array u32 (8)) *mslot-slice-off* *mslot-slice-count* *mslot-pending-items*
               *mslot-bdf-dom* *mslot-bdf-bus* *mslot-bdf-dev* *mslot-bdf-fn*)
         (type (simple-array u8 (8)) *mslot-in-flight* *mslot-failed* *mslot-bdf-has*)
         (type u32 *mslot-cpu-slot* *mslot-cpu-off* *mslot-cpu-count*)
         (type u64 *mslot-dispatches* *mslot-gpu-items* *mslot-cpu-items* *mslot-fallbacks*))

(defparameter *mslot-shares* (make-array 8 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *mslot-slice-off* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *mslot-slice-count* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *mslot-pending-items* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *mslot-in-flight* (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *mslot-failed* (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *mslot-bdf-has* (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *mslot-bdf-dom* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *mslot-bdf-bus* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *mslot-bdf-dev* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *mslot-bdf-fn* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))

(defparameter *mslot-cpu-slot* +gpu-slots-max+)
(defparameter *mslot-cpu-off* 0)
(defparameter *mslot-cpu-count* 0)
(defparameter *mslot-dispatches* 0)
(defparameter *mslot-gpu-items* 0)
(defparameter *mslot-cpu-items* 0)
(defparameter *mslot-fallbacks* 0)

(defun present-multislot-register-pci (slot dom bus dev fn)
  "bind integer PCI BDF (DOM, BUS, DEV, FN) to runtime slot SLOT (< 8)"
  (declare (type u32 slot dom bus dev fn))
  (when (< slot +gpu-slots-max+)
    (setf (aref *mslot-bdf-has* slot) 1
          (aref *mslot-bdf-dom* slot) dom
          (aref *mslot-bdf-bus* slot) bus
          (aref *mslot-bdf-dev* slot) dev
          (aref *mslot-bdf-fn* slot) fn))
  nil)

(defun present-multislot-clear-pci (slot)
  "clear any pinned PCI BDF on runtime slot SLOT (< 8) so it opens dynamically"
  (declare (type u32 slot))
  (when (< slot +gpu-slots-max+)
    (setf (aref *mslot-bdf-has* slot) 0
          (aref *mslot-bdf-dom* slot) 0
          (aref *mslot-bdf-bus* slot) 0
          (aref *mslot-bdf-dev* slot) 0
          (aref *mslot-bdf-fn* slot) 0))
  nil)

(defmacro define-present-multislot-bdfs (fn-name)
  "emit static-subset function FN-NAME binding each configured build slot's :device PCI BDF integers"
  (let ((forms nil))
    (dolist (entry core::*gpu-slots*)
      (let* ((idx (car entry))
             (dev (getf (cdr entry) :device)))
        (when (and (< idx +gpu-slots-max+) (stringp dev))
          (multiple-value-bind (ok dom bus d fn) (parse-pci-bdf-string dev)
            (when ok
              (push `(present-multislot-register-pci ,idx ,dom ,bus ,d ,fn) forms))))))
    `(defun ,fn-name ()
       ,@(nreverse forms)
       nil)))

(defun present-multislot-reset ()
  "clear runtime multi-slot dispatch state and counters (leaves slot table & PCI bindings intact)"
  (dotimes (i +gpu-slots-max+)
    (setf (aref *mslot-shares* i) 0
          (aref *mslot-slice-off* i) 0
          (aref *mslot-slice-count* i) 0
          (aref *mslot-pending-items* i) 0
          (aref *mslot-in-flight* i) 0
          (aref *mslot-failed* i) 0))
  (setq *mslot-cpu-slot* +gpu-slots-max+
        *mslot-cpu-off* 0
        *mslot-cpu-count* 0
        *mslot-dispatches* 0
        *mslot-gpu-items* 0
        *mslot-cpu-items* 0
        *mslot-fallbacks* 0)
  nil)

(defun present-multislot-open ()
  "open secondary Vulkan compute offload devices for every configured GPU slot.
   Returns the number of GPU slots opened cleanly; slots that fail remain closed so
   RT-GPU-PLAN-SPLIT routes their work to open slots or sw."
  (let ((n (rt-gpu-slot-count))
        (opened 0))
    (declare (type u32 n opened))
    (dotimes (i n)
      (when (= (rt-gpu-slot-kind i) +rt-gslot-gpu+)
        (if (= (host-vkp-slot-open i (aref *mslot-bdf-has* i)
                                   (aref *mslot-bdf-dom* i) (aref *mslot-bdf-bus* i)
                                   (aref *mslot-bdf-dev* i) (aref *mslot-bdf-fn* i))
               0)
            (progn
              (rt-gpu-slot-set-open i 1)
              (setq opened (+ opened 1)))
            (rt-gpu-slot-set-open i 0))))
    opened))

(defun present-multislot-close ()
  "close all secondary Vulkan compute offload devices and clear open flags"
  (let ((n (rt-gpu-slot-count)))
    (declare (type u32 n))
    (dotimes (i n)
      (when (= (rt-gpu-slot-kind i) +rt-gslot-gpu+)
        (host-vkp-slot-close i)
        (rt-gpu-slot-set-open i 0)
        (setf (aref *mslot-pending-items* i) 0
              (aref *mslot-in-flight* i) 0
              (aref *mslot-failed* i) 0))))
  nil)

(defun present-multislot-calibrate-gpu (slot spv spv-n params params-n data data-n gx gy gz items)
  "measure launch round-trip and batch throughput on open GPU slot SLOT and record calibrated fs -> 1 if calibrated"
  (declare (type u32 slot spv-n params-n data-n gx gy gz) (type u64 items)
           (type (simple-array (unsigned-byte 32) (4096)) spv)
           (type (simple-array (unsigned-byte 32) (64)) params)
           (type (simple-array (unsigned-byte 32) (65536)) data))
  (if (or (>= slot +gpu-slots-max+) (= (rt-gpu-slot-kind slot) +rt-gslot-none+) (= items 0))
      0
      (let ((probe-ns (host-vkp-slot-probe-ns slot)))
        (declare (type u64 probe-ns))
        (if (or (= probe-ns 0)
                (/= (host-vkp-slot-dispatch slot spv spv-n params params-n data 0 data-n gx gy gz) 0)
                (/= (host-vkp-slot-wait slot) 0))
            0
            (let ((batch-ns (host-vkp-slot-last-ns slot)))
              (declare (type u64 batch-ns))
              (rt-gpu-slot-calibrate-measured slot probe-ns batch-ns items))))))

(defun present-multislot-calibrate-cpu (slot batch-ns items)
  "record runtime-measured CPU sw slot throughput (0 launch overhead) -> 1 if calibrated"
  (declare (type u32 slot) (type u64 batch-ns items))
  (rt-gpu-slot-calibrate-measured slot 0 batch-ns items))

(defun present-multislot-plan (n gran bytes-per-item)
  "compute contention-aware per-slot slices for N items into *MSLOT-SLICE-OFF*/*MSLOT-SLICE-COUNT* -> end-fs"
  (declare (type u64 n gran bytes-per-item))
  (dotimes (i +gpu-slots-max+)
    (setf (aref *mslot-slice-off* i) 0
          (aref *mslot-slice-count* i) 0
          (aref *mslot-pending-items* i) 0
          (aref *mslot-in-flight* i) 0
          (aref *mslot-failed* i) 0))
  (setq *mslot-cpu-slot* +gpu-slots-max+
        *mslot-cpu-off* 0
        *mslot-cpu-count* 0)
  (let ((end-fs (rt-gpu-plan-split n gran bytes-per-item *mslot-shares*))
        (cursor 0)
        (nslots (rt-gpu-slot-count)))
    (declare (type u64 end-fs) (type u32 cursor nslots))
    (dotimes (i nslots)
      (let ((cnt (the u32 (aref *mslot-shares* i))))
        (declare (type u32 cnt))
        (when (> cnt 0)
          (setf (aref *mslot-slice-off* i) cursor
                (aref *mslot-slice-count* i) cnt)
          (when (and (= (rt-gpu-slot-kind i) +rt-gslot-cpu+)
                     (= *mslot-cpu-slot* +gpu-slots-max+))
            (setq *mslot-cpu-slot* i
                  *mslot-cpu-off* cursor
                  *mslot-cpu-count* cnt))
          (setq cursor (+ cursor cnt)))))
    ;; If no slot was ready (e.g. all GPU slots closed & no calibrated CPU slot), hand all items to CPU fallback
    (when (and (> n 0) (= cursor 0))
      (setq *mslot-cpu-slot* +gpu-slots-max+
            *mslot-cpu-off* 0
            *mslot-cpu-count* (the u32 n)))
    end-fs))

(defun present-multislot-slice-off (slot)
  (declare (type u32 slot))
  (if (< slot +gpu-slots-max+) (aref *mslot-slice-off* slot) 0))

(defun present-multislot-slice-count (slot)
  (declare (type u32 slot))
  (if (< slot +gpu-slots-max+) (aref *mslot-slice-count* slot) 0))

(defun present-multislot-cpu-slot () *mslot-cpu-slot*)
(defun present-multislot-cpu-off () *mslot-cpu-off*)
(defun present-multislot-cpu-count () *mslot-cpu-count*)

(defun present-multislot-slot-failed-p (slot)
  (declare (type u32 slot))
  (if (< slot +gpu-slots-max+) (aref *mslot-failed* slot) 0))

(defun present-multislot-launch-gpu (spv spv-n params params-n data words-per-item wg-size)
  "submit every planned GPU offload slot slice asynchronously. Sets params[0] = slice_items, params[1] = slice_off
   before each slot's submission (host_vkp_slot_dispatch copies params synchronously before returning).
   Returns number of GPU slots successfully launched in flight."
  (declare (type u32 spv-n params-n words-per-item wg-size)
           (type (simple-array (unsigned-byte 32) (4096)) spv)
           (type (simple-array (unsigned-byte 32) (64)) params)
           (type (simple-array (unsigned-byte 32) (65536)) data))
  (let ((nslots (rt-gpu-slot-count))
        (wg (if (> wg-size 0) wg-size 1))
        (wpi (if (> words-per-item 0) words-per-item 1))
        (launched 0))
    (declare (type u32 nslots wg wpi launched))
    (setq *mslot-dispatches* (+ *mslot-dispatches* 1))
    (dotimes (i nslots)
      (let ((cnt (aref *mslot-slice-count* i)))
        (declare (type u32 cnt))
        (when (and (> cnt 0) (= (rt-gpu-slot-kind i) +rt-gslot-gpu+))
          (let* ((off (aref *mslot-slice-off* i))
                 (doff64 (* (the u64 off) (the u64 wpi)))
                 (dwords64 (* (the u64 cnt) (the u64 wpi)))
                 (gx (floor (+ cnt (- wg 1)) wg)))
            (declare (type u32 off gx) (type u64 doff64 dwords64))
            (if (or (> doff64 +vkp-slot-data-max+)
                    (> dwords64 (- +vkp-slot-data-max+ doff64)))
                (progn
                  (setf (aref *mslot-pending-items* i) 0
                        (aref *mslot-in-flight* i) 0
                        (aref *mslot-failed* i) 1)
                  (setq *mslot-fallbacks* (+ *mslot-fallbacks* 1)))
                (progn
                  (when (>= params-n 1) (setf (aref params 0) cnt))
                  (when (>= params-n 2) (setf (aref params 1) off))
                  (if (= (host-vkp-slot-dispatch i spv spv-n params params-n data
                                                 (the u32 doff64) (the u32 dwords64) gx 1 1)
                         0)
                      (progn
                        (setf (aref *mslot-pending-items* i) cnt
                              (aref *mslot-in-flight* i) 1
                              (aref *mslot-failed* i) 0)
                        (setq launched (+ launched 1)))
                      (progn
                        (setf (aref *mslot-pending-items* i) 0
                              (aref *mslot-in-flight* i) 0
                              (aref *mslot-failed* i) 1)
                        (setq *mslot-fallbacks* (+ *mslot-fallbacks* 1))))))))))
    launched))

(defun present-multislot-wait-gpu ()
  "wait for every in-flight GPU offload slot to finish and copy results back -> number of failed slices.
   Counts items into *MSLOT-GPU-ITEMS* only on successful wait (0), avoiding double-counting on CPU fallback."
  (let ((nslots (rt-gpu-slot-count))
        (fails 0))
    (declare (type u32 nslots fails))
    (dotimes (i nslots)
      (when (= (aref *mslot-in-flight* i) 1)
        (let ((pitems (aref *mslot-pending-items* i)))
          (declare (type u32 pitems))
          (setf (aref *mslot-in-flight* i) 0
                (aref *mslot-pending-items* i) 0)
          (if (= (host-vkp-slot-wait i) 0)
              (setq *mslot-gpu-items* (+ *mslot-gpu-items* pitems))
              (progn
                (setf (aref *mslot-failed* i) 1)
                (setq *mslot-fallbacks* (+ *mslot-fallbacks* 1))))))
      (when (= (aref *mslot-failed* i) 1)
        (setq fails (+ fails 1))))
    fails))

(defun present-multislot-stats ()
  "return (values dispatches gpu-items cpu-items fallbacks)"
  (values *mslot-dispatches* *mslot-gpu-items* *mslot-cpu-items* *mslot-fallbacks*))

(defmacro with-present-multislot-dispatch ((n gran words-per-item spv spv-n params params-n data wg-size
                                            off-var count-var)
                                           &body cpu-body)
  "Static-subset multi-slot dispatch: splits N items across ready GPU + CPU sw slots via RT-GPU-PLAN-SPLIT
   (pricing round-trip 8 bytes per 32-bit word for upload + readback), launches GPU slots asynchronously,
   executes CPU-BODY concurrently for CPU sw slices (with OFF-VAR and COUNT-VAR bound to the slice's item
   offset and count), waits on GPU slots, and transparently replays any failed GPU slice on CPU-BODY."
  (let ((end-v (gensym "END-"))
        (phase-v (gensym "PHASE-"))
        (i-v (gensym "SLOT-"))
        (wpi-v (gensym "WPI-"))
        (ns-v (gensym "NS-"))
        (unready-v (gensym "UNREADY-"))
        (limit-v (gensym "LIMIT-")))
    `(let* ((,wpi-v ,words-per-item)
            ;; 4 bytes host->device upload + 4 bytes device->host readback = 8 bytes round-trip per word
            (,end-v (present-multislot-plan ,n ,gran (* (the u64 ,wpi-v) 8))))
       (declare (type u32 ,wpi-v) (type u64 ,end-v))
       (present-multislot-launch-gpu ,spv ,spv-n ,params ,params-n ,data ,wpi-v ,wg-size)
       ;; Phase 0: run all CPU sw cluster slices (or unready fallback) concurrently while GPU slots are in flight.
       ;; Phase 1: wait on GPU offload slots and transparently recover any failed slice on CPU.
       ;; Single inline site for CPU-BODY (no FLET lifting) so callers may mutate outer locals cleanly in C99.
       (dotimes (,phase-v 2)
         (when (= ,phase-v 1)
           (present-multislot-wait-gpu))
         (let* ((,ns-v (rt-gpu-slot-count))
                (,unready-v (if (and (= ,phase-v 0)
                                     (= (present-multislot-cpu-slot) +gpu-slots-max+)
                                     (> (present-multislot-cpu-count) 0))
                                1 0))
                (,limit-v (if (= ,unready-v 1) 1 ,ns-v)))
           (declare (type u32 ,ns-v ,unready-v ,limit-v))
           (dotimes (,i-v ,limit-v)
             (let ((,off-var 0)
                   (,count-var 0))
               (declare (type u32 ,off-var ,count-var))
               (cond ((= ,unready-v 1)
                      (setq ,off-var (present-multislot-cpu-off)
                            ,count-var (present-multislot-cpu-count)))
                     ((and (= ,phase-v 0) (= (rt-gpu-slot-kind ,i-v) +rt-gslot-cpu+))
                      (setq ,off-var (present-multislot-slice-off ,i-v)
                            ,count-var (present-multislot-slice-count ,i-v)))
                     ((and (= ,phase-v 1) (= (present-multislot-slot-failed-p ,i-v) 1))
                      (setq ,off-var (present-multislot-slice-off ,i-v)
                            ,count-var (present-multislot-slice-count ,i-v))))
               (when (> ,count-var 0)
                 (setq *mslot-cpu-items* (+ *mslot-cpu-items* ,count-var))
                 ,@cpu-body)))))
       ,end-v)))
