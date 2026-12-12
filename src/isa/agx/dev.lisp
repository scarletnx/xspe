;;;; dev.lisp - the AGX guest's device: the Asahi driver's requests (kmd.lisp) answered as the kernel's driver answers them.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; (agx-dev-ioctl nr arg): request NR (DRM_COMMAND_BASE + the DRM_ASAHI_* number, the low byte of the
;;;; request) on the struct at the program's address ARG: 0, or a negative errno. What each request does is the
;;;; uAPI header's ([MESAAGX] include/drm-uapi/asahi_drm.h, its comments):
;;;;   GET_PARAMS      group 0: struct drm_asahi_params_global from the model (model/<name>.lisp), SIZE bytes of
;;;;                   it at POINTER; another group is EINVAL
;;;;   GET_TIME        the GPU's time in ns (a counter: a request reads 1000 ns more)
;;;;   VM_CREATE       a VM: its id (from 1); VM_DESTROY takes its ranges out
;;;;   VM_BIND         NUM_BINDS ops of STRIDE bytes at USERPTR: each maps RANGE bytes of buffer HANDLE from
;;;;                   OFFSET at ADDR (vm.lisp), or with DRM_ASAHI_BIND_UNBIND takes [ADDR, ADDR + RANGE) out
;;;;   GEM_CREATE      a buffer of SIZE bytes (the host's, vm.lisp): its handle
;;;;   GEM_MMAP_OFFSET the offset that maps it
;;;;   GEM_BIND_OBJECT a timestamp object: a handle; the guest writes no timestamps (counted)
;;;;   QUEUE_CREATE    a queue and its usc_exec_base (the base of every USC address, cdm.lisp); QUEUE_DESTROY
;;;;   SUBMIT          the commands of CMDBUF (each a drm_asahi_cmd_header and SIZE bytes): a compute command
;;;;                   runs its control stream to the end (cdm.lisp) before the request returns, so every out
;;;;                   sync is signalled when the program waits; the attachment commands are read past; a
;;;;                   render command is refused (EINVAL, counted): the VDM is not described here
;;;; The generic DRM requests (the version, a buffer's close, syncobjs) are the node's, not the driver's: the
;;;; caller answers them (drm-shim, or devref.lisp evaluated).
;;;; UNVERIFIED: no run on Apple hardware.

(in-package :isa.agx)

(defconstant +agx-einval+ 22)
(defconstant +agx-enoent+ 2)
(defconstant +agx-enomem+ 12)
(defconstant +agx-enotty+ 25)
(defconstant +agx-max-queues+ 64)

(declaim (type (simple-array (unsigned-byte 32) (64)) *agx-queue-vm*)
         (type (unsigned-byte 32) *agx-vm-next* *agx-queues-next* *agx-submits* *agx-computes* *agx-refused-cmds*
               *agx-objects* *agx-bad-requests*)
         (type (unsigned-byte 64) *agx-time-ns*)
         (type (simple-array (unsigned-byte 64) (64)) *agx-queue-usc*)
         (type (simple-array (unsigned-byte 8) (64)) *agx-queue-live*))
(defvar *agx-vm-next* 0)
(defvar *agx-queue-vm* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *agx-queues-next* 0)
(defvar *agx-queue-usc* (make-array 64 :element-type '(unsigned-byte 64) :initial-element 0))
(defvar *agx-queue-live* (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0))
(defvar *agx-submits* 0)
(defvar *agx-computes* 0 "compute commands run")
(defvar *agx-refused-cmds* 0 "commands and requests refused")
(defvar *agx-objects* 0 "timestamp objects made")
(defvar *agx-bad-requests* 0 "requests the driver does not have")
(defvar *agx-time-ns* 0)

(defun agx-dev-reset ()
  (agx-vm-reset)
  (setq *agx-vm-next* 0 *agx-queues-next* 0 *agx-submits* 0 *agx-computes* 0 *agx-refused-cmds* 0 *agx-objects* 0
        *agx-bad-requests* 0 *agx-time-ns* 0 *agx-refusal* 0 *agx-refusal-arg* 0 *agx-refusals* 0 *agx-steps* 0
        *agx-cdm-refusal* 0 *agx-cdm-refusal-arg* 0 *agx-launches* 0 *agx-groups-run* 0
        *agx-call-depth* 0 *agx-trapped* 0 *agx-doorbell* 0 *agx-doorbell-count* 0
        *agx-skip-doorbell* 0 *agx-no-varyings* 0)
  (dotimes (q +agx-max-queues+) (setf (aref *agx-queue-live* q) 0 (aref *agx-queue-usc* q) 0 (aref *agx-queue-vm* q) 0)))

;;; a field of the request's struct at the variable ARG
(defmacro agx-arg32 (struct field) `(host-agx-user-read32 (wrap 64 (+ arg (kmd-off ,struct ,field)))))
(defmacro agx-arg64 (struct field) `(agx-user-read64 (wrap 64 (+ arg (kmd-off ,struct ,field)))))
(defmacro agx-arg-set32 (struct field v) `(host-agx-user-write32 (wrap 64 (+ arg (kmd-off ,struct ,field))) ,v))
(defmacro agx-arg-set64 (struct field v) `(agx-user-write64 (wrap 64 (+ arg (kmd-off ,struct ,field))) ,v))

(defmacro agx-nr (name) (+ #x40 (agx-kmd-constant name)))

;;; ---- GET_PARAMS: drm_asahi_params_global from the model, its first SIZE bytes at PTR (the rest 0)

(defmacro agx-params-write (ptr size)
  "a form that writes the model's drm_asahi_params_global's words below SIZE bytes at PTR"
  (let ((s (kmd-struct "drm_asahi_params_global")) (words (make-hash-table)))
    (flet ((put (field v bytes)
             (let ((off (first (kmd-field "drm_asahi_params_global" field))))
               (dotimes (k (floor bytes 4))
                 (setf (gethash (+ (floor off 4) k) words) (ldb (byte 32 (* 32 k)) v))))))
      (put "gpu_generation" (agx-model-prop :generation) 4)
      (put "gpu_variant" (agx-model-prop :variant) 4)
      (put "gpu_revision" (agx-model-prop :revision) 4)
      (put "chip_id" (agx-model-prop :chip-id) 4)
      (put "num_dies" (agx-model-prop :num-dies) 4)
      (put "num_clusters_total" (agx-model-prop :num-clusters) 4)
      (put "num_cores_per_cluster" (agx-model-prop :cores-per-cluster) 4)
      (put "max_frequency_khz" (agx-model-prop :max-frequency-khz) 4)
      (put "core_masks" (agx-model-prop :core-mask) 8)
      (put "vm_start" (agx-model-prop :vm-start) 8)
      (put "vm_end" (agx-model-prop :vm-end) 8)
      (put "vm_kernel_min_size" (agx-model-prop :vm-kernel-min-size) 8)
      (put "max_commands_per_submission" (agx-model-prop :max-commands) 4)
      (put "max_attachments" (agx-model-prop :max-attachments) 4)
      (put "command_timestamp_frequency_hz" (agx-model-prop :timestamp-hz) 8))
    `(progn
       ,@(loop for k below (floor (second s) 4)
               collect `(when (< ,(* 4 k) ,size)
                          (host-agx-user-write32 (wrap 64 (+ ,ptr ,(* 4 k))) ,(gethash k words 0)))))))

(defun agx-get-params (arg)
  (declare (type (unsigned-byte 64) arg))
  (let ((group (agx-arg32 "drm_asahi_get_params" "param_group"))
        (ptr (agx-arg64 "drm_asahi_get_params" "pointer"))
        (size (agx-arg64 "drm_asahi_get_params" "size")))
    (if (or (/= group 0) (> size (kmd-sizeof "drm_asahi_params_global")) (/= (logand size 3) 0))
        (- +agx-einval+)
        (progn (agx-params-write ptr size) 0))))

;;; ---- VM_BIND

(defun agx-vm-bind-ops (arg)
  (declare (type (unsigned-byte 64) arg))
  (let ((n (agx-arg32 "drm_asahi_vm_bind" "num_binds")) (stride (agx-arg32 "drm_asahi_vm_bind" "stride"))
        (ops (agx-arg64 "drm_asahi_vm_bind" "userptr")) (r 0))
    (declare (type (signed-byte 32) r))
    (when (< stride (kmd-sizeof "drm_asahi_gem_bind_op")) (setq r (- +agx-einval+)))
    (dotimes (i n r)
      (when (= r 0)
        (let* ((arg (wrap 64 (+ ops (* i stride))))
               (flags (agx-arg32 "drm_asahi_gem_bind_op" "flags"))
               (handle (agx-arg32 "drm_asahi_gem_bind_op" "handle"))
               (offset (agx-arg64 "drm_asahi_gem_bind_op" "offset"))
               (range (agx-arg64 "drm_asahi_gem_bind_op" "range"))
               (addr (agx-arg64 "drm_asahi_gem_bind_op" "addr")))
          (cond ((logbitp 0 flags)              ; DRM_ASAHI_BIND_UNBIND
                 (when (/= (agx-vm-unbind addr range) 0)
                   (setq *agx-refused-cmds* (wrap 32 (1+ *agx-refused-cmds*)) r (- +agx-einval+))))
                ((logbitp 3 flags)              ; DRM_ASAHI_BIND_SINGLE_PAGE: one page again and again
                 (setq *agx-refused-cmds* (wrap 32 (1+ *agx-refused-cmds*)) r (- +agx-einval+)))
                ((or (= (host-agx-bo-size handle) 0) (> (+ offset range) (host-agx-bo-size handle)))
                 (setq r (- +agx-enoent+)))
                ((/= (agx-vm-bind addr range handle offset) 0) (setq r (- +agx-enomem+)))))))))

;;; ---- SUBMIT

(defun agx-submit (arg)
  (declare (type (unsigned-byte 64) arg))
  (let* ((q (agx-arg32 "drm_asahi_submit" "queue_id")) (buf (agx-arg64 "drm_asahi_submit" "cmdbuf"))
         (size (agx-arg32 "drm_asahi_submit" "cmdbuf_size")) (at 0) (r 0))
    (declare (type (signed-byte 32) r) (type (unsigned-byte 32) at))
    (setq *agx-submits* (wrap 32 (1+ *agx-submits*)))
    (if (or (>= q +agx-max-queues+) (= (aref *agx-queue-live* q) 0))
        (- +agx-enoent+)
        (progn
          (setq *agx-vm-cur* (aref *agx-queue-vm* q))
          (loop while (and (= r 0) (<= (+ at (kmd-sizeof "drm_asahi_cmd_header")) size))
                do (let* ((h (host-agx-user-read32 (wrap 64 (+ buf at)))) (ty (ldb (byte 16 0) h))
                          (len (ldb (byte 16 16) h))
                          (arg (wrap 64 (+ buf at (kmd-sizeof "drm_asahi_cmd_header")))))
                     (cond ((= ty (agx-kconst "DRM_ASAHI_CMD_COMPUTE"))
                            (if (< len (+ (kmd-off "drm_asahi_cmd_compute" "cdm_ctrl_stream_base") 8))
                                (setq r (- +agx-einval+))
                                (progn
                                  (setq *agx-computes* (wrap 32 (1+ *agx-computes*)))
                                  (agx-cdm-run (aref *agx-queue-usc* q)
                                               (agx-arg64 "drm_asahi_cmd_compute" "cdm_ctrl_stream_base")))))
                           ((or (= ty (agx-kconst "DRM_ASAHI_SET_VERTEX_ATTACHMENTS"))
                                (= ty (agx-kconst "DRM_ASAHI_SET_FRAGMENT_ATTACHMENTS"))
                                (= ty (agx-kconst "DRM_ASAHI_SET_COMPUTE_ATTACHMENTS")))
                            nil)
                           (t (setq *agx-refused-cmds* (wrap 32 (1+ *agx-refused-cmds*)) r (- +agx-einval+))))
                     (setq at (+ at (kmd-sizeof "drm_asahi_cmd_header") len))))
          r))))


;;; ---- the requests

(defun agx-dev-ioctl (nr arg)
  "the driver's request NR on the struct at ARG: 0, or a negative errno"
  (declare (type (unsigned-byte 32) nr) (type (unsigned-byte 64) arg))
  (cond ((= nr (agx-nr "DRM_ASAHI_GET_PARAMS")) (agx-get-params arg))
        ((= nr (agx-nr "DRM_ASAHI_GET_TIME"))
         (setq *agx-time-ns* (wrap 64 (+ *agx-time-ns* 1000)))
         (agx-arg-set64 "drm_asahi_get_time" "gpu_timestamp" *agx-time-ns*)
         0)
        ((= nr (agx-nr "DRM_ASAHI_VM_CREATE"))
         (setq *agx-vm-next* (wrap 32 (1+ *agx-vm-next*)))
         (agx-arg-set32 "drm_asahi_vm_create" "vm_id" *agx-vm-next*)
         0)
        ((= nr (agx-nr "DRM_ASAHI_VM_DESTROY")) (agx-vm-drop (agx-arg32 "drm_asahi_vm_destroy" "vm_id")) 0)
        ((= nr (agx-nr "DRM_ASAHI_VM_BIND"))
         (setq *agx-vm-cur* (agx-arg32 "drm_asahi_vm_bind" "vm_id"))
         (agx-vm-bind-ops arg))
        ((= nr (agx-nr "DRM_ASAHI_GEM_CREATE"))
         (let ((h (host-agx-bo-new (agx-arg64 "drm_asahi_gem_create" "size"))))
           (if (= h 0)
               (- +agx-enomem+)
               (progn (agx-arg-set32 "drm_asahi_gem_create" "handle" h) 0))))
        ((= nr (agx-nr "DRM_ASAHI_GEM_MMAP_OFFSET"))
         (let ((h (agx-arg32 "drm_asahi_gem_mmap_offset" "handle")))
           (if (= (host-agx-bo-size h) 0)
               (- +agx-enoent+)
               (progn (agx-arg-set64 "drm_asahi_gem_mmap_offset" "offset" (host-agx-bo-mmap-offset h)) 0))))
        ((= nr (agx-nr "DRM_ASAHI_GEM_BIND_OBJECT"))
         (setq *agx-objects* (wrap 32 (1+ *agx-objects*)))
         (agx-arg-set32 "drm_asahi_gem_bind_object" "object_handle" *agx-objects*)
         0)
        ((= nr (agx-nr "DRM_ASAHI_QUEUE_CREATE"))
         (if (>= *agx-queues-next* +agx-max-queues+)
             (- +agx-enomem+)
             (let ((q *agx-queues-next*))
               (setq *agx-queues-next* (1+ q))
               (setf (aref *agx-queue-live* q) 1
                     (aref *agx-queue-vm* q) (agx-arg32 "drm_asahi_queue_create" "vm_id")
                     (aref *agx-queue-usc* q) (agx-arg64 "drm_asahi_queue_create" "usc_exec_base"))
               (agx-arg-set32 "drm_asahi_queue_create" "queue_id" q)
               0)))
        ((= nr (agx-nr "DRM_ASAHI_QUEUE_DESTROY"))
         (let ((q (agx-arg32 "drm_asahi_queue_destroy" "queue_id")))
           (if (< q +agx-max-queues+) (progn (setf (aref *agx-queue-live* q) 0) 0) (- +agx-enoent+))))
        ((= nr (agx-nr "DRM_ASAHI_SUBMIT")) (agx-submit arg))
        (t (setq *agx-bad-requests* (wrap 32 (1+ *agx-bad-requests*))) (- +agx-enotty+))))
