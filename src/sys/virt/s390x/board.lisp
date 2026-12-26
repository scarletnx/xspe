;;;; board.lisp - s390x CCW Virt channel subsystem, VirtIO-CCW wiring, SCLP and IPL loader.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Connects dev.bus.css, dev.bus.virtio (CCW transport), SCLP console (SERVC B220h),
;;;; DIAG 500h VirtIO notification and ELF64/raw IPL. QEMU-specific conventions are
;;;; marked *(unverified)* [QEMU].

(in-package :sys.virt.s390x)

(defconstant +stop-none+ 0)
(defconstant +stop-exit+ 1)
(defconstant +stop-fault+ 2)
(defconstant +stop-reset+ 3)

(defconstant +elf-magic-be+ #x7F454C46)
(defconstant +em-s390+ 22)

(defconstant +kind-virtio-ccw+ 1)

(declaim (type s390 *cpu*)
         (type blk *blk0*)
         (type virtblk *vblk*)
         (type virtrng *vrng*)
         (type vio *vnet*)
         (type u32 *ram-size* *entry* *exit-status* *sclp-recv-mask* *sclp-send-mask* *ccw-irq-count*)
         (type u64 *insns* *cycles* *ticks*)
         (type u8 *stop-why* *disk-present*))

(defvar *cpu* (make-s390))
(defvar *blk0* (make-blk))
(defvar *vblk* (make-virtblk))
(defvar *vrng* (make-virtrng))
(defvar *vnet* (make-vio))

(defparameter *ram-size* #x08000000)
(defparameter *entry* #x00010000)
(defparameter *exit-status* 0)
(defparameter *insns* 0)
(defparameter *cycles* 0)
(defparameter *ticks* 0)
(defparameter *stop-why* +stop-none+)
(defparameter *disk-present* 0)
(defparameter *sclp-recv-mask* 0)
(defparameter *sclp-send-mask* 0)
(defparameter *ccw-irq-count* 0)

;;; ---- VirtIO-CCW device lookup & dispatch -------------------------------------------------------

(defun ccw-dispatch-event (unit ev)
  (declare (type u16 unit) (type u32 ev))
  (when (/= ev +vio-ev-none+)
    (case unit
      (0 (virtblk-event *vblk* ev))
      (1 (virtrng-event *vrng* ev))
      (2 (virtnet-event *vnet* ev))
      (t nil)))
  nil)

(defun ccw-vio-notify (unit vq)
  (declare (type u16 unit) (type u32 vq))
  (case unit
    (0 (ccw-dispatch-event unit (vio-ccw-notify *vblk* vq)))
    (1 (ccw-dispatch-event unit (vio-ccw-notify *vrng* vq)))
    (2 (ccw-dispatch-event unit (vio-ccw-notify *vnet* vq)))
    (t nil))
  nil)

(defun ccw-vio-cmd (d unit cmd count)
  (declare (type vio d) (type u16 unit) (type u8 cmd) (type u32 count))
  ;; Copy command buffer between *css-buf* and *vio-ccw-buf*
  (let ((n (min count 65536)))
    (declare (type u32 n))
    (dotimes (i n) (setf (aref *vio-ccw-buf* i) (aref *css-buf* i)))
    (let ((res (vio-ccw-command d cmd n)))
      (declare (type u32 res))
      (dotimes (i n) (setf (aref *css-buf* i) (aref *vio-ccw-buf* i)))
      (ccw-dispatch-event unit (vio-take-event d))
      res)))

;;; ---- VirtIO DMA & CCW interrupt hooks ----------------------------------------------------------

(defun dev.bus.virtio:vio-dma-read8 (d a)
  (declare (type vio d) (type u64 a) (ignore d))
  (if (< a *ram-size*) (mem-read 8 (wrap 32 a)) 0))

(defun dev.bus.virtio:vio-dma-write8 (d a v)
  (declare (type vio d) (type u64 a) (type u8 v) (ignore d))
  (when (< a *ram-size*) (mem-write 8 (wrap 32 a) v))
  nil)

(defun dev.bus.virtio:vio-legacy-be (d)
  (declare (type vio d) (ignore d))
  1)

(defun dev.bus.virtio:vio-ccw-irq (d)
  (declare (type vio d) (ignore d))
  (setq *ccw-irq-count* (+ *ccw-irq-count* 1))
  (setf (s390-iopend *cpu*) (logior (s390-iopend *cpu*) (ash 1 31)))
  nil)

(defun dev.bus.virtio:vio-ccw-adapter-irq (d isc)
  (declare (type vio d) (type u8 isc) (ignore d isc))
  (setq *ccw-irq-count* (+ *ccw-irq-count* 1))
  (setf (s390-iopend *cpu*) (logior (s390-iopend *cpu*) (ash 1 31)))
  nil)

;;; ---- Channel Subsystem (dev.bus.css) and isa.s390 I/O hooks ------------------------------------

(defun dev.bus.css:css-now () (s390-tod *cpu*))

(defun dev.bus.css:css-caw ()
  (mem-read 32 (s370-absolute *cpu* 72) :be))

(defun dev.bus.css:css-store-csw (csw)
  (declare (type u64 csw))
  (mem-write 64 (s370-absolute *cpu* 64) csw :be)
  nil)

(defun dev.bus.css:css-device-start (kind unit)
  (declare (type u8 kind) (type u16 unit) (ignore kind))
  (case unit
    (0 (vio-ccw-enable *vblk*))
    (1 (vio-ccw-enable *vrng*))
    (2 (vio-ccw-enable *vnet*))
    (t nil))
  0)

(defun dev.bus.css:css-device-ccw (kind unit cmd count chained)
  (declare (type u8 kind cmd chained) (type u16 unit) (type u32 count) (ignore kind chained))
  (case unit
    (0 (ccw-vio-cmd *vblk* unit cmd count))
    (1 (ccw-vio-cmd *vrng* unit cmd count))
    (2 (ccw-vio-cmd *vnet* unit cmd count))
    (t #x02))) ; unit check

(defun dev.bus.css:css-device-halt (kind unit)
  (declare (type u8 kind) (type u16 unit) (ignore kind unit))
  0)

(defun isa.s390::s390-io-start (cpu dev fast)
  (declare (type s390 cpu) (type u16 dev) (type u8 fast) (ignore cpu))
  (css-sio dev fast))

(defun isa.s390::s390-io-test (cpu dev)
  (declare (type s390 cpu) (type u16 dev) (ignore cpu))
  (css-tio dev))

(defun isa.s390::s390-io-clear (cpu dev)
  (declare (type s390 cpu) (type u16 dev) (ignore cpu))
  (css-clrio dev))

(defun isa.s390::s390-io-halt (cpu dev)
  (declare (type s390 cpu) (type u16 dev) (ignore cpu))
  (css-hio dev))

(defun isa.s390::s390-io-tch (cpu ch)
  (declare (type s390 cpu) (type u8 ch) (ignore cpu))
  (css-tch ch))

(defun isa.s390::s390-io-stidc (cpu ch)
  (declare (type s390 cpu) (type u8 ch) (ignore cpu))
  (css-stidc ch))

(defun isa.s390::s390-io-take (cpu mask)
  (declare (type s390 cpu) (type u32 mask) (ignore cpu))
  (css-take mask))

;;; ---- SCLP Console & Machine Info (SERVC B220h, *(unverified)* [QEMU]) --------------------------

(defconstant +sclp-read-scp-info+    #x00020001)
(defconstant +sclp-read-scp-info-f+  #x00120001)
(defconstant +sclp-write-evt-data+   #x00760005)
(defconstant +sclp-read-evt-data+    #x00770005)
(defconstant +sclp-write-evt-mask+   #x00780005)

(defun sclp-handle (cmd sccb-pa)
  "Handle SCLP service call CMD on SCCB at physical address SCCB-PA -> CC (0=accepted)."
  (declare (type u32 cmd sccb-pa))
  (when (or (= sccb-pa 0) (>= (+ sccb-pa 8) *ram-size*))
    (return-from sclp-handle 2))
  (let ((len (mem-read 16 sccb-pa :be)))
    (declare (type u32 len))
    (when (< len 8) (return-from sclp-handle 2))
    (cond
      ((or (= cmd +sclp-read-scp-info+) (= cmd +sclp-read-scp-info-f+))
       (let ((rnmax (ash *ram-size* -20))) ; MiB increments
         (declare (type u32 rnmax))
         (mem-write 16 (+ sccb-pa 6) #x0010 :be) ; NORMAL_COMPLETION
         (when (>= len 16)
           (mem-write 16 (+ sccb-pa 8) (logand rnmax #xFFFF) :be)
           (mem-write 8 (+ sccb-pa 10) 1)        ; rnsize = 1 MiB
           (mem-write 16 (+ sccb-pa 12) 1 :be)   ; entries_cpu = 1
           (mem-write 16 (+ sccb-pa 14) 128 :be))))
      ((= cmd +sclp-write-evt-mask+)
       (when (>= len 16)
         (setq *sclp-recv-mask* (mem-read 32 (+ sccb-pa 12) :be)
               *sclp-send-mask* (mem-read 32 (+ sccb-pa 16) :be)))
       (mem-write 16 (+ sccb-pa 6) #x0020 :be))
      ((= cmd +sclp-write-evt-data+)
       ;; Event buffer at +8: [0..1] length, [2] type (0x1A=ASCII, 0x02=ASCII console), [3] flags, [4..] text
       (let ((pos (+ sccb-pa 8))
             (end (min (+ sccb-pa len) *ram-size*)))
         (declare (type u32 pos end))
         (loop while (<= (+ pos 4) end)
               do (let ((elen (mem-read 16 pos :be))
                        (etype (mem-read 8 (+ pos 2))))
                    (declare (type u32 elen etype))
                    (when (< elen 4) (return))
                    (when (or (= etype #x1A) (= etype #x02))
                      (let ((dlen (min (- elen 4) (- end (+ pos 4)))))
                        (declare (type u32 dlen))
                        (dotimes (i dlen)
                          (host-write-char (mem-read 8 (+ pos 4 i))))))
                    (mem-write 8 (+ pos 3) (logior (mem-read 8 (+ pos 3)) #x80)) ; processed
                    (setq pos (+ pos elen)))))
       (mem-write 16 (+ sccb-pa 6) #x0020 :be))
      ((= cmd +sclp-read-evt-data+)
       (mem-write 16 (+ sccb-pa 6) #x60F0 :be)) ; NO_EVENT_BUFFERS_STORED
      (t
       (mem-write 16 (+ sccb-pa 6) #x01F0 :be))) ; INVALID_FUNCTION
    0))

;;; ---- IPL Loader & Reset ------------------------------------------------------------------------

(defun s390x-virt-load-image (path-ea path-len)
  "Load a big-endian s390x ELF64 (EM_S390) or raw IPL kernel image into storage -> fmt-*."
  (declare (type u32 path-ea path-len))
  (let ((h (host-file-open path-ea path-len)))
    (declare (type s32 h))
    (when (< h 0) (say 0 "virt-s390x: cannot open image") (return-from s390x-virt-load-image fmt-e-io))
    (let ((sz (host-file-size h)))
      (declare (type s64 sz))
      (when (or (<= sz 0) (> sz #x04000000)) (host-file-close h) (return-from s390x-virt-load-image fmt-e-io))
      (let ((src (stage-alloc (wrap 32 sz))))
        (when (/= (host-file-read h 0 src (wrap 32 sz)) sz) (host-file-close h) (return-from s390x-virt-load-image fmt-e-io))
        (host-file-close h)
        (let ((u32sz (wrap 32 sz)))
          (if (and (>= u32sz 64) (= (mem-read 32 src :be) +elf-magic-be+) (= (mem-read 8 (+ src 4)) 2)
                   (= (mem-read 16 (+ src 18) :be) +em-s390+))
              (let ((phoff (wrap 32 (mem-read 64 (+ src 32) :be)))
                    (phent (mem-read 16 (+ src 54) :be))
                    (phnum (mem-read 16 (+ src 56) :be)))
                (dotimes (i phnum)
                  (let ((ph (+ src phoff (* i phent))))
                    (when (= (mem-read 32 ph :be) 1)
                      (let ((off (wrap 32 (mem-read 64 (+ ph 8) :be)))
                            (pa (wrap 32 (mem-read 64 (+ ph 24) :be)))
                            (fsz (wrap 32 (mem-read 64 (+ ph 32) :be)))
                            (msz (wrap 32 (mem-read 64 (+ ph 40) :be))))
                        (when (and (> msz 0) (<= (+ off fsz) u32sz) (<= (+ pa msz) *ram-size*))
                          (guest-move pa (+ src off) fsz)
                          (guest-zero (+ pa fsz) (- msz fsz)))))))
                (setq *entry* (wrap 32 (mem-read 64 (+ src 24) :be)))
                fmt-ok)
              (with-machine-model (virt_s390x)
                (let ((dst (model-value :default-entry)))
                  (declare (type u32 dst))
                  (guest-move dst src u32sz)
                  (setq *entry* dst)
                  fmt-ok))))))))

(defun s390x-virt-attach-disk (path-ea path-len)
  (declare (type u32 path-ea path-len))
  (when (= (blk-open *blk0* path-ea path-len 512) 0) (return-from s390x-virt-attach-disk fmt-e-io))
  (setq *disk-present* 1)
  (virtblk-attach *vblk* *blk0*)
  fmt-ok)

(defun s390x-virt-reset ()
  (css-reset)
  (css-install 0)
  (virtblk-setup *vblk* +vio-rev-12+)
  (vio-ccw-init *vblk* 0)
  (vio-memory *vblk* 0 *ram-size*)
  (when (= *disk-present* 1) (virtblk-attach *vblk* *blk0*))
  (virtrng-setup *vrng* +vio-rev-12+)
  (vio-ccw-init *vrng* 0)
  (vio-memory *vrng* 0 *ram-size*)
  (virtnet-setup *vnet* +vio-rev-12+)
  (vio-ccw-init *vnet* 0)
  (vio-memory *vnet* 0 *ram-size*)
  (with-machine-model (virt_s390x)
    (css-attach (model-value :blk-devno) +kind-virtio-ccw+ 0)
    (css-attach (model-value :rng-devno) +kind-virtio-ccw+ 1)
    (css-attach (model-value :net-devno) +kind-virtio-ccw+ 2))
  (setq *sclp-recv-mask* 0 *sclp-send-mask* 0 *ccw-irq-count* 0
        *stop-why* +stop-none+ *exit-status* 0)
  nil)

(defun s390x-virt-peek32 (addr)
  (declare (type u32 addr))
  (if (< (+ addr 3) *ram-size*) (mem-read 32 addr :be) 0))
