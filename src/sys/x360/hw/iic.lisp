;;;; iic.lisp - Xbox 360 Xenon Interrupt Controller (IIC): per-thread priority queues and IPIs.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Mapped at SoC real address 0x200_0005_0000 (6 hardware threads x 4 KiB bank,
;;;; 64-bit big-endian registers) ([FREE60]; per-bank register layout and priority
;;;; encoding *(unverified: from [XENON-EMU])*):
;;;;
;;;;   +0x00  CPU_WHOAMI            thread bitmask (1 << tid)
;;;;   +0x08  CPU_CURRENT_TASK_PRI  priority mask (threads accept interrupts with prio > task_pri)
;;;;   +0x10  CPU_IPI_DISPATCH_0    write (target_cpu_mask << 16 | prio) to send IPI
;;;;   +0x18  CPU_IPI_DISPATCH_1    secondary IPI dispatch register
;;;;   +0x20  CPU_INT_MASK          per-thread interrupt mask / status control
;;;;   +0x50  INT_ACK               destructive read: returns highest pending priority (> task_pri),
;;;;                                or +PRIO-NONE+ (0x7C) when none is eligible
;;;;   +0x58  INT_ACK_SET_PRI       destructive read + raises task_pri to acknowledged priority
;;;;   +0x60  EOI                   end of interrupt (restores task_pri from priority stack)
;;;;   +0x68  EOI_SET_PRI           end of interrupt and sets CPU_CURRENT_TASK_PRI to written value
;;;;   +0x70  INT_MCACK             machine-check / external interrupt acknowledge
;;;;
;;;; Priorities are 4-byte-aligned values 0x04..0x78 (index 1..30), where higher numerical
;;;; values have higher priority (PRIO_IPI_1 = 0x78 highest, PRIO_IPI_4 = 0x08 lowest,
;;;; PRIO_NONE = 0x7C sentinel when no interrupt is pending).

(in-package :sys.x360.hw)

(defconstant +iic-base+ #x20000050000)

;; Xenon hardware interrupt priority levels ([FREE60]; *(unverified: from [XENON-EMU])*)
(defconstant +prio-ipi-4+      #x08)
(defconstant +prio-ipi-3+      #x10)
(defconstant +prio-smm+        #x14)    ; System Management Controller (SMC)
(defconstant +prio-sfcx+       #x18)    ; Secure Flash Controller (NAND)
(defconstant +prio-sata-hdd+   #x20)    ; SATA Hard Disk Drive
(defconstant +prio-sata-cdrom+ #x24)    ; SATA Optical Disc Drive
(defconstant +prio-ohci-0+     #x2C)    ; USB OHCI 0
(defconstant +prio-ehci-0+     #x30)    ; USB EHCI 0
(defconstant +prio-ohci-1+     #x34)    ; USB OHCI 1
(defconstant +prio-ehci-1+     #x38)    ; USB EHCI 1
(defconstant +prio-xma+        #x40)    ; XMA audio decoder
(defconstant +prio-audio+      #x44)    ; Audio controller
(defconstant +prio-enet+       #x4C)    ; Fast Ethernet
(defconstant +prio-xps+        #x54)    ; XPS
(defconstant +prio-graphics+   #x58)    ; Xenos GPU
(defconstant +prio-profiler+   #x60)    ; Profiler
(defconstant +prio-biu+        #x64)    ; Bus Interface Unit
(defconstant +prio-ioc+        #x68)    ; I/O Controller
(defconstant +prio-fsb+        #x6C)    ; Front-Side Bus
(defconstant +prio-ipi-2+      #x70)
(defconstant +prio-clock+      #x74)
(defconstant +prio-ipi-1+      #x78)
(defconstant +prio-none+       #x7C)

(declaim (type (simple-array u32 (6)) *iic-pending* *iic-task-pri* *iic-whoami* *iic-mask* *iic-sp*)
         (type (simple-array u8 (96)) *iic-pri-stack*)
         (type u64 *iic-raised* *iic-acked* *iic-ipis*))
;; Bit (prio >> 2) in *iic-pending*[tid] is 1 when priority PRIO is pending on thread TID.
(defparameter *iic-pending*   (make-array 6 :element-type 'u32 :initial-element 0))
(defparameter *iic-task-pri*  (make-array 6 :element-type 'u32 :initial-element #x7C))
(defparameter *iic-whoami*    (make-array 6 :element-type 'u32 :initial-element 0))
(defparameter *iic-mask*      (make-array 6 :element-type 'u32 :initial-element 0))
(defparameter *iic-sp*        (make-array 6 :element-type 'u32 :initial-element 0))
(defparameter *iic-pri-stack* (make-array 96 :element-type 'u8 :initial-element #x7C)) ; 6 threads x 16 deep
(defparameter *iic-raised*    0)
(defparameter *iic-acked*     0)
(defparameter *iic-ipis*      0)

(defun iic-prio-bit (prio)
  (declare (type u32 prio))
  (let ((idx (logand (ash prio -2) 31)))
    (declare (type u32 idx))
    (if (and (> idx 0) (< idx 31)) (ash 1 idx) 0)))

(defun iic-raise (cpu-mask prio)
  "Assert interrupt priority PRIO on every thread whose bit is set in CPU-MASK (bits 0..5)."
  (declare (type u32 cpu-mask prio))
  (let ((bit (iic-prio-bit prio)))
    (declare (type u32 bit))
    (when (/= bit 0)
      (dotimes (t-id 6)
        (when (logbitp t-id cpu-mask)
          (setf (aref *iic-pending* t-id) (logior (aref *iic-pending* t-id) bit))
          (setq *iic-raised* (wrap 64 (+ *iic-raised* 1)))))))
  nil)

(defun iic-clear (cpu-mask prio)
  "Deassert interrupt priority PRIO on every thread in CPU-MASK."
  (declare (type u32 cpu-mask prio))
  (let ((bit (iic-prio-bit prio)))
    (declare (type u32 bit))
    (when (/= bit 0)
      (dotimes (t-id 6)
        (when (logbitp t-id cpu-mask)
          (setf (aref *iic-pending* t-id) (logand (aref *iic-pending* t-id) (lognot bit)))))))
  nil)

(defun iic-highest (tid)
  "Highest pending priority strictly above *iic-task-pri*[TID], or +PRIO-NONE+ (0x7C)."
  (declare (type u32 tid))
  (let ((pend (aref *iic-pending* tid))
        (cur (aref *iic-task-pri* tid))
        (best +prio-none+))
    (declare (type u32 pend cur best))
    (when (/= pend 0)
      (let ((idx 30))
        (declare (type u32 idx))
        (loop
          (when (= idx 0) (return))
          (let ((p (ash idx 2)))
            (declare (type u32 p))
            (when (<= p cur) (return))
            (when (logbitp idx pend)
              (setq best p)
              (return)))
          (setq idx (- idx 1)))))
    best))

(defun iic-signal (tid)
  "1 while thread TID has an unmasked pending interrupt above CPU_CURRENT_TASK_PRI, else 0."
  (declare (type u32 tid))
  (if (< (iic-highest tid) +prio-none+) 1 0))

(defun iic-push-pri (tid prio)
  (declare (type u32 tid prio))
  (let ((sp (aref *iic-sp* tid)))
    (declare (type u32 sp))
    (when (< sp 16)
      (setf (aref *iic-pri-stack* (+ (* tid 16) sp)) (wrap 8 (aref *iic-task-pri* tid)))
      (setf (aref *iic-sp* tid) (+ sp 1))))
  (setf (aref *iic-task-pri* tid) (logand prio #x7C))
  nil)

(defun iic-pop-pri (tid)
  (declare (type u32 tid))
  (let ((sp (aref *iic-sp* tid)))
    (declare (type u32 sp))
    (if (> sp 0)
        (let ((nsp (- sp 1)))
          (declare (type u32 nsp))
          (setf (aref *iic-sp* tid) nsp
                (aref *iic-task-pri* tid) (aref *iic-pri-stack* (+ (* tid 16) nsp))))
        (setf (aref *iic-task-pri* tid) 0)))
  nil)

(defun iic-ack (tid update-pri)
  "Acknowledge highest eligible pending interrupt on thread TID; optionally raise task priority."
  (declare (type u32 tid update-pri))
  (let ((p (iic-highest tid)))
    (declare (type u32 p))
    (when (< p +prio-none+)
      (let ((bit (iic-prio-bit p)))
        (declare (type u32 bit))
        (setf (aref *iic-pending* tid) (logand (aref *iic-pending* tid) (lognot bit)))
        (when (= update-pri 1) (iic-push-pri tid p))
        (setq *iic-acked* (wrap 64 (+ *iic-acked* 1)))))
    p))

(defun iic-dispatch-ipi (val)
  "Decode CPU_IPI_DISPATCH write: bits 21:16 target CPU mask, bits 7:0 interrupt priority."
  (declare (type u64 val))
  (let ((mask (wrap 32 (logand (ash val -16) #x3F)))
        (prio (wrap 32 (logand val #x7C))))
    (declare (type u32 mask prio))
    (when (= prio 0) (setq prio +prio-ipi-1+))
    (setq *iic-ipis* (wrap 64 (+ *iic-ipis* 1)))
    (iic-raise mask prio))
  nil)

;;; ---- Register table (6 threads x 4 KiB bank in 32 KiB window) -----------------------------

(defdevice x360-iic :size #x8000 :width 64 :order :be)
(defdevreg x360-iic whoami   (#x00 :count 6 :stride #x1000) :place (aref *iic-whoami* i) :keep #x3F)
(defdevreg x360-iic task-pri (#x08 :count 6 :stride #x1000) :place (aref *iic-task-pri* i) :keep #x7C)
(defdevreg x360-iic ipi0     (#x10 :count 6 :stride #x1000) :access :wo :write ((iic-dispatch-ipi v)))
(defdevreg x360-iic ipi1     (#x18 :count 6 :stride #x1000) :access :wo :write ((iic-dispatch-ipi v)))
(defdevreg x360-iic int-mask (#x20 :count 6 :stride #x1000) :place (aref *iic-mask* i) :keep #xFFFFFFFF)
(defdevreg x360-iic ack      (#x50 :count 6 :stride #x1000) :access :ro :read (iic-ack i 0) :read-acts t)
(defdevreg x360-iic ack-pri  (#x58 :count 6 :stride #x1000) :access :ro :read (iic-ack i 1) :read-acts t)
(defdevreg x360-iic eoi      (#x60 :count 6 :stride #x1000) :access :wo :write ((iic-pop-pri i)))
(defdevreg x360-iic eoi-pri  (#x68 :count 6 :stride #x1000) :access :wo
  :write ((setf (aref *iic-sp* i) 0
                (aref *iic-task-pri* i) (wrap 32 (logand v #x7C)))))
(defdevreg x360-iic mcack    (#x70 :count 6 :stride #x1000) :access :ro :read (iic-ack i 0) :read-acts t)

(define-device-access x360-iic :read iic-word-read :write iic-word-write :reset iic-regs-reset)

(defun iic-reset ()
  (iic-regs-reset)
  (dotimes (k 6)
    (setf (aref *iic-pending* k) 0
          (aref *iic-task-pri* k) +prio-none+
          (aref *iic-whoami* k) (ash 1 k)
          (aref *iic-mask* k) 0
          (aref *iic-sp* k) 0))
  (dotimes (k 96) (setf (aref *iic-pri-stack* k) +prio-none+))
  (setq *iic-raised* 0 *iic-acked* 0 *iic-ipis* 0)
  nil)

(defun iic-read (off bytes)
  (declare (type u64 off) (type u32 bytes))
  (let* ((o (wrap 32 (logand off #x7FFF)))
         (w (iic-word-read (logand o #xFFFFFFF8))))
    (declare (type u32 o) (type u64 w))
    (case bytes
      (8 w)
      (4 (if (= (logand o 4) 0) (wrap 32 (ash w -32)) (wrap 32 w)))
      (2 (wrap 16 (ash w (- (* 8 (- 6 (logand o 6)))))))
      (t (wrap 8 (ash w (- (* 8 (- 7 (logand o 7))))))))))

(defun iic-write (off bytes v)
  (declare (type u64 off v) (type u32 bytes))
  (let* ((o (wrap 32 (logand off #x7FFF)))
         (aligned (logand o #xFFFFFFF8))
         (reg (logand aligned #xFFF))
         ;; Only RMW non-destructive RW registers; WO/ack registers merge against 0 to avoid triggering read-acts
         (old (if (or (= reg #x00) (= reg #x08) (= reg #x20)) (iic-word-read aligned) 0)))
    (declare (type u32 o aligned reg) (type u64 old))
    (iic-word-write aligned (mmio-be64-merge old o bytes v)))
  nil)

(defun say-iic ()
  (say 1 "x360: iic: raised " (udec *iic-raised*) " acked " (udec *iic-acked*)
       " ipis " (udec *iic-ipis*)
       " t0-pri " (hex (aref *iic-task-pri* 0) 2)
       " t0-pend " (hex (aref *iic-pending* 0) 8))
  nil)
