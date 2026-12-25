;;;; board.lisp - m68k Virt physical bus, 6x Goldfish PIC, Goldfish TTY/RTC, VirtIO-MMIO and bootinfo.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Platform addresses, 6x Goldfish PIC mapping (IPL 1..6) and bootinfo tags follow
;;;; QEMU's hw/m68k/virt.c *(unverified)* [QEMU].

(in-package :sys.virt.m68k)

(defconstant +stop-none+ 0)
(defconstant +stop-exit+ 1)
(defconstant +stop-fault+ 2)
(defconstant +stop-reset+ 3)

(defconstant +elf-magic-be+ #x7F454C46)
(defconstant +em-68k+ 4)

;; Linux/m68k bootinfo tags (*(unverified)* [QEMU] hw/m68k/bootinfo.h)
(defconstant +bi-last+             #x0000)
(defconstant +bi-machtype+         #x0001)
(defconstant +bi-cputype+          #x0002)
(defconstant +bi-fputype+          #x0003)
(defconstant +bi-mmutype+          #x0004)
(defconstant +bi-memchunk+         #x0005)
(defconstant +bi-virt-qemu-ver+    #x8000)
(defconstant +bi-virt-gf-pic-base+ #x8001)
(defconstant +bi-virt-gf-rtc-base+ #x8002)
(defconstant +bi-virt-gf-tty-base+ #x8003)
(defconstant +bi-virt-ctrl-base+   #x8004)
(defconstant +bi-virt-virtio-base+ #x8005)
(defconstant +mach-virt+           13)

(declaim (type m68k *cpu*)
         (type goldfish-rtc *rtc*)
         (type blk *blk0*)
         (type virtblk *vblk*)
         (type virtrng *vrng*)
         (type (simple-array u32 (6)) *pic-pending* *pic-enabled*)
         (type u32 *ram-size* *entry* *bi-addr* *exit-status*
                   *tty-data-ptr* *tty-data-len* *tty-int-en*)
         (type u64 *insns* *cycles* *ticks*)
         (type u8 *stop-why* *disk-present*))

(defvar *cpu* (make-m68k))
(defvar *rtc* (make-goldfish-rtc))
(defvar *blk0* (make-blk))
(defvar *vblk* (make-virtblk))
(defvar *vrng* (make-virtrng))

(defvar *pic-pending* (make-array 6 :element-type 'u32 :initial-element 0))
(defvar *pic-enabled* (make-array 6 :element-type 'u32 :initial-element 0))

(defparameter *ram-size* #x08000000)
(defparameter *entry* #x00001000)
(defparameter *bi-addr* #x00000000)
(defparameter *exit-status* 0)
(defparameter *insns* 0)
(defparameter *cycles* 0)
(defparameter *ticks* 0)
(defparameter *stop-why* +stop-none+)
(defparameter *disk-present* 0)
(defparameter *tty-data-ptr* 0)
(defparameter *tty-data-len* 0)
(defparameter *tty-int-en* 0)

;;; ---- 6x Goldfish PIC (levels 1..6) -------------------------------------------------------------

(defun gf-pic-update-ipl ()
  "Drive MC68040 IPL from highest active Goldfish PIC (0..5 -> IPL 1..6)."
  (let ((ipl 0))
    (declare (type u8 ipl))
    (dotimes (i 6)
      (when (/= (logand (aref *pic-pending* i) (aref *pic-enabled* i)) 0)
        (setq ipl (+ i 1))))
    (setf (m68k-irq *cpu*) ipl
          (m68k-ivec *cpu*) +ivec-autovector+))
  nil)

(defun gf-pic-set-irq (pic src level)
  (declare (type u32 pic src level))
  (when (and (< pic 6) (< src 32))
    (if (/= level 0)
        (setf (aref *pic-pending* pic) (logior (aref *pic-pending* pic) (ash 1 src)))
        (setf (aref *pic-pending* pic) (logandc2 (aref *pic-pending* pic) (ash 1 src))))
    (gf-pic-update-ipl))
  nil)

(defun gf-pic-count (x)
  (declare (type u32 x))
  (let ((n 0) (v x))
    (declare (type u32 n v))
    (loop while (/= v 0)
          do (setq v (logand v (wrap 32 (- v 1))) n (+ n 1)))
    n))

(defun gf-pic-read32 (pic off)
  (declare (type u32 pic off))
  (let ((act (logand (aref *pic-pending* pic) (aref *pic-enabled* pic))))
    (declare (type u32 act))
    (case off
      (#x00 (gf-pic-count act))        ; STATUS: count of pending enabled IRQs
      (#x04 (if (= act 0) 0 (ctz 32 act))) ; NUMBER: lowest pending IRQ index
      (#x08 0)
      (#x0C (aref *pic-enabled* pic))
      (#x10 (aref *pic-enabled* pic))
      (t 0))))

(defun gf-pic-write32 (pic off val)
  (declare (type u32 pic off val))
  (case off
    (#x08 (setf (aref *pic-enabled* pic) 0))                     ; DISABLE_ALL
    (#x0C (setf (aref *pic-enabled* pic) (logandc2 (aref *pic-enabled* pic) val))) ; DISABLE
    (#x10 (setf (aref *pic-enabled* pic) (logior (aref *pic-enabled* pic) val)))   ; ENABLE
    (t nil))
  (gf-pic-update-ipl)
  nil)

(defun m68k-sync-irqs ()
  (gf-pic-set-irq 5 0 (if (goldfish-rtc-irq-p *rtc*) 1 0))
  (gf-pic-set-irq 0 0 (if (/= (vo-irq *vblk*) 0) 1 0))
  (gf-pic-set-irq 0 1 (if (/= (vo-irq *vrng*) 0) 1 0))
  nil)

;;; ---- VirtIO DMA & signal hooks -----------------------------------------------------------------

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

(defun dev.bus.virtio:vio-signal (d)
  (declare (type vio d) (ignore d))
  (m68k-sync-irqs)
  nil)

;;; ---- Goldfish TTY (big-endian) & VirtCtrl ------------------------------------------------------

(defun gf-tty-read32 (off)
  (declare (type u32 off))
  (case off
    (#x04 0)                ; BYTES_READY
    (#x10 *tty-data-ptr*)
    (#x14 *tty-data-len*)
    (#x20 1)                ; VERSION
    (t 0)))

(defun gf-tty-write32 (off val)
  (declare (type u32 off val))
  (case off
    (#x00 (host-write-char (logand val #xFF))) ; PUT_CHAR
    (#x08                                      ; CMD
     (case val
       (0 (setq *tty-int-en* 0))               ; CMD_INT_DISABLE
       (1 (setq *tty-int-en* 1))               ; CMD_INT_ENABLE
       (2                                      ; CMD_WRITE_BUFFER
        (let ((ptr *tty-data-ptr*) (len (min *tty-data-len* 4096)))
          (declare (type u32 ptr len))
          (dotimes (i len)
            (when (< (+ ptr i) *ram-size*)
              (host-write-char (mem-read 8 (wrap 32 (+ ptr i))))))))
       (t nil)))
    (#x10 (setq *tty-data-ptr* val))
    (#x14 (setq *tty-data-len* val))
    (t nil))
  nil)

(defun virt-ctrl-read32 (off)
  (declare (type u32 off))
  (if (= off 0) 3 0)) ; features: bit 0 reset, bit 1 halt

(defun virt-ctrl-write32 (off val)
  (declare (type u32 off val))
  (when (= off 4)
    (cond ((= val 1) (say 1 "virt-m68k: VirtCtrl reset") (setq *stop-why* +stop-reset+))
          ((= val 2) (say 1 "virt-m68k: VirtCtrl halt") (setq *exit-status* 0 *stop-why* +stop-exit+))))
  nil)

;;; ---- VirtIO-MMIO slots (128 slots, stride 0x200) -----------------------------------------------

(defun m68k-virtio-read32 (slot off mask)
  (declare (type u32 slot off mask))
  (let ((w (case slot
             (0 (vio-mmio-read *vblk* off mask))
             (1 (vio-mmio-read *vrng* off mask))
             (t (if (= off 0) +vio-mmio-magic+ (if (= off 4) 2 0))))))
    (bswap 32 w)))

(defun m68k-virtio-write32 (slot off val mask)
  (declare (type u32 slot off val mask))
  (let ((lv (bswap 32 val)))
    (declare (type u32 lv))
    (case slot
      (0 (let ((ev (vio-mmio-write *vblk* off lv mask)))
           (when (/= ev +vio-ev-none+) (virtblk-event *vblk* ev))))
      (1 (let ((ev (vio-mmio-write *vrng* off lv mask)))
           (when (/= ev +vio-ev-none+) (virtrng-event *vrng* ev))))
      (t nil)))
  (m68k-sync-irqs)
  nil)

;;; ---- MC68040 Bus (big-endian) ------------------------------------------------------------------

(defun m68k-mmio-read32 (a)
  (declare (type u32 a))
  (with-machine-model (virt_m68k)
    (let ((picb (model-value :gf-pic-base))
          (picn (model-value :gf-pic-count))
          (pics (model-value :gf-pic-stride))
          (rtcb (model-value :gf-rtc-base))
          (ttyb (model-value :gf-tty-base))
          (ctrl (model-value :ctrl-base))
          (vb (model-value :virtio-base))
          (vstr (model-value :virtio-stride))
          (vcnt (model-value :virtio-count)))
      (declare (type u32 picb picn pics rtcb ttyb ctrl vb vstr vcnt))
      (cond
        ((and (>= a picb) (< a (+ picb (* picn pics))))
         (let* ((rel (- a picb))
                (idx (floor rel pics))
                (off (mod rel pics)))
           (gf-pic-read32 idx off)))
        ((and (>= a rtcb) (< a (+ rtcb #x1000)))
         (goldfish-rtc-read *rtc* (- a rtcb)))
        ((and (>= a ttyb) (< a (+ ttyb #x1000)))
         (gf-tty-read32 (- a ttyb)))
        ((and (>= a ctrl) (< a (+ ctrl #x1000)))
         (virt-ctrl-read32 (- a ctrl)))
        ((and (>= a vb) (< a (+ vb (* vcnt vstr))))
         (let* ((rel (- a vb))
                (slot (floor rel vstr))
                (off (mod rel vstr)))
           (m68k-virtio-read32 slot off #xFFFFFFFF)))
        (t 0)))))

(defun m68k-mmio-write32 (a val)
  (declare (type u32 a val))
  (with-machine-model (virt_m68k)
    (let ((picb (model-value :gf-pic-base))
          (picn (model-value :gf-pic-count))
          (pics (model-value :gf-pic-stride))
          (rtcb (model-value :gf-rtc-base))
          (ttyb (model-value :gf-tty-base))
          (ctrl (model-value :ctrl-base))
          (vb (model-value :virtio-base))
          (vstr (model-value :virtio-stride))
          (vcnt (model-value :virtio-count)))
      (declare (type u32 picb picn pics rtcb ttyb ctrl vb vstr vcnt))
      (cond
        ((and (>= a picb) (< a (+ picb (* picn pics))))
         (let* ((rel (- a picb))
                (idx (floor rel pics))
                (off (mod rel pics)))
           (gf-pic-write32 idx off val)))
        ((and (>= a rtcb) (< a (+ rtcb #x1000)))
         (goldfish-rtc-write *rtc* (- a rtcb) val #xFFFFFFFF)
         (m68k-sync-irqs))
        ((and (>= a ttyb) (< a (+ ttyb #x1000)))
         (gf-tty-write32 (- a ttyb) val))
        ((and (>= a ctrl) (< a (+ ctrl #x1000)))
         (virt-ctrl-write32 (- a ctrl) val))
        ((and (>= a vb) (< a (+ vb (* vcnt vstr))))
         (let* ((rel (- a vb))
                (slot (floor rel vstr))
                (off (mod rel vstr)))
           (m68k-virtio-write32 slot off val #xFFFFFFFF)))
        (t nil))))
  nil)

(defun isa.m68k:m68k-bus-read8 (a)
  (declare (type u32 a))
  (if (< a *ram-size*)
      (mem-read 8 a)
      (ldb (byte 8 (* 8 (- 3 (logand a 3)))) (m68k-mmio-read32 (logand a #xFFFFFFFC)))))

(defun isa.m68k:m68k-bus-read16 (a)
  (declare (type u32 a))
  (if (< (+ a 1) *ram-size*)
      (mem-read 16 a :be)
      (ldb (byte 16 (* 8 (- 2 (logand a 2)))) (m68k-mmio-read32 (logand a #xFFFFFFFC)))))

(defun isa.m68k:m68k-bus-read32 (a)
  (declare (type u32 a))
  (if (< (+ a 3) *ram-size*)
      (mem-read 32 a :be)
      (m68k-mmio-read32 a)))

(defun isa.m68k:m68k-bus-write8 (a v)
  (declare (type u32 a) (type u8 v))
  (if (< a *ram-size*)
      (mem-write 8 a v)
      (m68k-mmio-write32 (logand a #xFFFFFFFC) (ash v (* 8 (- 3 (logand a 3))))))
  nil)

(defun isa.m68k:m68k-bus-write16 (a v)
  (declare (type u32 a) (type u16 v))
  (if (< (+ a 1) *ram-size*)
      (mem-write 16 a v :be)
      (m68k-mmio-write32 (logand a #xFFFFFFFC) (ash v (* 8 (- 2 (logand a 2))))))
  nil)

(defun isa.m68k:m68k-bus-write32 (a v)
  (declare (type u32 a v))
  (if (< (+ a 3) *ram-size*)
      (mem-write 32 a v :be)
      (m68k-mmio-write32 a v))
  nil)

(defun isa.m68k:m68k-bus-peek16 (a)
  (declare (type u32 a))
  (if (< (+ a 1) *ram-size*) (mem-read 16 a :be) 0))

(defun isa.m68k:m68k-bus-iack (level ivec)
  (declare (type (unsigned-byte 8) level) (type (unsigned-byte 16) ivec) (ignore level))
  ivec)

;;; ---- Linux/m68k bootinfo & ELF32/raw loader ----------------------------------------------------

(defun bi-put-u32 (p tag val)
  (declare (type u32 p tag val))
  (mem-write 16 p tag :be)
  (mem-write 16 (+ p 2) 8 :be)
  (mem-write 32 (+ p 4) val :be)
  (+ p 8))

(defun bi-put-pair (p tag a b)
  (declare (type u32 p tag a b))
  (mem-write 16 p tag :be)
  (mem-write 16 (+ p 2) 12 :be)
  (mem-write 32 (+ p 4) a :be)
  (mem-write 32 (+ p 8) b :be)
  (+ p 12))

(defun m68k-write-bootinfo (addr)
  "Write Linux/m68k bootinfo records at ADDR."
  (declare (type u32 addr))
  (let ((p addr))
    (declare (type u32 p))
    (with-machine-model (virt_m68k)
      (setq p (bi-put-u32 p +bi-machtype+ +mach-virt+))
      (setq p (bi-put-u32 p +bi-cputype+ 4))    ; CPU_68040
      (setq p (bi-put-u32 p +bi-fputype+ 4))    ; FPU_68040
      (setq p (bi-put-u32 p +bi-mmutype+ 4))    ; MMU_68040
      (setq p (bi-put-pair p +bi-memchunk+ 0 *ram-size*))
      (setq p (bi-put-u32 p +bi-virt-qemu-ver+ #x00090000))
      (setq p (bi-put-pair p +bi-virt-gf-pic-base+ (model-value :gf-pic-base) 1))
      (setq p (bi-put-pair p +bi-virt-gf-rtc-base+ (model-value :gf-rtc-base) 6))
      (setq p (bi-put-pair p +bi-virt-gf-tty-base+ (model-value :gf-tty-base) 1))
      (setq p (bi-put-pair p +bi-virt-ctrl-base+ (model-value :ctrl-base) 1))
      (setq p (bi-put-pair p +bi-virt-virtio-base+ (model-value :virtio-base) 1))
      (mem-write 16 p +bi-last+ :be)
      (mem-write 16 (+ p 2) 4 :be)))
  nil)

(defun m68k-virt-load-image (path-ea path-len)
  "Load a big-endian ELF32 (EM_68K) or raw binary image into RAM -> fmt-*."
  (declare (type u32 path-ea path-len))
  (let ((h (host-file-open path-ea path-len)))
    (declare (type s32 h))
    (when (< h 0) (say 0 "virt-m68k: cannot open image") (return-from m68k-virt-load-image fmt-e-io))
    (let ((sz (host-file-size h)))
      (declare (type s64 sz))
      (when (or (<= sz 0) (> sz #x04000000)) (host-file-close h) (return-from m68k-virt-load-image fmt-e-io))
      (let ((src (stage-alloc (wrap 32 sz))))
        (when (/= (host-file-read h 0 src (wrap 32 sz)) sz) (host-file-close h) (return-from m68k-virt-load-image fmt-e-io))
        (host-file-close h)
        (let ((u32sz (wrap 32 sz)) (hi #x00001000))
          (declare (type u32 u32sz hi))
          (if (and (>= u32sz 52) (= (mem-read 32 src :be) +elf-magic-be+) (= (mem-read 16 (+ src 18) :be) +em-68k+))
              (let ((phoff (mem-read 32 (+ src 28) :be))
                    (phent (mem-read 16 (+ src 42) :be))
                    (phnum (mem-read 16 (+ src 44) :be)))
                (dotimes (i phnum)
                  (let ((ph (+ src phoff (* i phent))))
                    (when (= (mem-read 32 ph :be) 1)
                      (let ((off (mem-read 32 (+ ph 4) :be))
                            (pa (mem-read 32 (+ ph 12) :be))
                            (fsz (mem-read 32 (+ ph 16) :be))
                            (msz (mem-read 32 (+ ph 20) :be)))
                        (when (and (> msz 0) (<= (+ off fsz) u32sz) (<= (+ pa msz) *ram-size*))
                          (guest-move pa (+ src off) fsz)
                          (guest-zero (+ pa fsz) (- msz fsz))
                          (when (> (+ pa msz) hi) (setq hi (+ pa msz))))))))
                (setq *entry* (mem-read 32 (+ src 24) :be)))
              (progn
                (guest-move #x00001000 src u32sz)
                (setq *entry* #x00001000 hi (+ #x00001000 u32sz))))
          (setq *bi-addr* (logand (+ hi #xFFF) #xFFFFF000))
          (m68k-write-bootinfo *bi-addr*)
          fmt-ok)))))

(defun m68k-virt-attach-disk (path-ea path-len)
  (declare (type u32 path-ea path-len))
  (when (= (blk-open *blk0* path-ea path-len 512) 0) (return-from m68k-virt-attach-disk fmt-e-io))
  (setq *disk-present* 1)
  (virtblk-attach *vblk* *blk0*)
  fmt-ok)

(defun m68k-virt-reset ()
  (dotimes (i 6) (setf (aref *pic-pending* i) 0 (aref *pic-enabled* i) 0))
  (goldfish-rtc-reset *rtc*)
  (virtblk-setup *vblk* +vio-rev-12+)
  (vio-mmio-init *vblk* 2)
  (vio-memory *vblk* 0 *ram-size*)
  (when (= *disk-present* 1) (virtblk-attach *vblk* *blk0*))
  (virtrng-setup *vrng* +vio-rev-12+)
  (vio-mmio-init *vrng* 2)
  (vio-memory *vrng* 0 *ram-size*)
  (setq *tty-data-ptr* 0 *tty-data-len* 0 *tty-int-en* 0
        *stop-why* +stop-none+ *exit-status* 0)
  nil)

(defun m68k-virt-peek32 (addr)
  (declare (type u32 addr))
  (if (< (+ addr 3) *ram-size*) (mem-read 32 addr :be) 0))
