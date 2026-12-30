;;;; board.lisp - the LoongArch virt board: the physical map, the IOCSR space, the interrupt wiring, PCIe.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; From [QEMU] (hw/loongarch/virt.c, hw/intc/loongson_ipi_common.c, hw/intc/loongarch_pch_msi.c, hw/pci-host/gpex.c);
;;;; the addresses are the model's (model/virt.lisp). The processor reaches all of it through the physical memory of a
;;;; system build (LA-PHYS-READn, LA-PHYS-WRITEn) and the IOCSR hooks (LA-IOCSR-READ, LA-IOCSR-WRITE), which are defined
;;;; here again.
;;;;
;;;; The flat memory holds RAM at the guest's own addresses, and at the flashes' addresses their contents.
;;;;
;;;; An interrupt goes from its source to the PCH-PIC, from there as a vector of the same number (or the one that the
;;;; guest chose) to the extended controller, whose lines 0 to 7 are the core's interrupts 2 to 9. A message goes to the
;;;; extended controller by the vector that it carries. The IPI is the core's interrupt 12. SETTLE carries all that on
;;;; after each access.
;;;;
;;;; An address that nothing answers is the ISA's LA-PHYS-ERROR (ADEM), but in PCI's windows, which read all ones.

(in-package :sys.virt.loong)

(defconstant +stop-none+ 0)
(defconstant +stop-exit+ 1)
(defconstant +stop-reset+ 2)

(defconstant +slot-blk+ 1)
(defconstant +slot-rng+ 2)
(defconstant +ones+ #xFFFFFFFF)

(defmacro at (key)
  "the value of KEY in the board's model"
  `(with-machine-model (virt_loong) (model-value ,key)))

(declaim (type loongarch *cpu*)
         (type uart *uart0* *uart1* *uart2* *uart3*)
         (type eiointc *eio*) (type pchpic *pic*) (type laipi *ipi*)
         (type ls7artc *rtc*) (type ged *ged*) (type fwcfg *fwcfg*)
         (type pflash *flash0* *flash1*)
         (type pci-cfg *bridge*)
         (type blk *blk0*) (type virtblk *vblk*) (type virtrng *vrng*)
         (type u64 *ram-size* *insns* *cycles* *rtc-epoch*)
         (type u32 *exit-status* *sources* *cpu-lines* *blk-event* *rng-event* *dma-high*
                   *input-ea* *input-size* *input-at*)
         (type u8 *stop-why* *disk-present*))

(defvar *cpu* (make-loongarch))
(defvar *uart0* (make-uart :console 1))
(defvar *uart1* (make-uart))
(defvar *uart2* (make-uart))
(defvar *uart3* (make-uart))
(defvar *eio* (make-eiointc))
(defvar *pic* (make-pchpic))
(defvar *ipi* (make-laipi))
(defvar *rtc* (make-ls7artc))
(defvar *ged* (make-ged))
(defvar *fwcfg* (make-fwcfg))
(defvar *flash0* (make-pflash))
(defvar *flash1* (make-pflash))
(defvar *bridge* (make-pci-cfg))
(defvar *blk0* (make-blk))
(defvar *vblk* (make-virtblk))
(defvar *vrng* (make-virtrng))

(defparameter *ram-size* #x40000000)
(defparameter *insns* 0)
(defparameter *cycles* 0)                ; of the core's constant timer, 100 MHz
(defparameter *rtc-epoch* 1767225600)    ; the time at the start, seconds since 1970
(defparameter *exit-status* 0)
(defparameter *stop-why* +stop-none+)
(defparameter *disk-present* 0)
(defparameter *sources* 0)               ; the levels last given to the PCH-PIC, a bit an input
(defparameter *cpu-lines* 0)             ; those last given to the core: bits 7:0 the EIOINTC's, 8 the IPI
(defparameter *blk-event* 0)             ; what a virtio device left to do in the next turn
(defparameter *rng-event* 0)
(defparameter *input-ea* 0)              ; what the console receives, staged
(defparameter *input-size* 0)
(defparameter *input-at* 0)
(defparameter *dma-high* 0)              ; the high half last written to fw_cfg's DMA register

;;; ---- RAM ----------------------------------------------------------------------------------------

(defun low-size () (the u64 (min *ram-size* (at :low-size))))
(defun high-size () (the u64 (- *ram-size* (low-size))))

(defun ram-p (pa bytes)
  "are the BYTES at PA RAM?"
  (declare (type u64 pa bytes))
  (let ((low (at :low-size)) (high (at :high-base)))
    (declare (type u64 low high))
    (cond ((< pa low) (<= bytes (- (low-size) (min pa (low-size)))))
          ((< pa high) nil)
          (t (and (< (- pa high) (high-size)) (<= bytes (- (high-size) (- pa high))))))))

(defun dev.bus.virtio:vio-dma-read8 (d a)
  (declare (type vio d) (type u64 a) (ignore d))
  (if (ram-p a 1) (mem-read 8 (wrap 32 a)) 0))

(defun dev.bus.virtio:vio-dma-write8 (d a v)
  (declare (type vio d) (type u64 a) (type u8 v) (ignore d))
  (when (ram-p a 1) (mem-write 8 (wrap 32 a) v))
  nil)

(defun dev.bus.virtio:vio-signal (d)
  "the levels and the messages are taken by SETTLE, which follows every access"
  (declare (type vio d) (ignore d))
  nil)

;;; ---- time ---------------------------------------------------------------------------------------

(defun rtc-ticks ()
  "the time in the RTC's ticks of 32768 Hz: 128 of them are 390625 of the timer's"
  (the u64 (+ (* *rtc-epoch* 32768) (floor (* *cycles* 128) 390625))))

(defun rtc-sync () (ls7artc-set-now *rtc* (rtc-ticks)) nil)

;;; ---- interrupts ----------------------------------------------------------------------------------

(defun drive (irq level)
  "the PCH-PIC's input IRQ at LEVEL"
  (declare (type u32 irq level))
  (setq *sources* (dpb level (byte 1 irq) *sources*))
  (pchpic-set-irq *pic* irq level)
  nil)

(defun source (irq level)
  "as DRIVE, when the level is another than before"
  (declare (type u32 irq level))
  (when (/= (ldb (byte 1 irq) *sources*) level) (drive irq level))
  nil)

(defun send-message (v)
  "a write of V to the MSI register raises the vector that it carries, from 32 up"
  (declare (type u32 v))
  (let ((vector (logand v #xFF)))
    (declare (type u32 vector))
    (when (>= vector (at :msi-first)) (eiointc-set-irq *eio* vector 1)))
  nil)

(defun take-messages ()
  "the messages of the PCI functions"
  (let ((n (pci-msg-count)))
    (declare (type u32 n))
    (when (> n 0)
      (dotimes (i n)
        (when (= (pci-msg-address i) (at :msi-base)) (send-message (pci-msg-data i))))
      (pci-msg-consume n)))
  nil)

(defun settle ()
  "every level and message carried on to the core"
  (source (at :rtc-irq) (logand (dev-irq *rtc*) 1))
  ;; INTA# of slot N is the PIC's input 16 + N mod 4 (gpex's swizzle)
  (source (+ (at :pci-irq) +slot-blk+) (pci-irq-line (vio-pci-irq *vblk*)))
  (source (+ (at :pci-irq) +slot-rng+) (pci-irq-line (vio-pci-irq *vrng*)))
  (take-messages)
  (let ((down (pchpic-take-lowered *pic*)) (up (pchpic-take-raised *pic*)))
    (declare (type u32 down up))
    (when (/= (logior down up) 0)
      (dotimes (v 32)
        (when (logbitp v down) (eiointc-set-irq *eio* v 0))
        (when (logbitp v up) (eiointc-set-irq *eio* v 1)))))
  (let ((lines (logior (logand (dev-irq *eio*) #xFF) (ash (logand (dev-irq *ipi*) 1) 8))))
    (declare (type u32 lines))
    (when (/= lines *cpu-lines*)
      (dotimes (k 8) (la-set-irq *cpu* (+ 2 k) (ldb (byte 1 k) lines)))
      (la-set-irq *cpu* 12 (ldb (byte 1 8) lines))
      (setq *cpu-lines* lines)))
  nil)

;;; ---- the IOCSR space -----------------------------------------------------------------------------

(defun iocsr-word (a)
  "the 32-bit word at A, a multiple of 4"
  (declare (type u32 a))
  (cond ((and (>= a #x1000) (< a #x1040)) (laipi-read *ipi* (- a #x1000)))
        ((and (>= a #x1400) (< a #x1D00)) (eiointc-read *eio* (- a #x1400)))
        ;; virt_iocsr_misc_read: the version; MSI, EXTIOI and CSRIPI; "Loongson"; "3A5000"; EXTIOI_EN (bit 48)
        (t (case a
             (#x000 #x11) (#x008 #x1C) (#x010 #x6E6F6F4C) (#x014 #x6E6F7367) (#x020 #x30354133) (#x024 #x3030)
             (#x424 #x10000)
             (t 0)))))

(defun iocsr-word-write (a v mask)
  (declare (type u32 a v mask))
  (cond ((and (>= a #x1000) (< a #x1040)) (laipi-write *ipi* (- a #x1000) v mask))
        ((and (>= a #x1400) (< a #x1D00)) (eiointc-write *eio* (- a #x1400) v mask))
        ((= a #x1040)
         (when (= (laipi-send-core v) 0) (laipi-raise *ipi* (wrap 32 (ash 1 (laipi-send-vector v)))))))
  nil)

(defun iocsr-mail (a v)
  "the mail V to the 32-bit word A of the core that it names; there is core 0"
  (declare (type u32 a) (type u64 v))
  (when (= (laipi-send-core v) 0)
    (let ((w (logand a #xFFFC)))
      (declare (type u32 w))
      (iocsr-word-write w (laipi-send-merge (iocsr-word w) v) +ones+)))
  nil)

(defun isa.loongarch:la-iocsr-read (addr bytes)
  (declare (type u32 addr bytes))
  (let* ((w (logand addr #xFFFFFFFC)) (s (* 8 (logand addr 3)))
         (d (logior (iocsr-word w) (ash (iocsr-word (wrap 32 (+ w 4))) 32))))
    (declare (type u32 w s) (type u64 d))
    (if (= bytes 8) d (logand (ash d (- s)) (- (ash 1 (* 8 bytes)) 1)))))

(defun isa.loongarch:la-iocsr-write (addr bytes v)
  (declare (type u32 addr bytes) (type u64 v))
  (cond ((and (= bytes 8) (= addr #x1048)) (iocsr-mail (+ #x1020 (logand (ldb (byte 32 0) v) #x1C)) v))
        ((and (= bytes 8) (= addr #x1158)) (iocsr-mail (ldb (byte 16 0) v) v))
        ((= bytes 8)
         (iocsr-word-write addr (ldb (byte 32 0) v) +ones+)
         (iocsr-word-write (wrap 32 (+ addr 4)) (ldb (byte 32 32) v) +ones+))
        (t (iocsr-word-write (logand addr #xFFFFFFFC) (wrap 32 (ash (ldb (byte 32 0) v) (* 8 (logand addr 3))))
                             (dev-lane-mask addr bytes))))
  (settle)
  nil)

;;; ---- PCIe: the host bridge in slot 0, virtio functions in 1 and 2 -----------------------------------

(defun slot-there-p (slot)
  (declare (type u32 slot))
  (or (= slot +slot-rng+) (and (= slot +slot-blk+) (= *disk-present* 1))))

(defmacro with-slot ((d slot) &body body)
  "BODY with D the virtio function in SLOT"
  `(if (= ,slot +slot-blk+)
       (let ((,d *vblk*)) ,@body)
       (let ((,d *vrng*)) ,@body)))

(defun virtio-event (slot ev)
  "a virtio device's event acted on; what it leaves is for the next turn"
  (declare (type u32 slot ev))
  (when (/= ev +vio-ev-none+)
    (if (= slot +slot-blk+)
        (setq *blk-event* (virtblk-event *vblk* ev))
        (setq *rng-event* (virtrng-event *vrng* ev))))
  nil)

(defun ecam-read (off)
  "the configuration word at OFF: bus 27:20, device 19:15, function 14:12, register 11:2"
  (declare (type u32 off))
  (let ((slot (ash off -15)) (r (logand off #xFFC)))
    (declare (type u32 slot r))
    (cond ((/= (logand off #x7000) 0) +ones+)
          ((= slot 0) (pci-cfg-read *bridge* r))
          ((slot-there-p slot) (with-slot (d slot) (vio-pci-cfg-read d r)))
          (t +ones+))))

(defun ecam-write (off v mask)
  (declare (type u32 off v mask))
  (let ((slot (ash off -15)) (r (logand off #xFFC)))
    (declare (type u32 slot r))
    (cond ((/= (logand off #x7000) 0) nil)
          ((= slot 0) (pci-cfg-write *bridge* r v mask))
          ((slot-there-p slot) (virtio-event slot (with-slot (d slot) (vio-pci-cfg-write d r v mask))))))
  nil)

(defun pci-find (pa)
  "the slot and BAR that decode PA, slot << 4 | BAR, or 0: BAR 1 (MSI-X) has 4 KiB, BAR 4 16 KiB"
  (declare (type u64 pa))
  (let ((r 0))
    (declare (type u32 r))
    (dotimes (slot 3)
      (when (slot-there-p slot)
        (with-slot (d slot)
          (when (pci-cfg-mem-p (vio-pci-cfg d))
            (let ((b1 (pci-cfg-bar-base (vio-pci-cfg d) 1)) (b4 (pci-cfg-bar-base (vio-pci-cfg d) 4)))
              (declare (type u64 b1 b4))
              (cond ((and (/= b1 0) (>= pa b1) (< (- pa b1) #x1000)) (setq r (logior (ash slot 4) 1)))
                    ((and (/= b4 0) (>= pa b4) (< (- pa b4) #x4000)) (setq r (logior (ash slot 4) 4)))))))))
    r))

(defun pci-bar-offset (pa found)
  (declare (type u64 pa) (type u32 found))
  (let ((slot (ash found -4)))
    (declare (type u32 slot))
    (wrap 32 (- pa (with-slot (d slot) (pci-cfg-bar-base (vio-pci-cfg d) (logand found 15)))))))

(defun pci-mem-read (pa mask)
  "the word at PA, of which the lanes MASK are wanted"
  (declare (type u64 pa) (type u32 mask))
  (let* ((f (pci-find pa)) (slot (ash f -4)))
    (declare (type u32 f slot))
    (if (= f 0)
        +ones+
        (let ((off (logand (pci-bar-offset pa f) #xFFFFFFFC)))
          (declare (type u32 off))
          (with-slot (d slot) (vio-pci-read d (logand f 15) off mask))))))

(defun pci-mem-write (pa v mask)
  (declare (type u64 pa) (type u32 v mask))
  (let* ((f (pci-find pa)) (slot (ash f -4)))
    (declare (type u32 f slot))
    (when (/= f 0)
      (let ((off (logand (pci-bar-offset pa f) #xFFFFFFFC)))
        (declare (type u32 off))
        (virtio-event slot (with-slot (d slot) (vio-pci-write d (logand f 15) off v mask))))))
  nil)

;;; ---- the devices' windows ------------------------------------------------------------------------

(defmacro window-p (pa base size) `(and (>= ,pa (at ,base)) (< (- ,pa (at ,base)) (at ,size))))
(defmacro offset (pa base) `(wrap 32 (- ,pa (at ,base))))

(defmacro with-uart ((u n) &body body)
  `(case ,n
     (0 (let ((,u *uart0*)) ,@body))
     (1 (let ((,u *uart1*)) ,@body))
     (2 (let ((,u *uart2*)) ,@body))
     (t (let ((,u *uart3*)) ,@body))))

(defun uart-of (pa)
  "the UART whose 8 registers hold PA, 4 for none"
  (declare (type u64 pa))
  (if (< pa (at :uart-base))
      4
      (let ((n (ash (- pa (at :uart-base)) -8)) (off (logand (- pa (at :uart-base)) #xFF)))
        (declare (type u64 n off))
        (if (and (< n 4) (< off 8)) (wrap 32 n) 4))))

(defun uart-level (n)
  "UART N's level given to the PIC after each access, whether it moved or not, as QEMU's serial_update_irq does"
  (declare (type u32 n))
  (drive (+ (at :uart-irq) n) (with-uart (u n) (uart-intr u)))
  nil)

(defun fwcfg-bytes (bytes)
  "BYTES read from the data register, the first one lowest"
  (declare (type u32 bytes))
  (let ((v 0))
    (declare (type u32 v))
    (dotimes (k bytes) (setq v (logior v (wrap 32 (ash (fwcfg-data-read *fwcfg*) (* 8 k))))))
    v))

(defun be32 (pa) (declare (type u64 pa)) (bswap 32 (mem-read 32 (wrap 32 pa) :le)))

(defun fwcfg-dma (low)
  "the DMA operation whose structure is at *DMA-HIGH*, LOW: left out when it or what it moves is not in RAM"
  (declare (type u32 low))
  (let ((a (logior (ash (bswap 32 *dma-high*) 32) (bswap 32 low))))
    (declare (type u64 a))
    (if (and (ram-p a 16)
             (or (= (logand (be32 a) 2) 0) (= (be32 (+ a 4)) 0)
                 (ram-p (logior (ash (be32 (+ a 8)) 32) (be32 (+ a 12))) (be32 (+ a 4)))))
        (progn (fwcfg-dma-write *fwcfg* 0 *dma-high*) (fwcfg-dma-write *fwcfg* 1 low))
        (say 0 "virt-loong: a fw_cfg DMA outside RAM, left out: its structure is at " (hex a 16)))
    (setq *dma-high* 0))
  nil)

(defun device-read (pa bytes)
  "1, 2 or 4 BYTES of a device at PA"
  (declare (type u64 pa) (type u32 bytes))
  (let ((lane (* 8 (wrap 32 (logand pa 3)))) (mask (dev-lane-mask pa bytes)) (n (uart-of pa)))
    (declare (type u32 lane mask n))
    (macrolet ((lanes (word) `(ash (logand ,word mask) (- lane))))
      (cond
        ((< n 4)
         (let ((v (with-uart (u n) (uart-read u (logand (offset pa :uart-base) 7)))))
           (declare (type u32 v))
           (uart-level n)
           v))
        ((window-p pa :rtc-base :rtc-size)
         (rtc-sync)
         (if (= bytes 4) (ls7artc-read *rtc* (offset pa :rtc-base)) 0))
        ((and (>= pa (at :ged-base)) (< pa (+ (at :ged-regs) 3)))
         (if (< pa (+ (at :ged-base) 4)) (ged-event-read *ged* (offset pa :ged-base)) 0))
        ((window-p pa :flash0 :flash-size) (pflash-read *flash0* (offset pa :flash0) bytes))
        ((window-p pa :flash1 :flash-size) (pflash-read *flash1* (offset pa :flash1) bytes))
        ((window-p pa :fwcfg-base :fwcfg-size)
         (let ((off (offset pa :fwcfg-base)))
           (declare (type u32 off))
           (cond ((< off 8) (fwcfg-bytes bytes))
                 ((< off 16) 0)
                 (t (lanes (fwcfg-dma-read *fwcfg* (ldb (byte 1 2) off)))))))
        ((window-p pa :ecam-base :ecam-size) (lanes (ecam-read (offset pa :ecam-base))))
        ((window-p pa :pci-mem :pci-mem-size) (lanes (pci-mem-read pa mask)))
        ((window-p pa :pio-base :pio-size) (ash mask (- lane)))
        ((and (>= pa (at :msi-base)) (< (- pa (at :msi-base)) 8)) 0)
        (t (la-phys-error *cpu*) 0)))))

(defun device-write (pa bytes v)
  "1, 2 or 4 BYTES, V, to a device at PA"
  (declare (type u64 pa) (type u32 bytes v))
  (let ((word (wrap 32 (ash v (* 8 (wrap 32 (logand pa 3)))))) (mask (dev-lane-mask pa bytes)) (n (uart-of pa)))
    (declare (type u32 word mask n))
    (cond
      ((< n 4)
       ;; the first UART is the console (:console 1); the others are not connected
       (with-uart (u n) (uart-write u (logand (offset pa :uart-base) 7) (logand v #xFF)))
       (uart-level n))
      ((window-p pa :rtc-base :rtc-size)
       (rtc-sync)
       (when (= bytes 4) (ls7artc-write *rtc* (offset pa :rtc-base) v)))
      ((and (>= pa (at :ged-base)) (< pa (+ (at :ged-regs) 3)))
       (when (>= pa (at :ged-regs))
         (ged-register-write *ged* (offset pa :ged-regs) (logand v #xFF))
         (let ((a (ged-take-action *ged*)))
           (declare (type u32 a))
           (cond ((= a +ged-power-off+) (setq *exit-status* 0 *stop-why* +stop-exit+))
                 ((= a +ged-restart+) (setq *stop-why* +stop-reset+))))))
      ((window-p pa :flash0 :flash-size) (pflash-write *flash0* (offset pa :flash0) bytes v))
      ((window-p pa :flash1 :flash-size) (pflash-write *flash1* (offset pa :flash1) bytes v))
      ((window-p pa :fwcfg-base :fwcfg-size)
       (let ((off (offset pa :fwcfg-base)))
         (declare (type u32 off))
         (cond ((and (= off 8) (= bytes 2)) (fwcfg-select *fwcfg* (bswap 16 (wrap 16 v))))
               ((and (= off 16) (= bytes 4)) (setq *dma-high* v))
               ((and (= off 20) (= bytes 4)) (fwcfg-dma v)))))
      ((window-p pa :ecam-base :ecam-size) (ecam-write (offset pa :ecam-base) word mask))
      ((window-p pa :pci-mem :pci-mem-size) (pci-mem-write pa word mask))
      ((window-p pa :pio-base :pio-size) nil)
      ((and (>= pa (at :msi-base)) (< (- pa (at :msi-base)) 8)) (send-message v))
      (t (la-phys-error *cpu*)))
    nil))

(defun low-bits (bytes)
  "a mask of BYTES bytes, 1 to 8"
  (declare (type u32 bytes))
  (the u64 (if (= bytes 8) #xFFFFFFFFFFFFFFFF (- (ash 1 (* 8 bytes)) 1))))

(defun board-read (pa bytes)
  "1, 2, 4 or 8 BYTES of a device at PA. The PCH-PIC's registers have 64 bits; the rest is reached in words of 32 at
   most"
  (declare (type u64 pa) (type u32 bytes))
  (let ((v 0))
    (declare (type u64 v))
    (cond ((window-p pa :pic-base :pic-size)
           (let ((off (offset pa :pic-base)))
             (declare (type u32 off))
             (setq v (logand (ash (pchpic-read *pic* (logand off #x3F8)) (- (* 8 (logand off 7)))) (low-bits bytes)))))
          ((< bytes 8) (setq v (device-read pa bytes)))
          (t (let* ((low (device-read pa 4)) (high (device-read (+ pa 4) 4)))
               (declare (type u32 low high))
               (setq v (logior low (ash high 32))))))
    (settle)
    v))

(defun board-write (pa bytes v)
  (declare (type u64 pa v) (type u32 bytes))
  (cond ((window-p pa :pic-base :pic-size)
         (let* ((off (offset pa :pic-base)) (s (* 8 (logand off 7))))
           (declare (type u32 off s))
           (pchpic-write *pic* (logand off #x3F8) (wrap 64 (ash v s)) (wrap 64 (ash (low-bits bytes) s)))))
        ((< bytes 8) (device-write pa bytes (ldb (byte 32 0) v)))
        (t (device-write pa 4 (ldb (byte 32 0) v))
           (device-write (+ pa 4) 4 (ldb (byte 32 32) v))))
  (settle)
  nil)

;;; ---- the processor's physical memory ---------------------------------------------------------------

(defmacro define-phys (bits)
  "LA-PHYS-READ and -WRITE of BITS: RAM, else the board"
  (let ((type `(unsigned-byte ,bits)) (bytes (floor bits 8)))
    `(progn
       (defun ,(intern (format nil "LA-PHYS-READ~D" bits) :isa.loongarch) (a)
         (declare (type u64 a))
         (the ,type (if (ram-p a ,bytes) (mem-read ,bits (wrap 32 a) :le) (wrap ,bits (board-read a ,bytes)))))
       (defun ,(intern (format nil "LA-PHYS-WRITE~D" bits) :isa.loongarch) (a v)
         (declare (type u64 a) (type ,type v))
         (if (ram-p a ,bytes) (mem-write ,bits (wrap 32 a) v :le) (board-write a ,bytes v))
         nil))))

(define-phys 8)
(define-phys 16)
(define-phys 32)
(define-phys 64)

(defun la-virt-peek32 (addr)
  "a word of RAM or flash, for a debugger: no device is touched"
  (declare (type u32 addr))
  (if (or (ram-p addr 4) (window-p addr :flash0 :flash-size) (window-p addr :flash1 :flash-size))
      (mem-read 32 addr :le)
      0))

;;; ---- reset -----------------------------------------------------------------------------------------

(defun board-reset ()
  (uart-reset *uart0*) (uart-reset *uart1*) (uart-reset *uart2*) (uart-reset *uart3*)
  (eiointc-reset *eio*)
  (pchpic-reset *pic*)
  (laipi-reset *ipi*)
  (rtc-sync)
  (ls7artc-reset *rtc*)
  (ged-reset *ged*)
  (fwcfg-reset *fwcfg*)
  (pflash-configure *flash0* #x40000 4 2)
  (pflash-configure *flash1* #x40000 4 2)
  (pflash-reset *flash0*)
  (pflash-reset *flash1*)
  (pci-msg-reset)
  ;; gpex-root: Red Hat's 1B36:0008, a host bridge
  (pci-cfg-init *bridge* #x1B36 #x0008 0 #x060000 #x0006)
  (pci-cfg-subsystem *bridge* #x1AF4 #x1100)
  (virtblk-setup *vblk* +vio-rev-12+)
  (virtrng-setup *vrng* +vio-rev-12+)
  (when (= *disk-present* 1) (virtblk-attach *vblk* *blk0*))
  (macrolet ((plug (d slot)
               `(progn (vio-memory ,d 0 (low-size))
                       (when (> (high-size) 0) (vio-memory ,d (at :high-base) (high-size)))
                       (vio-pci-init ,d +vio-pci-modern+)
                       (vio-pci-set-source ,d (ash ,slot 3)))))
    (plug *vblk* +slot-blk+)
    (plug *vrng* +slot-rng+))
  (setq *sources* 0 *cpu-lines* 0 *blk-event* 0 *rng-event* 0 *dma-high* 0
        *stop-why* +stop-none+ *exit-status* 0)
  nil)
