;;;; intc.lisp - Sunplus SPG290 64-source Interrupt Controller (INTC).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Routes up to 64 peripheral interrupt lines (IRQs 0..63) to the S+core7 CPU
;;;; with per-source enable masks, IRQ/FIQ routing, software trigger, W1C clear,
;;;; and priority arbitration. SPU DAC FIFO maps to vector 63 ([MAME]); other
;;;; vector numbers and exact MMIO sub-offsets are marked *(unverified)*.

(in-package :dev.soc.spg290)

(defconstant +spg-irq-none+       #xFFFFFFFF)
(defconstant +spg-irq-ppu-vblank+ 0)         ; PPU vertical blank *(unverified vector)*
(defconstant +spg-irq-ppu-hblank+ 1)         ; PPU line / HBlank *(unverified vector)*
(defconstant +spg-irq-spu-ch+     2)         ; SPU channel event *(unverified vector)*
(defconstant +spg-irq-timer0+     4)         ; Timers 0..5 -> IRQs 4..9 *(unverified)*
(defconstant +spg-irq-dma+        12)        ; APBDMA transfer done *(unverified)*
(defconstant +spg-irq-uart+       14)        ; UART RX/TX *(unverified)*
(defconstant +spg-irq-spi+        15)        ; SPI transfer done *(unverified)*
(defconstant +spg-irq-i2c+        16)        ; I2C event *(unverified)*
(defconstant +spg-irq-gpio+       17)        ; GPIO pin edge *(unverified)*
(defconstant +spg-irq-cdide+      20)        ; CD-ROM / ATAPI IRQ *(unverified)*
(defconstant +spg-irq-wdt+        24)        ; Watchdog timeout *(unverified)*
(defconstant +spg-irq-spu-fifo+   63)        ; SPU DAC ping-pong FIFO half-buffer [MAME]

(defstruct (spg-intc (:include dev) (:conc-name sintc-))
  (ctrl    1 :type u32)                      ; bit 0 = global IRQ enable, bit 1 = global FIQ enable
  (raw-lo  0 :type u32)                      ; raw pending IRQs 0..31
  (raw-hi  0 :type u32)                      ; raw pending IRQs 32..63
  (mask-lo 0 :type u32)                      ; enable mask IRQs 0..31 (1 = enabled)
  (mask-hi 0 :type u32)                      ; enable mask IRQs 32..63 (1 = enabled)
  (type-lo 0 :type u32)                      ; 0 = IRQ, 1 = FIQ (0..31)
  (type-hi 0 :type u32)                      ; 0 = IRQ, 1 = FIQ (32..63)
  (prio    (make-array 16 :element-type 'u32 :initial-element 0)
           :type (simple-array u32 (16))))   ; 4 priority bytes per word (64 sources)

(defun sintc-update (ic)
  (declare (type spg-intc ic))
  (let* ((en-lo (logand (sintc-raw-lo ic) (sintc-mask-lo ic)))
         (en-hi (logand (sintc-raw-hi ic) (sintc-mask-hi ic)))
         (any (if (and (logbitp 0 (sintc-ctrl ic)) (or (/= en-lo 0) (/= en-hi 0))) 1 0)))
    (declare (type u32 en-lo en-hi any))
    (setf (dev-irq ic) any))
  nil)

(defun sintc-reset (ic)
  (declare (type spg-intc ic))
  (dev-reset ic)
  (setf (sintc-ctrl ic)    1
        (sintc-raw-lo ic)  0
        (sintc-raw-hi ic)  0
        (sintc-mask-lo ic) 0
        (sintc-mask-hi ic) 0
        (sintc-type-lo ic) 0
        (sintc-type-hi ic) 0)
  (dotimes (i 16) (setf (aref (sintc-prio ic) i) 0))
  nil)

(defun sintc-raise (ic line)
  "Assert IRQ source LINE (0..63)."
  (declare (type spg-intc ic) (type u32 line))
  (when (< line 64)
    (if (< line 32)
        (setf (sintc-raw-lo ic) (logior (sintc-raw-lo ic) (wrap 32 (ash 1 line))))
        (setf (sintc-raw-hi ic) (logior (sintc-raw-hi ic) (wrap 32 (ash 1 (- line 32))))))
    (sintc-update ic))
  nil)

(defun sintc-lower (ic line)
  "Deassert IRQ source LINE (0..63)."
  (declare (type spg-intc ic) (type u32 line))
  (when (< line 64)
    (if (< line 32)
        (setf (sintc-raw-lo ic) (logand (sintc-raw-lo ic) (wrap 32 (lognot (ash 1 line)))))
        (setf (sintc-raw-hi ic) (logand (sintc-raw-hi ic) (wrap 32 (lognot (ash 1 (- line 32)))))))
    (sintc-update ic))
  nil)

(defun sintc-set-line (ic line level)
  (declare (type spg-intc ic) (type u32 line level))
  (if (/= level 0) (sintc-raise ic line) (sintc-lower ic line)))

(defun sintc-irq-active-p (ic)
  (declare (type spg-intc ic))
  (if (/= (dev-irq ic) 0) 1 0))

(defun sintc-pending-vec (ic)
  "Return the lowest-numbered highest-priority enabled pending IRQ (0..63), or +SPG-IRQ-NONE+."
  (declare (type spg-intc ic))
  (when (= (logand (sintc-ctrl ic) 1) 0)
    (return-from sintc-pending-vec +spg-irq-none+))
  (let ((en-lo (logand (sintc-raw-lo ic) (sintc-mask-lo ic)))
        (en-hi (logand (sintc-raw-hi ic) (sintc-mask-hi ic)))
        (best +spg-irq-none+)
        (best-prio 256))
    (declare (type u32 en-lo en-hi best best-prio))
    (when (/= en-lo 0)
      (dotimes (i 32)
        (when (logbitp i en-lo)
          (let ((p (ldb (byte 8 (* 8 (logand i 3))) (aref (sintc-prio ic) (ash i -2)))))
            (declare (type u32 p))
            (when (< p best-prio)
              (setq best i best-prio p))))))
    (when (/= en-hi 0)
      (dotimes (i 32)
        (when (logbitp i en-hi)
          (let* ((vec (+ i 32))
                 (p (ldb (byte 8 (* 8 (logand vec 3))) (aref (sintc-prio ic) (ash vec -2)))))
            (declare (type u32 vec p))
            (when (< p best-prio)
              (setq best vec best-prio p))))))
    best))

(defdevice spg-intc-regs :size #x10000 :width 32 :lanes t :state (spg-intc ic :declared t)
  :rest (dev-read ic off)
  :rest-write ((dev-store ic off v mask)))

(defdevreg spg-intc-regs ctrl      #x0000 :place (sintc-ctrl ic) :reset 1
  :write ((sintc-update ic)))
(defdevreg spg-intc-regs status-lo #x0004 :access :ro :moves t
  :read (logand (sintc-raw-lo ic) (sintc-mask-lo ic)))
(defdevreg spg-intc-regs status-hi #x0008 :access :ro :moves t
  :read (logand (sintc-raw-hi ic) (sintc-mask-hi ic)))
(defdevreg spg-intc-regs raw-lo    #x000C :access :ro :moves t :read (sintc-raw-lo ic))
(defdevreg spg-intc-regs raw-hi    #x0010 :access :ro :moves t :read (sintc-raw-hi ic))
(defdevreg spg-intc-regs mask-lo   #x0014 :place (sintc-mask-lo ic) :reset 0
  :write ((sintc-update ic)))
(defdevreg spg-intc-regs mask-hi   #x0018 :place (sintc-mask-hi ic) :reset 0
  :write ((sintc-update ic)))
(defdevreg spg-intc-regs clear-lo  #x001C :keep 0 :read 0
  :write ((setf (sintc-raw-lo ic) (logand (sintc-raw-lo ic) (wrap 32 (lognot written))))
          (sintc-update ic)))
(defdevreg spg-intc-regs clear-hi  #x0020 :keep 0 :read 0
  :write ((setf (sintc-raw-hi ic) (logand (sintc-raw-hi ic) (wrap 32 (lognot written))))
          (sintc-update ic)))
(defdevreg spg-intc-regs type-lo   #x0024 :place (sintc-type-lo ic) :reset 0)
(defdevreg spg-intc-regs type-hi   #x0028 :place (sintc-type-hi ic) :reset 0)
(defdevreg spg-intc-regs soft-lo   #x002C :keep 0 :read 0
  :write ((setf (sintc-raw-lo ic) (logior (sintc-raw-lo ic) written))
          (sintc-update ic)))
(defdevreg spg-intc-regs soft-hi   #x0030 :keep 0 :read 0
  :write ((setf (sintc-raw-hi ic) (logior (sintc-raw-hi ic) written))
          (sintc-update ic)))
(defdevreg spg-intc-regs pending   #x0034 :access :ro :moves t
  :read (let ((vec (sintc-pending-vec ic)))
          (declare (type u32 vec))
          (if (= vec +spg-irq-none+) 64 vec)))
(defdevreg spg-intc-regs prio      (#x0040 :count 16 :stride 4)
  :place (aref (sintc-prio ic) i))

(define-device-access spg-intc-regs :read sintc-read :write sintc-write :reset sintc-reg-reset)
