;;;; mem.lisp - Mattel HyperScan 29-bit KSEG0/KSEG1 memory map (DEFBUSMAP) and DMA wiring.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Masks S+core7 virtual addresses with 0x1FFFFFFF (`map.global_mask(0x1fffffff)` [MAME])
;;;; so KSEG0 (80000000h..9FFFFFFFh) and KSEG1 (A0000000h..BFFFFFFFh) alias onto:
;;;;   - 00000000h..00FFFFFFh (16 MiB SDRAM: 80000000h / A0000000h)
;;;;   - 08000000h..08FFFFFFh (SPG290 MMIO:  88000000h / A8000000h)
;;;;   - 09000000h..09007FFFh (32 KiB SRAM:  89000000h / A9000000h *(unverified)*)
;;;;   - 1F000000h..1F7FFFFFh (8 MiB Flash:  9F000000h / BF000000h)

(in-package :sys.hyperscan)

(declaim (notinline hs-service-dma hs-service-cd-dma))

;;; ---- Concise macro for 32-bit SPG290 MMIO bus wrappers ---------------------

(defmacro def-hs-mmio-wrappers (&rest specs)
  "Generate (rfn off) and (wfn off v) wrappers over *SOC* sub-devices."
  `(progn
     ,@(loop for (rfn wfn slot dev-r dev-w after) in specs
             collect `(defun ,rfn (off)
                        (declare (type u32 off))
                        (,dev-r (,slot *soc*) off))
             collect `(defun ,wfn (off v)
                        (declare (type u32 off v))
                        (,dev-w (,slot *soc*) off v #xFFFFFFFF)
                        ,@(when after (list after))
                        (spg290-sync-irqs *soc*)
                        nil))))

(def-hs-mmio-wrappers
  (hs-ppu-r   hs-ppu-w   spg-ppu-dev   sppu-read  sppu-write  nil)
  (hs-tve-r   hs-tve-w   spg-ppu-dev   stve-read  stve-write  nil)
  (hs-lcd-r   hs-lcd-w   spg-ppu-dev   slcd-read  slcd-write  nil)
  (hs-miu-r   hs-miu-w   spg-miu-dev   smiu-read  smiu-write  nil)
  (hs-dma-r   hs-dma-w   spg-dma-dev   sdma-read  sdma-write  (hs-service-dma))
  (hs-spu-r   hs-spu-w   spg-spu-dev   sspu-read  sspu-write  nil)
  (hs-gpio-r  hs-gpio-w  spg-gpio-dev  sgpio-read sgpio-write nil)
  (hs-cd-r    hs-cd-w    spg-cdide-dev scd-read   scd-write   (hs-service-cd-dma))
  (hs-uart-r  hs-uart-w  spg-uart-dev  suart-read suart-write nil)
  (hs-spi-r   hs-spi-w   spg-spi-dev   sspi-read  sspi-write  nil)
  (hs-i2c-r   hs-i2c-w   spg-i2c-dev   si2c-read  si2c-write  (rfid-service-i2c *rfid* (spg-i2c-dev *soc*)))
  (hs-intc-r  hs-intc-w  spg-intc-dev  sintc-read sintc-write nil)
  (hs-tmr-r   hs-tmr-w   spg-timer-dev stmr-read  stmr-write  nil)
  (hs-clk-r   hs-clk-w   spg-clk-dev   sclk-read  sclk-write  nil))

;;; ---- 29-bit physical bus map (aliases KSEG0 8xxxxxxx and KSEG1 Axxxxxxx) ---

(defbusmap hs-bus (:bits 29 :sizes (8 16 32) :order :le :aligned t :peek (8)
                   :default (:read (progn (setq *unmapped-reads* (+ *unmapped-reads* 1)) 0)
                             :write (setq *unmapped-writes* (+ *unmapped-writes* 1))
                             :peek 0)
                   :for ((isa.score::score-bus)))
  ;; 16 MiB SDRAM (80000000h..80FFFFFFh / A0000000h..A0FFFFFFh)
  (sdram   #x00000000 #x01000000 :ram +ram-backing+)
  ;; SPG290 MMIO peripherals (88000000h..88FFFFFFh / A8000000h..A8FFFFFFh)
  (ppu     #x08000000 #x00010000 :width 32 :part t :read (hs-ppu-r off)  :write (hs-ppu-w off v))
  (tve     #x08030000 #x00010000 :width 32 :part t :read (hs-tve-r off)  :write (hs-tve-w off v))
  (lcd     #x08040000 #x00010000 :width 32 :part t :read (hs-lcd-r off)  :write (hs-lcd-w off v))
  (miu     #x08070000 #x00010000 :width 32 :part t :read (hs-miu-r off)  :write (hs-miu-w off v))
  (dma     #x08090000 #x00010000 :width 32 :part t :read (hs-dma-r off)  :write (hs-dma-w off v))
  (spu     #x080B0000 #x00010000 :width 32 :part t :read (hs-spu-r off)  :write (hs-spu-w off v))
  (gpio    #x080C0000 #x00010000 :width 32 :part t :read (hs-gpio-r off) :write (hs-gpio-w off v))
  (cdide   #x080D0000 #x00010000 :width 32 :part t :read (hs-cd-r off)   :write (hs-cd-w off v))
  (uart    #x080E0000 #x00001000 :width 32 :part t :read (hs-uart-r off) :write (hs-uart-w off v))
  (spi     #x080E1000 #x00001000 :width 32 :part t :read (hs-spi-r off)  :write (hs-spi-w off v))
  (i2c     #x080E2000 #x00001000 :width 32 :part t :read (hs-i2c-r off)  :write (hs-i2c-w off v))
  (intc    #x080F0000 #x00010000 :width 32 :part t :read (hs-intc-r off) :write (hs-intc-w off v))
  (timer   #x08160000 #x00010000 :width 32 :part t :read (hs-tmr-r off)  :write (hs-tmr-w off v))
  (clk     #x08210000 #x00010000 :width 32 :part t :read (hs-clk-r off)  :write (hs-clk-w off v))
  ;; 32 KiB Internal SRAM (89000000h..89007FFFh *(unverified)*)
  (sram    #x09000000 #x00008000 :ram +sram-backing+)
  ;; 8 MiB NOR Flash (9F000000h..9F7FFFFFh / BF000000h..BF7FFFFFh)
  (flash   #x1F000000 #x00800000 :rom +flash-backing+))

;;; ---- DMA & CD-DMA bus execution --------------------------------------------

;; MMIO writes during a transfer may queue another channel. The outer
;; service loop owns the pending mask until the current channel completes.
(declaim (type u8 *apb-dma-active* *cd-dma-active*))
(defparameter *apb-dma-active* 0)
(defparameter *cd-dma-active* 0)

(defun hs-service-dma ()
  "Execute any pending SPG290 APBDMA channels across the HyperScan bus."
  (when (/= *apb-dma-active* 0) (return-from hs-service-dma nil))
  (setq *apb-dma-active* 1)
  (let ((d (spg-dma-dev *soc*)))
    (declare (type spg-dma d))
    (loop
      (let ((ch (sdma-take-pending d)))
        (declare (type u32 ch))
        (when (>= ch +spg-dma-channels+) (return))
        (let* ((src  (sdma-ch-src d ch))
               (dst  (sdma-ch-dst d ch))
               (len  (sdma-ch-len d ch))
               (ctrl (sdma-ch-ctrl d ch))
               (wcode (ldb (byte 2 2) ctrl))
               (step (case wcode (0 1) (1 2) (t 4)))
               (sinc (if (logbitp 4 ctrl) step 0))
               (dinc (if (logbitp 5 ctrl) step 0))
               (n    (min len #x01000000))
               (done 0))
          (declare (type u32 src dst len ctrl wcode step sinc dinc n done))
          (loop while (< done n) do
            (case step
              (1 (hs-bus-write8 dst (hs-bus-read8 src)))
              (2 (hs-bus-write16 dst (hs-bus-read16 src)))
              (t (hs-bus-write32 dst (hs-bus-read32 src))))
            (setq src (wrap 32 (+ src sinc))
                  dst (wrap 32 (+ dst dinc))
                  done (+ done step)))
          (setq *dma-xfers* (wrap 64 (+ *dma-xfers* 1)))
          (sdma-complete d ch)))))
  (setq *apb-dma-active* 0)
  nil)

(defun hs-service-cd-dma ()
  "Transfer buffered CD-ROM sector data to SDRAM when CD-DMA is triggered."
  (let ((cd (spg-cdide-dev *soc*)))
    (declare (type spg-cdide cd))
    (when (and (= *cd-dma-active* 0) (/= (scd-dma-pending-p cd) 0))
      (setq *cd-dma-active* 1)
      (let ((dst (scd-dma-dst cd))
            (len (min (scd-dma-len cd) 2048))
            (buf (scd-sector-buf cd)))
        (declare (type u32 dst len) (type (simple-array u8 (2048)) buf))
        (dotimes (i len)
          (hs-bus-write8 (wrap 32 (+ dst i)) (aref buf i)))
        (setq *dma-xfers* (wrap 64 (+ *dma-xfers* 1)))
        (scd-dma-done cd)
        (setq *cd-dma-active* 0))))
  nil)

(defun hs-peek32 (addr)
  (declare (type u32 addr))
  (logior (hs-bus-peek8 addr)
          (ash (hs-bus-peek8 (wrap 32 (+ addr 1))) 8)
          (ash (hs-bus-peek8 (wrap 32 (+ addr 2))) 16)
          (ash (hs-bus-peek8 (wrap 32 (+ addr 3))) 24)))
