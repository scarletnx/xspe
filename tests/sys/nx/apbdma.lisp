;;;; apbdma.lisp - tests of Tegra APB DMA (6002_0000h) ONCE/ping-pong modes and GIC/LIC IRQ mirroring.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(in-package :sys.nx.soc)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+ #xFFFFFFFF)
(defconstant +dma+ #x60020000)
(defconstant +dma-ch0+ #x60021000)
(defun w32 (pa v) (soc-write32 pa v +all+))

(defun test-apbdma-once-irq ()
  (soc-reset)
  (check "APB DMA COMMAND and STATUS zero at reset"
         (list (soc-read32 (+ +dma+ #x000)) (soc-read32 (+ +dma+ #x004)))
         '(0 0))
  ;; Enable global COMMAND.GEN (bit 31) and channel 0 IRQ_MASK_SET
  (w32 (+ +dma+ #x000) #x80000000)
  (w32 (+ +dma+ #x020) 1)
  ;; Configure channel 0: AHB_PTR in DRAM, APB_PTR UART-A, AHB_SEQ with INTR_ENB, WCOUNT=12 (16 B), CSR=ENB|IE_EOC|ONCE|FLOW|REQ_SEL=8
  (w32 (+ +dma-ch0+ #x10) #x80100000)
  (w32 (+ +dma-ch0+ #x18) #x70006000)
  (w32 (+ +dma-ch0+ #x14) #xA6000000)
  (w32 (+ +dma-ch0+ #x20) 12)
  (w32 (+ +dma-ch0+ #x00) #xC8280000)
  (check "ONCE channel 0 starts busy and active"
         (list (ldb (byte 1 0) (soc-read32 (+ +dma+ #x004)))
               (ldb (byte 1 0) (tapb-active *apbdma*)))
         '(1 1))
  ;; Complete 16-byte block: ONCE clears BSY/ENB, sets ISE_EOC, asserts GIC SPI 104 (IRQ 136) and LIC bank 3 bit 8
  (tapb-moved *apbdma* 0 16)
  (soc-irqs)
  (check "ONCE EOC clears BSY/ENB, sets ISE_EOC, asserts GIC SPI 104 and LIC bank 3 bit 8"
         (list (ldb (byte 1 0) (soc-read32 (+ +dma+ #x004)))
               (ldb (byte 1 31) (soc-read32 (+ +dma-ch0+ #x00)))
               (ldb (byte 1 30) (soc-read32 (+ +dma-ch0+ #x04)))
               (ldb (byte 1 0) (soc-read32 (+ +dma+ #x014)))
               (ldb (byte 1 8) (soc-read32 #x50041210))
               (ldb (byte 1 8) (aref *lic-isr* 3)))
         '(0 0 1 1 1 1))
  ;; W1C clear ISE_EOC via STA bit 30
  (w32 (+ +dma-ch0+ #x04) #x40000000)
  (soc-irqs)
  (check "W1C clears ISE_EOC, IRQ_STA_CPU, GIC SPI 104, and LIC bank 3 bit 8"
         (list (ldb (byte 1 30) (soc-read32 (+ +dma-ch0+ #x04)))
               (ldb (byte 1 0) (soc-read32 (+ +dma+ #x014)))
               (ldb (byte 1 8) (soc-read32 #x50041210))
               (ldb (byte 1 8) (aref *lic-isr* 3)))
         '(0 0 0 0))
  (check "ONCE test unmapped count is 0" *soc-unmapped* 0))

(defun test-apbdma-waits ()
  (soc-reset)
  (w32 (+ +dma+ #x000) #x80000000)
  ;; channel 0 takes UART-A's received bytes, 16 of them, by its request: FCR's FIFO, DMA mode and a trigger of 1
  (w32 #x70006008 #x09)
  (w32 (+ +dma-ch0+ #x10) #x80100000)
  (w32 (+ +dma-ch0+ #x18) #x70006000)
  (w32 (+ +dma-ch0+ #x14) #xA6000000)
  (w32 (+ +dma-ch0+ #x1C) 0)
  (w32 (+ +dma-ch0+ #x20) 12)
  (w32 (+ +dma-ch0+ #x00) #xC8280000)
  (soc-advance 1)
  (check "a channel that waits for its request is active and not due"
         (list (ldb (byte 1 0) (tapb-active *apbdma*)) (soc-next-event-us 50)) '(1 50))
  (let ((l (tuart-link *uarta*)))
    (w32 #x70006010 2)                       ; MCR: RTS
    (dotimes (i 4) (serial-dev-put l (+ 65 i)))
    (check "bytes at the line are due" (soc-next-event-us 50) 0)
    (soc-advance 1)
    (check "they are in memory, and the channel waits for the rest"
           (list (soc-read32 #x80100000) (soc-read32 (+ +dma-ch0+ #x08)) (ldb (byte 1 0) (tapb-active *apbdma*)))
           '(#x44434241 4 1))
    (check "the receiver's quiet is next, 10 us after the last byte" (<= 8 (soc-next-event-us 50) 9) t)
    (soc-advance 20)
    (check "after it nothing is due" (soc-next-event-us 50) 50)))

(defun test-apbdma-pingpong ()
  (soc-reset)
  (w32 (+ +dma+ #x000) #x80000000)
  (w32 (+ +dma+ #x020) 1)
  (w32 (+ +dma-ch0+ #x10) #x80100000)
  (w32 (+ +dma-ch0+ #x18) #x70006000)
  (w32 (+ +dma-ch0+ #x14) #xA6000000)
  (w32 (+ +dma-ch0+ #x20) 12)
  ;; Continuous (non-ONCE) mode: CSR = ENB | IE_EOC | FLOW | REQ_SEL=8
  (w32 (+ +dma-ch0+ #x00) #xC0280000)
  (check "continuous channel 0 starts busy with PING_PONG_STA=0"
         (list (ldb (byte 1 0) (soc-read32 (+ +dma+ #x004)))
               (ldb (byte 1 31) (soc-read32 (+ +dma-ch0+ #x00)))
               (ldb (byte 1 28) (soc-read32 (+ +dma-ch0+ #x04))))
         '(1 1 0))
  (tapb-moved *apbdma* 0 16)
  (check "first block flips PING_PONG_STA 0 -> 1 and stays busy"
         (list (ldb (byte 1 0) (soc-read32 (+ +dma+ #x004)))
               (ldb (byte 1 31) (soc-read32 (+ +dma-ch0+ #x00)))
               (ldb (byte 1 28) (soc-read32 (+ +dma-ch0+ #x04))))
         '(1 1 1))
  (tapb-moved *apbdma* 0 16)
  (check "second block flips PING_PONG_STA 1 -> 0 and stays busy"
         (list (ldb (byte 1 0) (soc-read32 (+ +dma+ #x004)))
               (ldb (byte 1 31) (soc-read32 (+ +dma-ch0+ #x00)))
               (ldb (byte 1 28) (soc-read32 (+ +dma-ch0+ #x04))))
         '(1 1 0))
  (check "ping-pong test unmapped count is 0" *soc-unmapped* 0))

(defun dma-map-pages ()
  "the SMMU on for the APB DMA (PPCS, 270h) with ASID 1: device pages 8000_0000h at 8020_0000h, 8000_1000h at
   8023_0000h (not the next page), 8000_2000h at 8024_0000h, which can only be read; 8000_3000h nowhere"
  (dev-dma-write32 (+ #x80100000 (* 4 #x200)) (logior #xF0000000 (ash #x80110000 -12)))
  (loop for e in (list (logior #xE0000000 (ash #x80200000 -12)) (logior #xE0000000 (ash #x80230000 -12))
                       (logior #xA0000000 (ash #x80240000 -12)) 0)
        for i from 0 do (dev-dma-write32 (+ #x80110000 (* 4 i)) e))
  (w32 #x7001901C 1)
  (w32 #x70019020 (logior #xE0000000 (ash #x80100000 -12)))
  (w32 #x70019270 #x80000001)
  (w32 #x70019010 1))

(defun dma-once (ahb apb-seq bytes to-dev)
  "channel 0 moves BYTES once between device address AHB and PWM_CSR_0, which waits for nobody"
  (w32 (+ +dma+ #x000) #x80000000)
  (w32 (+ +dma-ch0+ #x10) ahb)
  (w32 (+ +dma-ch0+ #x14) #x26000000)
  (w32 (+ +dma-ch0+ #x18) #x7000A000)
  (w32 (+ +dma-ch0+ #x1C) apb-seq)
  (w32 (+ +dma-ch0+ #x20) (- bytes 4))
  (w32 (+ +dma-ch0+ #x00) (if to-dev #x98000000 #x88000000)))

(defun phys-words (&rest pas) (loop for pa in pas collect (dev-dma-read32 pa)))

(defun test-apbdma-pages ()
  "a block over the end of a page whose next one lies elsewhere, by each width; the address of a fault"
  (soc-reset)
  (dma-map-pages)
  (loop for (name seq word) in '(("words" #x20010000 #xA4A3A2A1) ("halfwords" #x10010000 #xA2A1A2A1)
                                 ("bytes" #x00010000 #xA1A1A1A1))
        do (dolist (pa '(#x80200FF4 #x80200FF8 #x80200FFC #x80201000 #x80230000 #x80230004 #x80230008 #x80231000))
             (dev-dma-write32 pa #x5A5A5A5A))
           (w32 #x7000A000 #xA4A3A2A1)
           (dma-once #x80000FF8 seq 16 nil)
           (check (format nil "device to memory over a page's end by ~A: both pages, nothing beside the block" name)
                  (phys-words #x80200FF4 #x80200FF8 #x80200FFC #x80201000 #x80230000 #x80230004 #x80230008)
                  (list #x5A5A5A5A word word #x5A5A5A5A word word #x5A5A5A5A)))
  (dev-dma-write32 #x80200FFC #x11111111)
  (dev-dma-write32 #x80201000 #x22222222)
  (dev-dma-write32 #x80230000 #x84838281)
  (check "memory to device over a page's end: the last access's bytes, by words, halfwords and bytes"
         (loop for seq in '(#x20010000 #x10010000 #x00010000)
               collect (progn (dma-once #x80000FFC seq 8 t) (soc-read32 #x7000A000)))
         '(#x84838281 #x00008483 #x00000084))
  (check "no fault so far" (soc-read32 #x70019000) 0)
  ;; every access of a page that faults asks the SMMU: MC_ERR_ADR is the last one's address, not the page's
  (dev-dma-write32 #x80240008 #xC0DEC0DE)
  (dma-once #x80002004 #x20010000 8 nil)
  (check "a page that can only be read: nothing written, the block ends, MC_ERR_ADR the last access's address"
         (list (dev-dma-read32 #x80240008) (soc-read32 (+ +dma-ch0+ #x04)) (soc-read32 #x7001900C))
         '(#xC0DEC0DE #x40000000 #x80002008))
  (w32 (+ +dma-ch0+ #x04) #x40000000)
  (w32 #x7000A000 7)
  (dma-once #x80002FFC #x20010000 12 t)
  (check "a page that is not there, after one that is: reads 0, MC_ERR_ADR the last access's address"
         (list (soc-read32 #x7000A000) (soc-read32 (+ +dma-ch0+ #x04)) (soc-read32 #x7001900C))
         '(0 #x40000000 #x80003004)))

(defun test-apbdma-blocks ()
  "blocks of 4 bytes, one after another, from UART-A's receiver (loopback, its trigger 4) with 16 bytes in it: the
   channel goes on while the UART asks, over the ends of blocks, and leaves the 3 bytes below the trigger"
  (soc-reset)
  (w32 #x7000600C 3)                       ; LCR: 8 bits
  (w32 #x70006010 #x10)                    ; MCR: LOOPBK
  (w32 #x70006008 #x49)                    ; FCR: EN_FIFO, DMA mode, RX_TRIG 4
  (dotimes (i 16) (w32 #x70006000 (+ #x30 i)))
  (dev-dma-write32 #x80100000 0)
  (w32 (+ +dma+ #x000) #x80000000)
  (w32 (+ +dma-ch0+ #x10) #x80100000)
  (w32 (+ +dma-ch0+ #x14) #x26000000)
  (w32 (+ +dma-ch0+ #x18) #x70006000)
  (w32 (+ +dma-ch0+ #x1C) #x00010000)
  (w32 (+ +dma-ch0+ #x20) 0)
  (w32 (+ +dma-ch0+ #x00) #x80280000)      ; ENB, FLOW, REQ_SEL 8, device to memory, again and again
  (check "a channel that repeats goes on while its device asks: 3 blocks and a byte, 3 left in the FIFO"
         (list (dev-dma-read32 #x80100000) (soc-read32 (+ +dma-ch0+ #x08)) (dev.soc.tegra::tapb-blocks *apbdma*)
               (loop repeat 3 collect (soc-read32 #x70006000)))
         '(#x3B3A393C 1 3 (#x3D #x3E #x3F))))

(test-apbdma-once-irq)
(test-apbdma-waits)
(test-apbdma-pingpong)
(test-apbdma-pages)
(test-apbdma-blocks)
(format t "nx_apbdma: all passed~%")
