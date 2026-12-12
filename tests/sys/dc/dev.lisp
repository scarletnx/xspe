;;;; dev.lisp - Dreamcast unit tests: Main RAM/VRAM mirrors, Holly IRQs, PVR DMA, Store Queues, P4 TMU/SCIF, PVR2 scanout.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.dc)

(defparameter *fails* 0)
(defun check (label got want)
  (unless (= got want)
    (setq *fails* (+ *fails* 1))
    (format t "FAIL ~A: got ~X, want ~X~%" label got want)))

(dc-reset)

;; 1. 16 MiB Main RAM (0C000000h) and mirrors (0D000000h / P1 8C000000h / P2 AC000000h)
(dc-write32 #x8C001000 #xCAFEBABE)
(check "ram P1 read" (dc-read32 #x8C001000) #xCAFEBABE)
(check "ram P2 read" (dc-read32 #xAC001000) #xCAFEBABE)
(check "ram mirror 0D001000" (dc-read32 #x0D001000) #xCAFEBABE)

;; 2. 8 MiB VRAM (04000000h 64-bit view & 05000000h 32-bit view)
(dc-write32 #xA5000000 #x12345678)
(check "vram 05->04 mirror" (dc-read32 #xA4000000) #x12345678)

;; 3. Holly SB_SBREV and interrupt mask routing (SB_IML6 -> SH-4 IRL 6, INTEVT 320h)
(check "holly sbrev" (dc-read32 #xA05F689C) #x0000000B)
(check "pvr id" (dc-read32 #xA05F8000) #x17FD11DB)
(dc-write32 #xA05F6930 +ist-vblank-in+)  ; unmask VBlank-in at level 6
(holly-raise-nrm +ist-vblank-in+)
(check "holly irq level 6" (sh-irq *cpu*) 6)
(check "holly intevt 320" (sh-ivec *cpu*) #x320)
(dc-write32 #xA05F6900 +ist-vblank-in+)  ; W1C ack
(check "holly irq cleared" (sh-irq *cpu*) 0)

;; 4. Synchronous PVR DMA (Main RAM -> VRAM)
(dotimes (i 8) (dc-write32 (+ #x8C020000 (* i 4)) (+ #xAA000000 i)))
(dc-write32 #xA05F7C00 #x0C020000)      ; SB_PDSTAR
(dc-write32 #xA05F7C04 #x00001000)      ; SB_PDSTAP (VRAM + 1000h)
(dc-write32 #xA05F7C08 32)              ; SB_PDLEN (32 bytes)
(dc-write32 #xA05F7C0C 0)               ; SB_PDDIR (RAM -> VRAM)
(dc-write32 #xA05F7C14 1)               ; SB_PDEN
(dc-write32 #xA05F7C18 1)               ; SB_PDST (start)
(check "pvr dma word 0" (dc-read32 #xA5001000) #xAA000000)
(check "pvr dma word 7" (dc-read32 #xA500101C) #xAA000007)
(check "pvr dma ist set" (logand *sb-istnrm* +ist-pvr-dma+) +ist-pvr-dma+)

;; 5. SH-4 Store Queue burst (PREF @Rn targeting TA FIFO 10000000h via QACR0)
(dc-boot)
(setf (sh-qacr0 *cpu*) (ash 4 2))       ; bits 4..2 = 4 -> physical 10000000h (TA FIFO)
(dotimes (k 8) (setf (aref (sh-sq *cpu*) k) (+ #x100 k)))
(setf (aref (sh-r *cpu*) 0) #xE0000000)
(isa.sh::sh4-execute *cpu* #x0083)      ; PREF @R0
(check "store queue flushed 8 words to TA" *ta-writes* 8)

;; 6. SH-4 P4 TMU countdown and SCIF TX
(dc-write32 #xFFD8000C 1000)            ; TCNT0 = 1000
(dc-write16 #xFFD80010 0)               ; TCR0: Pphi/4 (16 cycles/tick)
(dc-write8 #xFFD80004 1)                ; TSTR: start ch0
(setq *now* (+ *now* 160))              ; 10 TMU ticks
(check "tmu0 counted down 10" (dc-read32 #xFFD8000C) 990)
(dc-write8 #xFFE8000C #x41)             ; SCFTDR2 'A'
(check "scif tx byte counted" *scif-bytes* 1)
(check "scif fsr ready" (dc-read16 #xFFE80010) #x0060)

;; 7. PVR2 RGB565 and XRGB8888 scanout
(dc-write32 #xA05F8044 #x05)            ; enable + RGB565
(dc-write32 #xA05F8050 #x00002000)      ; SOF1 = VRAM + 2000h
(dc-write32 #xA05F805C (logior (ash 3 10) 1)) ; 4x4 RGB565 (2 words/line = 4 px)
(dc-write16 #xA5002000 #xF800)          ; (0,0) red
(dc-write16 #xA5002002 #x07E0)          ; (1,0) green
(dc-write16 #xA5002004 #x001F)          ; (2,0) blue
(dc-write16 #xA5002006 #xFFFF)          ; (3,0) white
(pvr-scanout)
(check "rgb565 red" (screen-pixel 0 0) #xFF0000)
(check "rgb565 green" (screen-pixel 1 0) #x00FF00)
(check "rgb565 blue" (screen-pixel 2 0) #x0000FF)
(check "rgb565 white" (screen-pixel 3 0) #xFFFFFF)
(dc-write32 #xA05F8044 #x0D)            ; enable + XRGB8888
(dc-write32 #xA05F805C (logior (ash 3 10) 3)) ; 4x4 XRGB8888 (4 words/line = 4 px)
(dc-write32 #xA5002000 #x00123456)
(pvr-scanout)
(check "xrgb8888 pixel" (screen-pixel 0 0) #x123456)

(format t "dc_dev: ~D failures~%" *fails*)
