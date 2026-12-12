;;;; dev.lisp - unit tests for Atari Jaguar: DRAM/Cart/Boot overlay, Tom OLP/RGB16/CRY16/OP/Blitter,
;;;;            INT1/INT2 vector $40, Jerry JPIT/JOYBUTS, GPU/DSP SRAM & JRISC refusals, and loaders.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.jaguar)

(defparameter *fail* 0)
(defun chk (name got want)
  (unless (= got want)
    (format t "FAIL ~A: got ~X want ~X~%" name got want)
    (incf *fail*)))

(defun run-dev-tests ()
  (jaguar-reset)

  ;; 1. 2 MiB DRAM R/W & Boot ROM overlay when MEMCON1.ROMHI=0
  (jag-write32 #x001000 #xDEADBEEF)
  (chk "dram-r32" (jag-read32 #x001000) #xDEADBEEF)
  (mem-write 32 (+ +boot-base+ 4) #x00E00100)
  (setq *boot-loaded* 1)
  (jag-write16 #xF00000 #x1860)         ; MEMCON1 ROMHI=0
  (chk "boot-overlay" (jag-read32 4) #x00E00100)
  (jag-write16 #xF00000 #x1861)         ; MEMCON1 ROMHI=1 -> DRAM visible again
  (jag-write32 4 #x00004000)
  (chk "dram-vec4" (jag-read32 4) #x00004000)

  ;; 2. RGB16 (R5-B5-G6) & CRY16 color conversions
  (chk "rgb16-red"   (rgb16-to-rgb888 #xF800) #xFF0000)
  (chk "rgb16-blue"  (rgb16-to-rgb888 #x07C0) #x0000FF)
  (chk "rgb16-green" (rgb16-to-rgb888 #x003F) #x00FF00)
  (chk "rgb16-white" (rgb16-to-rgb888 #xFFFF) #xFFFFFF)
  (chk "cry16-red"   (cry16-to-rgb888 #xF0FF) #xFF0000)
  (chk "cry16-green" (cry16-to-rgb888 #x0FFF) #x00FF00)
  (chk "cry16-blue"  (cry16-to-rgb888 #x00FF) #x0000FF)
  (chk "cry16-yel"   (cry16-to-rgb888 #xFFFF) #xFFFF00)
  (chk "cry16-white" (cry16-to-rgb888 #x88FF) #xFFFFFF)
  (chk "cry16-black" (cry16-to-rgb888 #x0000) #x000000)

  ;; 3. Tom OLP word-swapped write ($F00020 lo, $F00022 hi)
  (jag-write16 #xF00020 #x0000)
  (jag-write16 #xF00022 #x0002)
  (chk "tom-olp" *olp* #x00020000)

  ;; 4. Tom Blitter PATDSEL fill + SRCEN copy (16bpp)
  (jag-write32 #xF02200 #x00030000)     ; A1_BASE = $030000
  (jag-write32 #xF02204 #x00000020)     ; A1_FLAGS: depth=4 (16bpp)
  (jag-write32 #xF0220C #x00000000)     ; A1_PIXEL = (0,0)
  (jag-write32 #xF02268 #x00000000)     ; B_PATD hi
  (jag-write32 #xF0226C #xF800F800)     ; B_PATD lo = RGB16 Red
  (jag-write32 #xF0223C #x00020004)     ; B_COUNT: 2 lines x 4 pixels
  (jag-write32 #xF02238 #x00010000)     ; B_CMD: PATDSEL
  (chk "blit-fill-p0" (jag-read16 #x030000) #xF800)
  (chk "blit-fill-p3" (jag-read16 #x030006) #xF800)
  ;; Copy $030000 -> $032000
  (jag-write32 #xF02200 #x00032000)
  (jag-write32 #xF0220C #x00000000)
  (jag-write32 #xF02224 #x00030000)     ; A2_BASE
  (jag-write32 #xF02228 #x00000020)     ; A2_FLAGS
  (jag-write32 #xF02230 #x00000000)     ; A2_PIXEL
  (jag-write32 #xF0223C #x00010004)     ; 1 line x 4 pixels
  (jag-write32 #xF02238 #x00000001)     ; B_CMD: SRCEN
  (chk "blit-copy-p0" (jag-read16 #x032000) #xF800)
  (chk "blits-count" *blits-run* 2)

  ;; 5. Tom Object Processor walk (CRY16 + Branch + Bitmap + Stop) & hardware HEIGHT decrement
  (jag-write16 #xF00028 #x0001)         ; VMODE: VIDEN=1, MODE=0 (CRY16)
  (jag-write16 #xF00058 #x0040)         ; BG: CRY16 dark blue
  ;; Bitmap data at $034000: 4 CRY16 pixels (Red, Green, Blue, White)
  (jag-write16 #x034000 #xF0FF)
  (jag-write16 #x034002 #x0FFF)
  (jag-write16 #x034004 #x00FF)
  (jag-write16 #x034006 #x88FF)
  ;; Object list at $020000:
  ;;   +$00: Bitmap (data=$034000 -> phr 0x6800, link=$020010 -> phr 0x4002, height=2, ypos=24)
  (jag-write32 #x020000 #x03400040)
  (jag-write32 #x020004 #x020080C0)     ; link_lo=0x02, height=2 (<<14=0x8000), ypos=24 (<<3=0xC0)
  ;;   +$08: Phrase 1: xpos=10, depth=4 (16bpp), pitch=1, dwidth=1, iwidth=1
  (jag-write32 #x020008 #x00000000)
  (jag-write32 #x02000C #x1004C00A)
  ;;   +$10: Stop Object
  (jag-write32 #x020010 #x00000000)
  (jag-write32 #x020014 #x00000004)
  (tom-render-line 12)                  ; scanline 12 -> VC=24, visible y=0
  (chk "op-bg-px"    (screen-pixel 0 0)  #x000040)
  (chk "op-cry-red"  (screen-pixel 10 0) #xFF0000)
  (chk "op-cry-grn"  (screen-pixel 11 0) #x00FF00)
  (chk "op-cry-blu"  (screen-pixel 12 0) #x0000FF)
  (chk "op-cry-wht"  (screen-pixel 13 0) #xFFFFFF)
  ;; Verify OP mutated HEIGHT 2 -> 1
  (chk "op-mut-h" (ldb (byte 10 14) (jag-read32 #x020004)) 1)

  ;; 6. Tom INT1 + Jerry JPIT cascade + JOYBUTS NTSC flag
  (chk "jerry-joybuts" (jag-read16 #xF14002) #x001F)
  (jag-write16 #xF000E0 #x0011)         ; enable Tom VI (bit 0) + Jerry (bit 4)
  (jag-write16 #xF10020 #x0008)         ; enable Jerry Timer 1 (bit 3)
  (jag-write16 #xF10000 1)              ; JPIT1 = 1
  (jag-write16 #xF10002 1)              ; JPIT2 = 1
  (jerry-step-line)
  (jerry-step-line)                     ; underflow -> J_INT bit 3 -> Tom INT1 bit 4 -> IPL 2
  (chk "jerry-irq-pend" (logand *int1-pend* #x10) #x10)
  (chk "m68k-ipl2" (m68k-irq *cpu*) 2)
  (chk "m68k-vec40" (m68k-bus-iack 2 0) +tom-vector+)
  (jag-write16 #xF000E0 #x1000)         ; clear bit 4, disable all
  (chk "tom-irq-clr" (m68k-irq *cpu*) 0)

  ;; 7. GPU SRAM ($F03000), DSP SRAM ($F1B000), and clean JRISC execution refusals
  (jag-write32 #xF03000 #x12345678)
  (chk "gpu-sram" (jag-read32 #xF03000) #x12345678)
  (jag-write32 #xF1B000 #x87654321)
  (chk "dsp-sram" (jag-read32 #xF1B000) #x87654321)
  (jag-write32 #xF02110 #x00F03000)     ; G_PC
  (jag-write32 #xF02114 #x00000001)     ; G_CTRL GO=1 -> clean refusal
  (jag-write32 #xF1A110 #x00F1B000)     ; D_PC
  (jag-write32 #xF1A114 #x00000001)     ; D_CTRL GO=1 -> clean refusal
  (chk "jrisc-refusals" *jrisc-refusals* 2)
  (chk "jag-stop-refusal" *jag-stop* 2)

  ;; 8. Cartridge ROM & DRI/ABS loaders
  (let ((st #x03000000))
    (dotimes (i #x2010) (mem-write 8 (+ st i) 0))
    (mem-write 32 (+ st #x404) #x00802000)
    (mem-write 16 (+ st #x2000) #x4E71) ; NOP
    (chk "load-cart" (jaguar-load-bytes st #x2010) fmt-ok)
    (chk "cart-kind" *jag-image-kind* 2)
    (chk "cart-entry" *jag-entry* #x00802000)
    (chk "cart-word" (jag-read16 #x802000) #x4E71))
  (let ((st #x03010000))
    (dotimes (i 64) (mem-write 8 (+ st i) 0))
    (mem-write 16 st +abs-magic+)
    (mem-write 32 (+ st 2) 4)           ; text=4
    (mem-write 32 (+ st 28) #x4E714E75) ; NOP; RTS
    (chk "load-abs" (jaguar-load-bytes st 32) fmt-ok)
    (chk "abs-kind" *jag-image-kind* 3)
    (chk "abs-word" (jag-read32 #x004000) #x4E714E75))

  (format t "jaguar_dev: ~D failures~%" *fail*))

(run-dev-tests)
