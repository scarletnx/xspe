;;;; dev.lisp - unit tests for NEC PC-FX memory/I/O separation, dual HuC6270 VDCs, HuC6261 VCE YUV
;;;;            compositor, HuC6272 KING KRAM, Backup RAM write-gating, ICU priorities and Timer.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.pcfx)

(defparameter *fail* 0)
(defun chk (name got want)
  (when (/= got want)
    (setq *fail* (+ *fail* 1))
    (format t "FAIL ~A: got ~8,'0X want ~8,'0X~%" name got want)))

(defun run-dev-tests ()
  (pcfx-clear-mem)
  (setq *entry-pc* #x00000200)
  (pcfx-power-on)

  ;; 1. Separate V810 memory space (RAM 0x400) vs I/O space (VDC-A port 0x400)
  (let* ((prog (v810-assemble
                '((movea #x0400 0 1)     ; r1 = 0x400
                  (ori #xBEEF 0 2)       ; r2 = 0xBEEF
                  (sth 2 0 1)            ; RAM[0x400] = 0xBEEF
                  (movi 0 3)             ; r3 = 0 (VDC-A MAWR reg)
                  (outh 3 0 1)           ; IO[0x400] = 0 (AR = 0)
                  (outh 3 4 1)           ; IO[0x404] = 0 (MAWR = 0)
                  (movi 2 3)             ; r3 = 2 (VDC-A VWR reg)
                  (outh 3 0 1)           ; IO[0x400] = 2 (AR = 2)
                  (ori #x55AA 0 4)       ; r4 = 0x55AA
                  (outh 4 4 1)           ; IO[0x404] = 0x55AA -> VDC-A VRAM[0]
                  (ldh 0 1 5)            ; r5 = sext(RAM[0x400]) = FFFFBEEF
                  (nop))
                #x00000200))
         (a #x00000200))
    (dolist (h prog)
      (v810-bus-write16 a h)
      (setq a (+ a 2)))
    (dotimes (s 11) (pcfx-step *cpu*))
    (chk "ram-io-sep-ram" (aref (v810-r *cpu*) 5) #xFFFFBEEF)
    (chk "ram-io-sep-vram" (vram-r16 0 0) #x55AA)
    (chk "ram-peek" (pcfx-peek8 #x400) #xEF))

  ;; 2. Backup RAM write-gating via I/O port 0xC80 bit 0
  (v810-bus-write8 #xE0000000 #x77)
  (chk "bram-locked" (v810-bus-read8 #xE0000000) #x00)
  (v810-io-write16 #x0C80 1)
  (v810-bus-write8 #xE0000000 #x77)
  (chk "bram-unlocked" (v810-bus-read8 #xE0000000) #x77)
  (v810-io-write16 #x0C80 0)
  (v810-bus-write8 #xE0000000 #x99)
  (chk "bram-relocked" (v810-bus-read8 #xE0000000) #x77)

  ;; 3. HuC6261 VCE YUV844 palette auto-increment & YUV->RGB conversion
  (chk "yuv-black" (yuv844-to-rgb888 #x0088) #x000000)
  (chk "yuv-grey"  (yuv844-to-rgb888 #x8088) #x808080)
  (chk "yuv-white" (yuv844-to-rgb888 #xFF88) #xFFFFFF)
  (vce-write16 0 #x01) (vce-write16 4 #x0000) ; CTA = 0
  (vce-write16 0 #x02)
  (vce-write16 4 #x20F7)                      ; pal[0] = blue
  (vce-write16 4 #x505F)                      ; pal[1] = red
  (vce-write16 4 #x9632)                      ; pal[2] = green
  (vce-write16 0 #x01) (vce-write16 4 #x0001) ; CTA = 1
  (vce-write16 0 #x03)
  (chk "vce-read-pal1" (vce-read16 4) #x505F)
  (chk "vce-read-pal2" (vce-read16 4) #x9632)

  ;; 4. Dual HuC6270 VDC-A and VDC-B independent VRAM & VRAM-to-VRAM DMA
  (vdc-write16 0 0 #x10) (vdc-write16 0 4 #x0000) ; VDC-A SOUR = 0 (55AAh)
  (vdc-write16 0 0 #x11) (vdc-write16 0 4 #x0100) ; VDC-A DESR = 100h
  (vdc-write16 0 0 #x12) (vdc-write16 0 4 #x0000) ; LENR = 0 (1 word)
  (chk "vdca-dma" (vram-r16 0 #x100) #x55AA)
  (chk "vdcb-indep" (vram-r16 1 #x100) #x0000)
  (vdc-write16 1 0 #x00) (vdc-write16 1 4 #x0000)
  (vdc-write16 1 0 #x02) (vdc-write16 1 4 #xCAFE)
  (chk "vdcb-vram0" (vram-r16 1 0) #xCAFE)
  (chk "vdca-untouched" (vram-r16 0 0) #x55AA)

  ;; 5. HuC6261 priority compositor: VDC-B BG (prio 2) beats VDC-A BG (prio 1) on overlap
  ;; Set tile 1 on VDC-A (colour 1 = red) at BAT[0], BAT[1]; tile 1 on VDC-B (colour 2 = green) at BAT[1]
  (vram-w16 0 0 1) (vram-w16 0 1 1)
  (dotimes (row 8) (vram-w16 0 (+ #x10 row) #x00FF) (vram-w16 0 (+ #x18 row) #x0000))
  (vdc-write16 0 0 #x05) (vdc-write16 0 4 #x0080) ; VDC-A BG on
  (vram-w16 1 0 0) (vram-w16 1 1 1)
  (dotimes (row 8) (vram-w16 1 (+ #x10 row) #xFF00) (vram-w16 1 (+ #x18 row) #x0000))
  (vdc-write16 1 0 #x05) (vdc-write16 1 4 #x0080) ; VDC-B BG on
  (vce-write16 0 #x00) (vce-write16 4 #x3000)     ; enable VDC-A & VDC-B
  (vce-write16 0 #x04) (vce-write16 4 #x0000)     ; palette offsets = 0
  (vce-write16 0 #x08) (vce-write16 4 #x0081)     ; VDC-A BG prio=1, VDC-B BG prio=2
  (vce-render-line 0)
  (chk "comp-vdca-only" (screen-pixel 4 0) (yuv844-to-rgb888 #x505F))
  (chk "comp-vdcb-wins" (screen-pixel 12 0) (yuv844-to-rgb888 #x9632))
  (chk "comp-backdrop"  (screen-pixel 100 0) (yuv844-to-rgb888 #x20F7))

  ;; 6. HuC6272 KING 512 KiB KRAM write & read with auto-increment (+1 in bits 27..18 -> #x40000)
  (king-write32 0 #x0A) (king-write32 4 #x00040010) ; WA = 0x10, inc = 1
  (king-write32 0 #x0B) (king-write32 4 #x1234)
  (king-write32 4 #x5678)
  (chk "king-kram-w0" (kram-r16 #x10) #x1234)
  (chk "king-kram-w1" (kram-r16 #x11) #x5678)
  (king-write32 0 #x09) (king-write32 4 #x00040010) ; RA = 0x10, inc = 1
  (king-write32 0 #x0B)
  (chk "king-kram-rd" (king-read32 4) #x56781234)

  ;; 7. ICU mask/priority resolution & programmable Timer countdown
  (v810-io-write16 #x0E40 #x0008)       ; Timer (src 1) prio = 1 -> level 9
  (v810-io-write16 #x0E80 #x0030)       ; VDC-A (src 5) prio = 6 -> level 14
  (v810-io-write16 #x0E00 #x005D)       ; unmask src 1 and src 5
  (v810-io-write16 #x0F80 #x0004)       ; Timer period = 4
  (v810-io-write16 #x0F00 #x0003)       ; Timer enable + IRQ enable
  (chk "icu-none" (pcfx-pending-irq-level) 0)
  (pcfx-tick-cycles 60)                 ; 4 ticks * 15 cycles -> Timer underflow
  (chk "icu-timer-lvl9" (pcfx-pending-irq-level) 9)
  (vdc-write16 0 0 #x05) (vdc-write16 0 4 #x0088) ; VDC-A VBlank IRQ enable
  (vdc-raise 0 #x20 #x08)
  (chk "icu-vdca-lvl14" (pcfx-pending-irq-level) 14) ; level 14 preempts level 9
  (vdc-read16 0 0)                      ; ack VDC-A -> drops back to Timer level 9
  (chk "icu-back-lvl9" (pcfx-pending-irq-level) 9)
  (v810-io-write16 #x0F00 #x0003)       ; clear Timer IRQ pending bit 2
  (chk "icu-cleared" (pcfx-pending-irq-level) 0)
  (chk "unmapped-zero" (wrap 32 *pcfx-unmapped*) 0)

  (format t "pcfx_dev: ~D failures~%" *fail*))

(run-dev-tests)
