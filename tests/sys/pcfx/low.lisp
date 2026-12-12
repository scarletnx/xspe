;;;; low.lisp - NEC PC-FX evaluated and lowered to C: real V810 program configures HuC6261 YUV
;;;;            palette & priorities, dual HuC6270 VDC-A/VDC-B BG tiles + SATB sprite DMA, ICU &
;;;;            Timer IRQs, handles hardware IRQ levels 9 & 14 via BIOS vectors, and renders 3 frames.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.pcfx)

(defconstant +main-org+   #x00000200)
(defconstant +isr-tmr+    #xFFFFFC00)
(defconstant +isr-vdca+   #xFFFFFC80)
(defconstant +vec-lvl9+   #xFFFFFE90)
(defconstant +vec-lvl14+  #xFFFFFEE0)

(defparameter *pcfx-main-prog*
  (coerce
   (v810-assemble
    '(;; r10 = 0x0300 (VCE), r11 = 0x0400 (VDC-A), r12 = 0x0500 (VDC-B)
      (movea #x0300 0 10)
      (movea #x0400 0 11)
      (movea #x0500 0 12)
      ;; HuC6261 VCE palette: pal[0]=20F7h (blue), pal[1]=505Fh (red), pal[2]=9632h (green)
      (movi 1 1) (outh 1 0 10)          ; VCE AR = 1 (CTA)
      (outh 0 4 10)                     ; CTA = 0
      (movi 2 1) (outh 1 0 10)          ; VCE AR = 2 (palette data write)
      (ori #x20F7 0 2) (outh 2 4 10)    ; pal[0] = blue backdrop
      (ori #x505F 0 2) (outh 2 4 10)    ; pal[1] = red (VDC-A BG)
      (ori #x9632 0 2) (outh 2 4 10)    ; pal[2] = green (VDC-B BG)
      ;; VCE pal[257] = D02Bh (yellow sprite on VDC-A)
      (movi 1 1) (outh 1 0 10)
      (ori #x0101 0 2) (outh 2 4 10)    ; CTA = 257
      (movi 2 1) (outh 1 0 10)
      (ori #xD02B 0 2) (outh 2 4 10)    ; pal[257] = yellow
      ;; VCE Reg 04=0 (palette offsets), Reg 08=0899h (VDC-A BG=1, SP=3; VDC-B BG=2, SP=4), Reg 00=3000h
      (movi 4 1) (outh 1 0 10) (outh 0 4 10)
      (movi 8 1) (outh 1 0 10) (ori #x0899 0 2) (outh 2 4 10)
      (outh 0 0 10) (ori #x3000 0 2) (outh 2 4 10)

      ;; ---- VDC-A (0x400): MWR/BXR/BYR = 0, BAT[0..1] = tile 1 ----
      (movi 9 1) (outh 1 0 11) (outh 0 4 11)
      (movi 7 1) (outh 1 0 11) (outh 0 4 11)
      (movi 8 1) (outh 1 0 11) (outh 0 4 11)
      (outh 0 0 11) (outh 0 4 11)       ; MAWR = 0
      (movi 2 1) (outh 1 0 11)          ; AR = VWR
      (movi 1 2) (outh 2 4 11) (outh 2 4 11) ; BAT[0] = 1, BAT[1] = 1

      ;; VDC-A Tile 1 at VRAM 0x10..0x1F: 8 words 0x00FF (colour 1), 8 words 0x0000
      (outh 0 0 11) (ori #x0010 0 2) (outh 2 4 11)
      (movi 2 1) (outh 1 0 11)
      (movi 8 3) (ori #x00FF 0 2)
      loop-va-t0
      (outh 2 4 11) (add5 -1 3) (bne loop-va-t0)
      (movi 8 3)
      loop-va-t1
      (outh 0 4 11) (add5 -1 3) (bne loop-va-t1)

      ;; VDC-A Sprite cell 1 at VRAM 0x40..0x7F: 16 words 0xFFFF, 48 words 0x0000
      (outh 0 0 11) (ori #x0040 0 2) (outh 2 4 11)
      (movi 2 1) (outh 1 0 11)
      (ori 16 0 3) (ori #xFFFF 0 2)
      loop-va-s0
      (outh 2 4 11) (add5 -1 3) (bne loop-va-s0)
      (ori 48 0 3)
      loop-va-s1
      (outh 0 4 11) (add5 -1 3) (bne loop-va-s1)

      ;; VDC-A SATB source at VRAM 0x0400: sprite 0 at y=48+64=112, x=64+32=96, pat=2, attr=0x0080
      (outh 0 0 11) (ori #x0400 0 2) (outh 2 4 11)
      (movi 2 1) (outh 1 0 11)
      (ori #x0070 0 2) (outh 2 4 11)    ; y = 112
      (ori #x0060 0 2) (outh 2 4 11)    ; x = 96
      (movi 2 2) (outh 2 4 11)          ; pat = 2 (cell 1)
      (ori #x0080 0 2) (outh 2 4 11)    ; attr = 0x0080 (16x16, pal 0)
      ;; Trigger VDC-A SATB DMA (R13 = 0x0400) & enable BG + Sprites + VBlank IRQ (R05 = 0x00C8)
      (ori #x0013 0 1) (outh 1 0 11) (ori #x0400 0 2) (outh 2 4 11)
      (movi 5 1) (outh 1 0 11) (ori #x00C8 0 2) (outh 2 4 11)

      ;; ---- VDC-B (0x500): MWR/BXR/BYR = 0, BAT[1..2] = tile 1 (colour 2 = green) ----
      (movi 9 1) (outh 1 0 12) (outh 0 4 12)
      (movi 7 1) (outh 1 0 12) (outh 0 4 12)
      (movi 8 1) (outh 1 0 12) (outh 0 4 12)
      (outh 0 0 12) (movi 1 2) (outh 2 4 12) ; MAWR = 1
      (movi 2 1) (outh 1 0 12)
      (movi 1 2) (outh 2 4 12) (outh 2 4 12) ; BAT[1] = 1, BAT[2] = 1
      ;; VDC-B Tile 1 at VRAM 0x10..0x1F: 8 words 0xFF00 (plane 1 = FF -> colour 2), 8 words 0
      (outh 0 0 12) (ori #x0010 0 2) (outh 2 4 12)
      (movi 2 1) (outh 1 0 12)
      (movi 8 3) (ori #xFF00 0 2)
      loop-vb-t0
      (outh 2 4 12) (add5 -1 3) (bne loop-vb-t0)
      (movi 8 3)
      loop-vb-t1
      (outh 0 4 12) (add5 -1 3) (bne loop-vb-t1)
      ;; Enable VDC-B BG (R05 = 0x0080)
      (movi 5 1) (outh 1 0 12) (ori #x0080 0 2) (outh 2 4 12)

      ;; ---- Timer (0xF80 period=0x4000, 0xF00 ctrl=3) & ICU (0xE40=8, 0xE80=0x30, 0xE00=0x5D) ----
      (movea #x0F00 0 13)
      (ori #x4000 0 2) (outh 2 #x80 13) ; Timer period = 16384
      (movi 3 2) (outh 2 0 13)          ; Timer enable + IRQ enable
      (movea #x0E00 0 14)
      (movi 8 2) (outh 2 #x40 14)       ; ICU prio0: Timer (src 1) = prio 1 -> lvl 9
      (ori #x0030 0 2) (outh 2 #x80 14) ; ICU prio1: VDC-A (src 5) = prio 6 -> lvl 14
      (ori #x005D 0 2) (outh 2 0 14)    ; ICU mask: unmask src 1 & src 5

      ;; Write sentinel 0x50434658 ("PCFX") at RAM 0x1000, clear counters at 0x1004/0x1008
      (movea #x1000 0 15)
      (movhi #x5043 0 2) (ori #x4658 2 2)
      (stw 2 0 15)
      (stw 0 4 15)
      (stw 0 8 15)
      ;; Enable interrupts and idle via HALT
      (ei)
      wait-loop
      (halt)
      (br wait-loop))
    +main-org+)
   '(simple-array u16 (*))))

;; Timer ISR (level 9) at FFFFFC00h: clear Timer IRQ bit 2, increment RAM[0x1008], RETI
(defparameter *pcfx-isr-tmr*
  (coerce
   (v810-assemble
    '((movea #x0F00 0 20)
      (movi 3 21)
      (outh 21 0 20)                    ; clear pending bit 2, keep enabled
      (movea #x1000 0 20)
      (ldw 8 20 21)
      (add5 1 21)
      (stw 21 8 20)
      (reti))
    +isr-tmr+)
   '(simple-array u16 (*))))

;; VDC-A VBlank ISR (level 14) at FFFFFC80h: read VDC-A SR (0x400), increment RAM[0x1004], RETI
(defparameter *pcfx-isr-vdca*
  (coerce
   (v810-assemble
    '((movea #x0400 0 20)
      (inh 0 20 21)                     ; ack VDC-A SR
      (movea #x1000 0 20)
      (ldw 4 20 21)
      (add5 1 21)
      (stw 21 4 20)
      (reti))
    +isr-vdca+)
   '(simple-array u16 (*))))

;; Vector trampolines at FFFFFE90h (JR -0x290 -> FFFFFC00h) and FFFFFEE0h (JR -0x260 -> FFFFFC80h)
(defparameter *pcfx-vec-lvl9*
  (coerce (v810-assemble `((jr ,(- +isr-tmr+ +vec-lvl9+))) +vec-lvl9+)
          '(simple-array u16 (*))))

(defparameter *pcfx-vec-lvl14*
  (coerce (v810-assemble `((jr ,(- +isr-vdca+ +vec-lvl14+))) +vec-lvl14+)
          '(simple-array u16 (*))))

(declaim (type (simple-array u16 (261)) *pcfx-main-prog*)
         (type (simple-array u16 (13)) *pcfx-isr-tmr*)
         (type (simple-array u16 (12)) *pcfx-isr-vdca*)
         (type (simple-array u16 (2)) *pcfx-vec-lvl9* *pcfx-vec-lvl14*))

(defmacro load-h16-rom (addr arr)
  `(dotimes (i (length ,arr))
     (let ((w (aref ,arr i))
           (a (wrap 32 (+ ,addr (* i 2)))))
       (declare (type u16 w) (type u32 a))
       (pcfx-load-rom-byte a (logand w #xFF))
       (pcfx-load-rom-byte (wrap 32 (+ a 1)) (ash w -8)))))

(define-entry main "main" ()
  (pcfx-clear-mem)
  (dotimes (i (length *pcfx-main-prog*))
    (v810-bus-write16 (+ +main-org+ (* i 2)) (aref *pcfx-main-prog* i)))
  (load-h16-rom +isr-tmr+ *pcfx-isr-tmr*)
  (load-h16-rom +isr-vdca+ *pcfx-isr-vdca*)
  (load-h16-rom +vec-lvl9+ *pcfx-vec-lvl9*)
  (load-h16-rom +vec-lvl14+ *pcfx-vec-lvl14*)
  (setq *entry-pc* +main-org+)
  (pcfx-power-on)
  (setq *frame-limit* 3 *insn-limit* 0)
  (loop while (= *pcfx-stop* 0) do (pcfx-run))
  (let ((sz (pcfx-size))
        (h (pcfx-frame-hash)))
    (declare (type u32 sz) (type u64 h))
    (say 0 "pcfx: stop " (udec *pcfx-stop*) " frames " (udec *frames*)
         " dmas " (udec *vdc-dmas*))
    (say 0 "size " (udec (ldb (byte 16 0) sz)) "x" (udec (ldb (byte 16 16) sz))
         " hash " (hex h 16))
    (say 0 "sentinel " (hex (pcfx-peek32 #x1000) 8)
         " vbl " (udec (pcfx-peek32 #x1004))
         " timer " (udec (pcfx-peek32 #x1008)))
    (say 0 "pixels " (hex (screen-pixel 4 4) 6) " " (hex (screen-pixel 12 4) 6) " "
         (hex (screen-pixel 70 54) 6) " " (hex (screen-pixel 200 200) 6))
    (say 0 "unmapped " (udec *pcfx-unmapped*)))
  0)
