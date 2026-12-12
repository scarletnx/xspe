;;;; low.lisp - end-to-end MC68000 guest test for Atari Jaguar (evaluated & lowered to C).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Runs real MC68000 code that uses Tom's Blitter to draw a CRY16 red bitmap ($030000)
;;;; and an RGB16 green bitmap ($031000), builds a shadow Tom Object Processor list ($021000)
;;;; with Branch + 2 Bitmaps + Stop, installs a VI VBlank ISR at vector $40 ($000100) that
;;;; refreshes the active OP list ($020000) each frame, enables VMODE VARMOD (CRY16+RGB16),
;;;; and verifies rendered pixels, VBlank count, and deterministic frame hash.

(in-package :sys.jaguar)

;; MC68000 main program at $004000 (58 words):
(defparameter *jag-main-prog*
  (make-array 112 :element-type '(unsigned-byte 16)
    :initial-contents
    '(;; Install VI VBlank ISR ($004200) at vector $40 ($000100)
      #x23FC #x0000 #x4200 #x0000 #x0100 ; MOVE.L #$00004200, ($000100).L
      ;; Clear VBlank counter at $010000, write sentinels at $010004/$010008
      #x23FC #x0000 #x0000 #x0001 #x0000 ; MOVE.L #0, ($010000).L
      #x23FC #x4A41 #x4731 #x0001 #x0004 ; MOVE.L #$4A414731 ("JAG1"), ($010004).L
      #x23FC #x600D #x600D #x0001 #x0008 ; MOVE.L #$600D600D, ($010008).L
      ;; Blitter fill 1: $030000 (16x16 CRY16 Red #xF0FE, width=16 -> flags wfield=16 -> 0x2020)
      #x23FC #x0003 #x0000 #x00F0 #x2200 ; MOVE.L #$030000, A1_BASE
      #x23FC #x0000 #x2020 #x00F0 #x2204 ; MOVE.L #$00002020, A1_FLAGS (w=16, 16bpp)
      #x23FC #x0000 #x0000 #x00F0 #x220C ; MOVE.L #0, A1_PIXEL
      #x23FC #xF0FE #xF0FE #x00F0 #x226C ; MOVE.L #$F0FEF0FE, B_PATD_LO (CRY16 Red, bit0=0)
      #x23FC #x0010 #x0010 #x00F0 #x223C ; MOVE.L #$00100010, B_COUNT (16x16)
      #x23FC #x0001 #x0000 #x00F0 #x2238 ; MOVE.L #$00010000, B_CMD (PATDSEL)
      ;; Blitter fill 2: $031000 (16x16 RGB16 Green #x003F, bit0=1 -> RGB16 under VARMOD)
      #x23FC #x0003 #x1000 #x00F0 #x2200 ; MOVE.L #$031000, A1_BASE
      #x23FC #x0000 #x0000 #x00F0 #x220C ; MOVE.L #0, A1_PIXEL
      #x23FC #x003F #x003F #x00F0 #x226C ; MOVE.L #$003F003F, B_PATD_LO (RGB16 Green)
      #x23FC #x0010 #x0010 #x00F0 #x223C ; MOVE.L #$00100010, B_COUNT (16x16)
      #x23FC #x0001 #x0000 #x00F0 #x2238 ; MOVE.L #$00010000, B_CMD (PATDSEL)
      ;; Copy shadow OP list ($021000 -> $020000, 12 longwords)
      #x41F9 #x0002 #x1000               ; LEA $021000, A0
      #x43F9 #x0002 #x0000               ; LEA $020000, A1
      #x700B                             ; MOVEQ #11, D0
      #x22D8                             ; MOVE.L (A0)+, (A1)+
      #x51C8 #xFFFC                      ; DBF D0, -4
      ;; Configure Tom: OLP=$020000 (word-swapped), BG=$0040 (CRY16 dark blue),
      ;; VMODE=$0101 (VIDEN+CRY16+VARMOD), VI=504 ($01F8 = line 252), INT1=$0101
      #x33FC #x0000 #x00F0 #x0020        ; MOVE.W #$0000, OLP_LO
      #x33FC #x0002 #x00F0 #x0022        ; MOVE.W #$0002, OLP_HI
      #x33FC #x0040 #x00F0 #x0058        ; MOVE.W #$0040, BG
      #x33FC #x0101 #x00F0 #x0028        ; MOVE.W #$0101, VMODE
      #x33FC #x01F8 #x00F0 #x004E        ; MOVE.W #$01F8, VI
      #x33FC #x0101 #x00F0 #x00E0        ; MOVE.W #$0101, INT1
      ;; Idle loop waiting for VI VBlank IRQs
      #x4E72 #x2000                      ; STOP #$2000
      #x60FA)))                          ; BRA.S -6

;; VI VBlank ISR at $004200 (26 words):
(defparameter *jag-vi-isr*
  (make-array 26 :element-type '(unsigned-byte 16)
    :initial-contents
    '(#x48E7 #x80C0                      ; MOVEM.L D0/A0-A1, -(A7)
      #x52B9 #x0001 #x0000               ; ADDQ.L #1, ($010000).L
      ;; Refresh active Object Processor list $021000 -> $020000 (12 longwords)
      #x41F9 #x0002 #x1000               ; LEA $021000, A0
      #x43F9 #x0002 #x0000               ; LEA $020000, A1
      #x700B                             ; MOVEQ #11, D0
      #x22D8                             ; MOVE.L (A0)+, (A1)+
      #x51C8 #xFFFC                      ; DBF D0, -4
      ;; Acknowledge VI IRQ (INT1 clear bit 8 + keep bit 0 enable) & INT2 resume
      #x33FC #x0101 #x00F0 #x00E0        ; MOVE.W #$0101, INT1
      #x33FC #x0000 #x00F0 #x00E2        ; MOVE.W #$0000, INT2
      #x4CDF #x0301                      ; MOVEM.L (A7)+, D0/A0-A1
      #x4E73)))                          ; RTE

;; Shadow Object Processor list at $021000 (12 longwords = 6 phrases):
;;   $020000: Branch if VC < 32 -> $020028 (Stop)
;;   $020008: Bitmap 1 ($030000, x=16, ypos=32, h=16, 16bpp, 4 phrases -> $020018)
;;   $020018: Bitmap 2 ($031000, x=48, ypos=32, h=16, 16bpp, 4 phrases -> $020028)
;;   $020028: Stop Object
(defparameter *jag-op-shadow*
  (make-array 12 :element-type '(unsigned-byte 32)
    :initial-contents
    '(#x00000040 #x05008103              ; Branch (VC < 32 -> $020028)
      #x03000040 #x03040100              ; Bitmap 1 phrase 0 ($030000 -> $020018, h=16, y=32)
      #x00000000 #x4010C010              ; Bitmap 1 phrase 1 (x=16, 16bpp, p=1, dw=4, iw=4)
      #x03100040 #x05040100              ; Bitmap 2 phrase 0 ($031000 -> $020028, h=16, y=32)
      #x00000000 #x4010C030              ; Bitmap 2 phrase 1 (x=48, 16bpp, p=1, dw=4, iw=4)
      #x00000000 #x00000004)))           ; Stop Object

(declaim (type (simple-array (unsigned-byte 16) (112)) *jag-main-prog*)
         (type (simple-array (unsigned-byte 16) (26)) *jag-vi-isr*)
         (type (simple-array (unsigned-byte 32) (12)) *jag-op-shadow*))

(define-entry main "main" ()
  (jaguar-reset)
  (dotimes (i 112)
    (jag-write16 (+ #x004000 (* i 2)) (aref *jag-main-prog* i)))
  (dotimes (i 26)
    (jag-write16 (+ #x004200 (* i 2)) (aref *jag-vi-isr* i)))
  (dotimes (i 12)
    (jag-write32 (+ #x021000 (* i 4)) (aref *jag-op-shadow* i)))
  (setq *jag-entry* #x004000 *jag-image-kind* 1)
  (jaguar-boot)
  (dotimes (f 2)
    (setq *frame-limit* (+ *frames* 1) *jag-stop* 0)
    (jaguar-run))
  (let ((sz (jaguar-size))
        (h (jaguar-frame-hash)))
    (declare (type u32 sz) (type u64 h))
    (say 0 "jaguar: stop " (udec *jag-stop*) " frames " (udec *frames*)
         " op " (udec *op-objects*) " blits " (udec *blits-run*)
         " vi " (udec *vi-irqs*))
    (say 0 "size " (udec (logand sz #xFFFF)) "x" (udec (ash sz -16))
         " hash " (hex h 16))
    (say 0 "vbl " (udec (jag-peek32 #x010000))
         " sentinel " (hex (jag-peek32 #x010004) 8)
         " " (hex (jag-peek32 #x010008) 8))
    (say 0 "pixels " (hex (screen-pixel 0 0) 6)
         " " (hex (screen-pixel 20 10) 6)
         " " (hex (screen-pixel 52 10) 6))
    (say 0 "unmapped " (udec *jag-unmapped*)))
  0)
