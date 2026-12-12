;;;; low.lisp - N-Gage evaluated and lowered to C: ARMv4T code calls Symbian OS 6.1 SWIs
;;;; (HalGet, ChunkCreate, AudioOpen/Write, ScreenClear, ScreenSetPixel, ScreenFlush, UserExit).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.ngage)

(declaim (type (simple-array u32 (42)) *ng-prog*))

;; ARMv4T (A32) program at 10000000h:
;;   r4 = 00100000h (results buffer)
;;   [0]  HalGet(0) -> 101F8C19h (MachineUid)
;;   [4]  HalGet(1) -> 176 (width)
;;   [8]  HalGet(2) -> 208 (height)
;;   [12] ChunkCreate(4096) -> 00400000h
;;   [16] AudioWrite(chunk, 512) -> 512
;;   ScreenClear(0x000F blue RGB444), 3 corner pixels (R, G, W), ScreenFlush()
;;   [20] sentinel 600D600Dh
;;   r0 = 0, BX LR -> hits exit thunk SWI #0 (UserExit(0))
(defparameter *ng-prog*
  (make-array 42 :element-type 'u32 :initial-contents
    '(#xE3A04601                        ; MOV R4, #0x00100000
      #xE3A00000 #xEF000003 #xE5840000  ; MOV R0,#0; SWI #3 (HalGet UID); STR R0,[R4,#0]
      #xE3A00001 #xEF000003 #xE5840004  ; MOV R0,#1; SWI #3 (width); STR R0,[R4,#4]
      #xE3A00002 #xEF000003 #xE5840008  ; MOV R0,#2; SWI #3 (height); STR R0,[R4,#8]
      #xE3A00A01 #xEF000004 #xE584000C  ; MOV R0,#4096; SWI #4 (ChunkCreate); STR R0,[R4,#12]
      #xE1A05000                        ; MOV R5, R0 (chunk ptr)
      #xE3A00A01 #xE3A01002 #xEF000008  ; MOV R0,#4096; MOV R1,#2; SWI #8 (AudioOpen)
      #xE1A00005 #xE3A01B02 #xEF000009  ; MOV R0,R5; MOV R1,#512; SWI #9 (AudioWrite)
      #xE5840010                        ; STR R0,[R4,#16]
      #xE3A0000F #xEF00000B             ; MOV R0,#0x00F (blue RGB444); SWI #11 (ScreenClear)
      #xE3A00000 #xE3A01000 #xE3A02C0F #xEF00000A ; (0,0) = 0xF00 red
      #xE3A000AF #xE3A01000 #xE3A020F0 #xEF00000A ; (175,0) = 0x0F0 green
      #xE3A00000 #xE3A010CF #xE3A02C0F #xE38220FF #xEF00000A ; (0,207) = 0xFFF white
      #xEF000005                        ; SWI #5 (ScreenFlush)
      #xE59F0008 #xE5840014             ; LDR R0, [PC+#8] (600D600Dh); STR R0, [R4,#20]
      #xE3A00000 #xE12FFF1E             ; MOV R0, #0; BX LR
      #x600D600D)))

(define-entry main "main" ()
  (ngage-reset)
  (dotimes (i (length *ng-prog*))
    (ng-write32 (+ +code-base+ (* i 4)) (aref *ng-prog* i)))
  (setq *ng-entry* +code-base+ *frame-limit* 0 *insn-limit* 10000)
  (ngage-boot)
  (ngage-run)
  (let ((sz (ngage-size))
        (h (ngage-frame-hash)))
    (declare (type u32 sz) (type u64 h))
    (say 0 "ngage: stop " (udec *ngage-stop*) " exit " (udec *exit-code*)
         " frames " (udec *frames*) " swi " (udec *symbian-calls*))
    (say 0 "size " (udec (ldb (byte 16 0) sz)) "x" (udec (ldb (byte 16 16) sz))
         " hash " (hex h 16))
    (say 0 "uid " (hex (ng-peek32 #x00100000) 8)
         " dim " (udec (ng-peek32 #x00100004)) "x" (udec (ng-peek32 #x00100008))
         " chunk " (hex (ng-peek32 #x0010000C) 8)
         " audio " (udec (ng-peek32 #x00100010))
         " sentinel " (hex (ng-peek32 #x00100014) 8))
    (say 0 "pixels " (hex (screen-pixel 0 0) 6) " " (hex (screen-pixel 175 0) 6) " "
         (hex (screen-pixel 0 207) 6) " " (hex (screen-pixel 50 50) 6))
    (say 0 "unmapped " (udec *ng-unmapped*)))
  0)
