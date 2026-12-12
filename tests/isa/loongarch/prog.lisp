;;;; prog.lisp - assembled LoongArch64 program (evaluated and lowered to C99).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.loongarch)

(defconstant +org+ #x10000)

(defparameter *prog*
  (coerce
   (la-asm-all
    '("addi.d $r4, $r0, 10"          ; 0:  r4 = 10 (loop counter)
      "addi.d $r5, $r0, 0"           ; 4:  r5 = 0  (sum)
      ;; loop (offset 8):
      "add.d $r5, $r5, $r4"          ; 8:  r5 += r4
      "addi.d $r4, $r4, -1"          ; 12: r4 -= 1
      "bnez $r4, -8"                 ; 16: while r4 != 0 goto 8  -> r5 = 55
      ;; call triple at +48 (pc=20 -> target=68):
      "bl 48"                        ; 20: r1 = 24, pc = 68 -> r6 = 165
      ;; bitfield + CRC + atomic test:
      "ori $r7, $r0, 0x100"          ; 24: r7 = 0x100 (scratch addr)
      "st.w $r6, $r7, 0"             ; 28: mem[0x100] = 165
      "ori $r8, $r0, 35"             ; 32: r8 = 35
      "amadd.w $r9, $r7, $r8"        ; 36: r9 = 165, mem[0x100] = 200
      "ld.w $r10, $r7, 0"            ; 40: r10 = 200
      ;; FP: f1 = double(55), f2 = double(200), f3 = 55*2 + 200 = 310
      "movgr2fr.w $f1, $r5"          ; 44
      "ffint.d.w $f1, $f1"           ; 48: f1 = 55.0
      "movgr2fr.w $f2, $r10"         ; 52
      "ffint.d.w $f2, $f2"           ; 56: f2 = 200.0
      "fadd.d $f3, $f1, $f1"         ; 60: f3 = 110.0
      "b 12"                         ; 64: jump over triple to 76
      ;; triple (offset 68): r6 = (r5 << 1) + r5 = 165
      "alsl.d $r6, $r5, $r5, 1"      ; 68
      "jirl $r0, $r1, 0"             ; 72: return to 24
      ;; finish (offset 76):
      "fadd.d $f3, $f3, $f2"         ; 76: f3 = 310.0
      "ftintrz.w.d $f4, $f3"         ; 80: f4 = 310
      "movfr2gr.s $r11, $f4"         ; 84: r11 = 310 (#x136)
      "break 0"))                    ; 88: halt cleanly
   'vector))
(declaim (type (simple-array (unsigned-byte 32) (23)) *prog*))

(defvar *cpu* (make-loongarch))
(declaim (type loongarch *cpu*))

(define-entry main "main" ()
  (let ((cpu *cpu*))
    (dotimes (i (length *prog*))
      (la-store 32 (+ +org+ (* 4 i)) (aref *prog* i)))
    (setf (loongarch-pc cpu) +org+
          (loongarch-exc cpu) +exc-none+)
    (let ((n (la-run cpu 500)))
      (host-write-string "ran ")
      (host-write-dec n)
      (host-write-string " exc ")
      (host-write-dec (loongarch-exc cpu))
      (host-newline))
    (host-write-string "r5=") (host-write-hex (aref (loongarch-r cpu) 5) 8)
    (host-write-string " r6=") (host-write-hex (aref (loongarch-r cpu) 6) 8)
    (host-write-string " r9=") (host-write-hex (aref (loongarch-r cpu) 9) 8)
    (host-write-string " r10=") (host-write-hex (aref (loongarch-r cpu) 10) 8)
    (host-write-string " r11=") (host-write-hex (aref (loongarch-r cpu) 11) 8)
    (host-newline)))

#-ctil (main)
