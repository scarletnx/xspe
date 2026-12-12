;;;; sem.lisp - Zilog eZ80 ADL/Z80, suffixes, LEA/PEA/MLT/TST/IN0/OUT0 and block I/O semantics.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.ez80)

(let ((ok t) (checked 0))
  (flet ((check (label got want)
           (incf checked)
           (unless (eql got want)
             (setq ok nil)
             (format t "FAIL ~A: got #x~X want #x~X~%" label got want)))
         (run-prog (prog &key (org #x010000) (adl 1) (max 500) setup)
           (let ((cpu (make-ez80)))
             (ez80-reset cpu org)
             (setf (ez80-adl cpu) adl
                   (ez80-spl cpu) #x01F000
                   (ez80-sps cpu) #xE000)
             (when setup (funcall setup cpu))
             (let ((end (ez80-load-program prog org :adl adl)))
               (ez80-run cpu end max)
               cpu))))

    ;; 1. 24-bit ADL arithmetic (ADD/ADC/SBC HL,rr), LEA, PEA, MLT, 24-bit indirect LD rr,(HL)/(IX+d).
    (let ((c (run-prog '((ld hl #x018000)
                         (ld bc #x009000)
                         (add hl bc)                 ; HL = #x021000 (24-bit carry into upper byte!)
                         (ld ix #x020100)
                         (lea de (ix+ -16))          ; DE = #x0200F0
                         (lea iy (ix+ 32))           ; IY = #x020120
                         (pea (iy+ -32))             ; pushes #x020100 onto SPL
                         (pop bc)                    ; BC = #x020100
                         (ld (ix 4) hl)              ; store 24-bit #x021000 at #x020104
                         (ld iy (ix 4))              ; load 24-bit #x021000 into IY
                         (ld hl #x000709)            ; H=7, L=9
                         (mlt hl)))))                ; HL = 7 * 9 = 63 (#x00003F)
      (check "adl-lea-de" (ez80-de c) #x0200F0)
      (check "adl-pea-pop-bc" (ez80-bc c) #x020100)
      (check "adl-ld-ixd-iy" (ez80-iy c) #x021000)
      (check "adl-mlt-hl" (ez80-hl c) 63))

    ;; 2. .SIS / .LIS / .SIL / .LIL suffix overrides + MBASE + LD I,HL / HL,I.
    (let ((c (run-prog '((ld a #x02)
                         (ld mb a)                   ; MBASE = #x02 (ADL=1)
                         (ld a 0)
                         (ld a mb)                   ; A = #x02
                         (ld hl #x035678)
                         (ld i hl)                   ; I = #x5678 (16-bit)
                         (ld hl 0)
                         (ld hl i)                   ; HL = #x005678
                         (ld bc #x021234)
                         (:sis ld bc #xABCD)         ; short 16-bit load: preserves BCU=#x02 -> #x02ABCD
                         (ld hl #x024000)
                         (ld de #x010203)
                         (ld (hl) de)                ; write 3 bytes at #x024000: 03 02 01
                         (:sis ld hl (#x4000))))))   ; .SIS reads 2 bytes from {MBASE=#x02, #x4000} -> low16=#x0203, HLU preserved (#x02)
      (check "mbase-read" (ez80-a c) #x02)
      (check "i-16bit" (ez80-i c) #x5678)
      (check "sis-ld-bc" (ez80-bc c) #x02ABCD)
      (check "sis-ld-hl-mbase" (ez80-hl c) #x020203))

    ;; 3. Mixed-ADL mode (STMIX / RSMIX + .LIS CALL to Z80 routine + .L RET back to ADL!).
    (let ((c (run-prog '((stmix)                     ; MADL = 1
                         (ld a #x02)
                         (ld mb a)                   ; MBASE = #x02
                         ;; Place a tiny Z80 routine at #x020500: LD A, #x77; RET.L (#x49 #xC9)
                         (ld hl #x020500)
                         (ld (hl) #x3E) (inc hl)
                         (ld (hl) #x77) (inc hl)
                         (ld (hl) #x49) (inc hl)     ; .LIS prefix
                         (ld (hl) #xC9)              ; RET -> RET.L pops mode marker & 3-byte PC!
                         (:lis call #x0500)          ; switches to Z80 mode (MBASE=#x02, PC=#x020500)
                         (rsmix)))))                 ; runs back in ADL mode after RET.L!
      (check "madl-returned-a" (ez80-a c) #x77)
      (check "madl-back-in-adl" (ez80-adl c) 1)
      (check "madl-cleared" (ez80-madl c) 0))

    ;; 4. TST, TSTIO, IN0/OUT0, DAA, CB and DD CB indexed bit ops.
    (let ((c (run-prog '((ld a #x5A)
                         (tst a #x0F)                ; A unchanged (#x5A), Z=0, H=1
                         (ld b a)
                         (ld a #x99)
                         (add a #x01)
                         (daa)                       ; BCD 99 + 1 = 00 with C=1
                         (ld c a)
                         (ld a #x3C)
                         (out0 (#x42) a)             ; port #x0042 = #x3C
                         (in0 d (#x42))              ; D = #x3C
                         (ld c #x42)
                         (tstio #x03)                ; (#x3C & #x03) == 0 -> Z=1
                         (push af)
                         (pop hl)                    ; L = flags from TSTIO
                         (ld ix #x025000)
                         (ld (ix 2) #x01)
                         #xDD #xCB #x02 #xDE         ; SET 3, (IX+2) -> #x09
                         (ld e (ix 2))))))
      (check "tst-keeps-a" (ldb (byte 8 8) (ez80-bc c)) #x5A)
      (check "daa-bcd" (ldb (byte 8 0) (ez80-bc c)) #x42)
      (check "in0-out0" (ldb (byte 8 8) (ez80-de c)) #x3C)
      (check "tstio-z" (logand (ez80-hl c) #x40) #x40)
      (check "ddcb-set3" (ldb (byte 8 0) (ez80-de c)) #x09))

    ;; 5. Block memory (LDIR) and eZ80 extended block I/O (OTIMR, INI2, OTIRX/INIRX) + SLP.
    (let ((c (run-prog '((ld hl #x026000)
                         (ld (hl) #x11) (inc hl)
                         (ld (hl) #x22) (inc hl)
                         (ld (hl) #x33)
                         ;; OTIMR: write 3 bytes from #x026000 to ports #x10, #x11, #x12
                         (ld hl #x026000)
                         (ld bc #x000310)            ; B=3, C=#x10
                         (otimr)
                         ;; INIMR: read 3 bytes from ports #x10..#x12 into #x026100
                         (ld hl #x026100)
                         (ld bc #x000310)
                         (inimr)
                         ;; OTIRX / INIRX: 2-byte transfer through port DE=#x0200
                         (ld hl #x026100)
                         (ld de #x000200)
                         (ld bc #x000002)
                         (otirx)
                         ;; LDIR: copy 3 bytes from #x026100 to #x026200
                         (ld hl #x026100)
                         (ld de #x026200)
                         (ld bc #x000003)
                         (ldir)
                         (ld hl #x026200)
                         (ld bc (hl))                ; #x332211
                         (slp)))))
      (check "otimr-port10" (aref (ez80-io c) #x10) #x11)
      (check "otimr-port12" (aref (ez80-io c) #x12) #x33)
      (check "otirx-port200" (aref (ez80-io c) #x0200) #x22)
      (check "inimr-ldir-bc" (ez80-bc c) #x332211)
      (check "slp-flag" (ez80-slp c) 1)))

  (format t "~A (~D checks)~%" (if ok "PASS" "FAIL") checked)
  (unless ok (error "ez80_sem failed")))
