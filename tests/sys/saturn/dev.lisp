;;;; dev.lisp - unit tests for Saturn dual SH-2, SH7604 DIVU/FRT, SCU DMA/IRQ, SMPC and VDP1/VDP2.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.saturn)

(defparameter *fail* 0)
(defun chk (name got want)
  (when (/= got want)
    (setq *fail* (+ *fail* 1))
    (format t "FAIL ~A: got ~8,'0X want ~8,'0X~%" name got want)))

(defun run-dev-tests ()
  (saturn-reset)
  ;; 1. WRAM-H, WRAM-L and cache-through mirror (0x2600xxxx <-> 0x0600xxxx)
  (sat-write32 #x26005000 #xCAFEBABE)
  (chk "wramh-mirror" (sat-read32 #x06005000) #xCAFEBABE)
  (sat-write32 #x20201000 #x12345678)
  (chk "wraml-mirror" (sat-read32 #x00201000) #x12345678)

  ;; 2. SH7604 Hardware Divider (100 / 7 = 14 rem 2)
  (sat-write32 #xFFFFFF00 7)
  (sat-write32 #xFFFFFF04 100)
  (chk "divu-quot" (sat-read32 #xFFFFFF14) 14)
  (chk "divu-rem"  (sat-read32 #xFFFFFF10) 2)

  ;; 3. SMPC SSHON / SSHOFF / INTBACK, Boot ROM read-only protection, and MINIT/SINIT FRT doorbells
  (chk "ssh2-off-init" *ssh2-on* 0)
  ;; Guest writes to Boot ROM (00000000h..0007FFFFh) are ignored (:rom); HLE BIOS stubs remain intact
  (let ((stub0 (sat-read32 #x00000400)))
    (declare (type u32 stub0))
    (sat-write32 #x00000400 #xDEADBEEF)
    (chk "bios-rom-ro" (sat-read32 #x00000400) stub0)
    (chk "bios-rom-ro-cnt" (wrap 32 *sat-unmapped*) 1)
    (setq *sat-unmapped* 0))
  (mem-write 32 (+ +bios-base+ 0) #x06006000)
  (mem-write 32 (+ +bios-base+ 4) #x060FC000)
  (sat-write8 #x2010001F #x02)          ; SSHON
  (chk "ssh2-on" *ssh2-on* 1)
  (chk "ssh2-pc" (sh-pc *ssh2*) #x06006000)
  (mem-write 32 (+ +bios-base+ 0) 0)
  (mem-write 32 (+ +bios-base+ 4) 0)
  (sat-write16 #x21000000 #x1234)       ; MINIT -> Slave FRT FTCSR bit 7
  (setq *active-sh2* 1)
  (chk "slave-frt-flag" (logand (sat-read8 #xFFFFFE11) #x80) #x80)
  (setq *active-sh2* 0)
  (sat-write8 #x2010001F #x03)          ; SSHOFF
  (chk "ssh2-off" *ssh2-on* 0)
  (setq *smpc-pad1* #xBEEF)
  ;; Hardware SMPC INTBACK: Phase A status report -> CONTINUE -> Phase B peripheral stream
  (sat-write8 #x20100063 #x01)          ; SF = 1 before issuing INTBACK
  (sat-write8 #x20100001 #x01)          ; IREG0: status request
  (sat-write8 #x20100003 #x08)          ; IREG1: PEN=1, 15-byte mode
  (sat-write8 #x20100005 #xF0)          ; IREG2: F0h
  (sat-write8 #x2010001F #x10)          ; INTBACK
  (chk "smpc-stat-sr"   (sat-read8 #x20100061) #x6F) ; PDL=1, NPE=1, P1/P2=3
  (chk "smpc-stat-sf"   (sat-read8 #x20100063) #x01) ; SF stays 1 across Phase A -> Phase B
  (chk "smpc-area"      (sat-read8 #x20100033) #x04) ; OREG9: NA area code
  (sat-write8 #x20100001 #x80)          ; IREG0: CONTINUE (bit 7 toggle)
  (chk "smpc-per-sr"    (sat-read8 #x20100061) #xC0) ; bit7=1 (periph), PDL=1, NPE=0
  (chk "smpc-per-sf"    (sat-read8 #x20100063) #x00) ; SF clears at end of Phase B
  (chk "smpc-port1-hdr" (sat-read8 #x20100021) #xF1) ; OREG0: direct, 1 conn
  (chk "smpc-pad-id"    (sat-read8 #x20100023) #x02) ; OREG1: Standard Pad (02h)
  (chk "smpc-pad-hi"    (sat-read8 #x20100025) #xBE) ; OREG2
  (chk "smpc-pad-lo"    (sat-read8 #x20100027) #xEF) ; OREG3
  (chk "smpc-port2-hdr" (sat-read8 #x20100029) #xF0) ; OREG4: unconnected

  ;; 3b. CD Block (CS2 at 25890000h / 25818000h) + SCU A-Bus Ext0 IRQ
  (sat-write16 #x25890008 #xFFFE)       ; clear CMOK (w0c)
  (sat-write16 #x2589000C #x0001)       ; HIRQMASK = CMOK
  (sat-write16 #x25890018 #x5000)       ; CR1: 50h Get Buffer Size
  (sat-write16 #x2589001C 0)
  (sat-write16 #x25890020 0)
  (sat-write16 #x25890024 0)            ; CR4 write dispatches command
  (chk "cdb-free-blks"  (sat-read16 #x2589001C) 200)
  (chk "cdb-max-flts"   (sat-read16 #x25890020) #x1800)
  (chk "cdb-max-blks"   (sat-read16 #x25890024) 200)
  (chk "cdb-abus-ist"   (logand (sat-read32 #x25FE00A4) #x00010000) #x00010000)
  (sat-write16 #x2589000C 0)            ; mask HIRQMASK
  (sat-write32 #x25FE00A8 1)            ; SCU AIACK clears A-Bus IST
  (chk "cdb-aiack-clr"  (logand (sat-read32 #x25FE00A4) #x00010000) 0)
  ;; Put Sector Data (64h) -> DTR write -> Get & Delete (63h) -> 32-bit DTR read at 25818000h
  (sat-write16 #x25890018 #x6400)       ; Put Sector Data: part 0, 1 sector
  (sat-write16 #x2589001C 0)
  (sat-write16 #x25890020 #x0000)
  (sat-write16 #x25890024 1)
  (sat-write32 #x25818000 #x12345678)
  (sat-write16 #x25890018 #x0600)       ; End Data Transfer
  (sat-write16 #x2589001C 0) (sat-write16 #x25890020 0) (sat-write16 #x25890024 0)
  (sat-write16 #x25890018 #x5100)       ; Get Sector Number (part 0)
  (sat-write16 #x2589001C 0) (sat-write16 #x25890020 0) (sat-write16 #x25890024 0)
  (chk "cdb-part0-cnt"  (sat-read16 #x25890024) 1)
  (sat-write16 #x25890018 #x6300)       ; Get Then Delete Sector Data (part 0, off 0, cnt 1)
  (sat-write16 #x2589001C 0) (sat-write16 #x25890020 0) (sat-write16 #x25890024 1)
  (chk "cdb-dtr-r32"    (sat-read32 #x25818000) #x12345678)
  (sat-write16 #x25890018 #x0600)       ; End Data Transfer -> deletes sector
  (sat-write16 #x2589001C 0) (sat-write16 #x25890020 0) (sat-write16 #x25890024 0)
  (sat-write16 #x25890018 #x5100)       ; Get Sector Number -> 0
  (sat-write16 #x2589001C 0) (sat-write16 #x25890020 0) (sat-write16 #x25890024 0)
  (chk "cdb-part0-del"  (sat-read16 #x25890024) 0)
  ;; Play Disc (10h) end-raw=#xFFFFFF keeps previous end and #x800000 (len 0) does not underflow
  (sat-write16 #x25890018 #x1080) (sat-write16 #x2589001C #x0096)
  (sat-write16 #x25890020 #x0080) (sat-write16 #x25890024 #x000A) ; 150..159
  (sat-write16 #x25890018 #x1080) (sat-write16 #x2589001C #x0096)
  (sat-write16 #x25890020 #x00FF) (sat-write16 #x25890024 #xFFFF) ; keep end = 159
  (chk "cdb-play-keep"  *cdb-play-end* 159)
  (sat-write16 #x25890018 #x1080) (sat-write16 #x2589001C #x0000)
  (sat-write16 #x25890020 #x0080) (sat-write16 #x25890024 #x0000) ; start=0, len=0 -> end=0
  (chk "cdb-play-len0"  *cdb-play-end* 0)
  ;; Move Sector Data (66h) succeeds even when buffer pool is 100% full (200/200 blocks)
  (sat-write16 #x25890018 #x6400) (sat-write16 #x2589001C 0)
  (sat-write16 #x25890020 #x0000) (sat-write16 #x25890024 200)    ; fill all 200 blocks in part 0
  (sat-write16 #x25890018 #x0600) (sat-write16 #x2589001C 0) (sat-write16 #x25890020 0) (sat-write16 #x25890024 0)
  (chk "cdb-pool-full"  *cdb-free-blocks* 0)
  (sat-write16 #x25890018 #x6601) (sat-write16 #x2589001C 0)
  (sat-write16 #x25890020 #x0000) (sat-write16 #x25890024 2)      ; move 2 sectors part 0 -> filter 1 (part 1)
  (sat-write16 #x25890018 #x5100) (sat-write16 #x2589001C 0) (sat-write16 #x25890020 #x0100) (sat-write16 #x25890024 0)
  (chk "cdb-move-full"  (sat-read16 #x25890024) 2)
  (sat-write16 #x25890018 #x48FC) (sat-write16 #x2589001C 0) (sat-write16 #x25890020 #xFF00) (sat-write16 #x25890024 0)
  (chk "cdb-reset-free" *cdb-free-blocks* 200)

  ;; 3c. Saturn BIOS HLE Work RAM table (06000300h..06000358h), Slave SSHON via vec 94h, BCR1 and FRT ICI
  (chk "bios-setuint-ptr" (sat-read32 #x06000300) #x00000814)
  (chk "bios-setsint-ptr" (sat-read32 #x06000310) #x0000081C)
  (chk "bios-chgsysck-ptr" (sat-read32 #x06000320) #x00000824)
  (chk "bios-getscuim"    (sat-read32 #x06000348) #x0000BFFF)
  (chk "bios-bupinit-ptr" (sat-read32 #x06000358) #x00000838)
  (chk "bios-2rdy"        (sat-read32 #x06000240) #x32524459)
  (chk "bcr1-master"      (sat-read32 #xFFFFFFE0) 0)
  (setq *active-sh2* 1)
  (chk "bcr1-slave"       (sat-read32 #xFFFFFFE0) #x8000)
  (setq *active-sh2* 0)
  ;; Install Slave entry via SYS_SETSINT(0x94, #x06006800) and trigger SSHON -> HLE Boot ROM Slave handoff
  (setf (aref (sh-r *msh2*) 4) #x94
        (aref (sh-r *msh2*) 5) #x06006800)
  (saturn-bios-call +bios-fn-setsint+)
  (chk "bios-slave-vec94" (sat-read32 #x06000250) #x06006800)
  (sat-write8 #x2010001F #x02)          ; SSHON
  (chk "ssh2-hle-pc"      (sh-pc *ssh2*) #x06006800)
  (chk "ssh2-hle-vbr"     (sh-vbr *ssh2*) #x06000400)
  (chk "ssh2-hle-sr"      (sh-sr *ssh2*) 0)
  (chk "ssh2-hle-2rds"    (sat-read32 #x06000244) #x32524453)
  (sat-write16 #x21000000 #x5678)       ; MINIT -> Slave FRT ICI (level 15, vec 64h)
  (chk "ssh2-frt-irq"     (sh-irq *ssh2*) 15)
  (chk "ssh2-frt-ivec"    (sh-ivec *ssh2*) #x64)
  (setq *active-sh2* 1)
  (sat-write8 #xFFFFFE11 #x00)          ; clear FTCSR.ICF -> clears Slave FRT IRQ
  (setq *active-sh2* 0)
  (chk "ssh2-frt-clr"     (sh-irq *ssh2*) 0)
  (sat-write8 #x2010001F #x03)          ; SSHOFF

  ;; 3d. M68EC000 sound CPU (isa.m68k) and SCSP (05B00000h): SNDON, SCILV0..2 IPL, MCIPD->SCU, DMA
  (sat-write32 #x25A00000 #x00010000)   ; initial M68K SSP
  (sat-write32 #x25A00004 #x00000100)   ; initial M68K PC
  (sat-write16 #x25A00100 #x31FC)       ; MOVE.W #$CAFE, ($0700).W
  (sat-write16 #x25A00102 #xCAFE)
  (sat-write16 #x25A00104 #x0700)
  (sat-write16 #x25A00106 #x4E72)       ; STOP #$2700
  (sat-write16 #x25A00108 #x2700)
  (sat-write8 #x2010001F #x06)          ; SMPC SNDON
  (scsp-scanline)
  (chk "m68k-snd-wrote" (sat-read16 #x25A00700) #xCAFE)
  ;; M68EC000 STOP halts cleanly without spinning 32x per sample or inflating *m68k-insns*
  (let ((before-insns *m68k-insns*))
    (declare (type u64 before-insns))
    (scsp-tick-sample)
    (chk "m68k-stop-idle" (wrap 32 (- *m68k-insns* before-insns)) 0))
  ;; #x400 (MEM4MB/DAC18B/MVOL, VER masked 0) & #x402 (RBL/RBP) 16-bit/8-bit R/W + 1 MiB SH-2 mirror
  (sat-write16 #x25B00400 #xFFFF)
  (chk "scsp-400-r16"   (sat-read16 #x25B00400) #x030F)
  (sat-write8  #x25B00401 #x0A)
  (chk "scsp-400-w8"    (sat-read16 #x25B01400) #x030A) ; mirrored at +1000h
  (sat-write16 #x25B00402 #x0155)
  (chk "scsp-402-r16"   (sat-read16 #x25B00402) #x0155)
  (sat-write8  #x25B00403 #x7A)
  (chk "scsp-402-w8"    (sat-read16 #x25B01402) #x017A)
  ;; Timer A (#x418) loads directly into counter: FFh with ctl=0 fires SCIPD bit 6 on the very next sample
  (sat-write16 #x25B00422 #x07FF)       ; SCIRE clear all
  (sat-write16 #x25B00418 #x00FF)       ; TACTL=0, TIMA=FFh
  (scsp-tick-sample)
  (chk "scsp-tima-irq"  (logand (sat-read16 #x25B00420) #x0040) #x0040)
  ;; SCILV0..2 -> 68k IPL 3 on manual CPU IRQ bit 5 (0020h)
  (sat-write16 #x25B00422 #x07FF)       ; SCIRE clear all
  (sat-write16 #x25B00424 #x0020)       ; SCILV0 bit 5 = 1
  (sat-write16 #x25B00426 #x0020)       ; SCILV1 bit 5 = 1
  (sat-write16 #x25B00428 #x0000)       ; SCILV2 bit 5 = 0 -> IPL 3
  (sat-write16 #x25B0041E #x0020)       ; SCIEB bit 5
  (sat-write16 #x25B00420 #x0020)       ; SCIPD W1S bit 5
  (chk "scsp-68k-ipl"   (m68k-irq *m68k*) 3)
  (sat-write16 #x25B00422 #x0020)       ; SCIRE clear bit 5
  (chk "scsp-68k-clr"   (m68k-irq *m68k*) 0)
  ;; MCIEB/MCIPD bit 5 -> SCU IST bit 6 (0040h, vec 46h) rising-edge only (no re-trigger while held high)
  (sat-write16 #x25B0042E #x07FF)       ; MCIRE clear all
  (sat-write32 #x25FE00A4 #xFFFFFFBF)   ; clear SCU IST bit 6
  (sat-write16 #x25B0042A #x0020)       ; MCIEB bit 5
  (sat-write16 #x25B0042C #x0020)       ; MCIPD W1S bit 5 -> 0->1 edge raises SCU bit 6
  (chk "scsp-scu-ist"   (logand (sat-read32 #x25FE00A4) #x0040) #x0040)
  (sat-write32 #x25FE00A4 #xFFFFFFBF)   ; clear SCU IST bit 6 while MCIPD remains high
  (scsp-tick-sample)                    ; sample tick must NOT spuriously re-set SCU IST bit 6
  (chk "scsp-scu-edge"  (logand (sat-read32 #x25FE00A4) #x0040) 0)
  (sat-write16 #x25B0042E #x0020)       ; MCIRE drops line 1->0
  (sat-write16 #x25B0042C #x0020)       ; MCIPD W1S raises 0->1 again
  (chk "scsp-scu-rearm" (logand (sat-read32 #x25FE00A4) #x0040) #x0040)
  (sat-write16 #x25B0042E #x07FF)
  ;; SCSP DMA: Sound RAM 2000h -> SCSP reg 0000h (KYONEX+KYONB=1800h) routes through scsp-write16
  (sat-write16 #x25A02000 #x1800)
  (sat-write16 #x25B00412 #x2000)       ; DMEA lo
  (sat-write16 #x25B00414 #x0000)       ; DMEA hi=0, DRGA=0000h (slot 0 ctrl)
  (sat-write16 #x25B00416 #x1002)       ; DEXE=1, DTLG=2
  (chk "scsp-dma-reg"   (sat-read16 #x25B00000) #x0800) ; KYONEX auto-cleared, KYONB kept
  (chk "scsp-dma-kyon"  (logand *scsp-key-on* 1) 1)
  (chk "scsp-dma-irq"   (logand (sat-read16 #x25B00420) #x0010) #x0010)
  (sat-write8 #x2010001F #x07)          ; SMPC SNDOFF

  ;; 3e. CD Block BFUL backpressure holds *cdb-fad* during PLAY when 200-block pool is full
  (sat-write16 #x25890018 #x6400) (sat-write16 #x2589001C 0)
  (sat-write16 #x25890020 #x0000) (sat-write16 #x25890024 200)
  (sat-write16 #x25890018 #x0600) (sat-write16 #x2589001C 0) (sat-write16 #x25890020 0) (sat-write16 #x25890024 0)
  (let ((saved-open *cdisc-open*))
    (declare (type u8 saved-open))
    (setq *cdisc-open* 1 *cdb-status* +cdb-stat-play+ *cdb-cddev-con* 0
          *cdb-fad* 300 *cdb-play-end* 310 *cdb-play-lines* 99)
    (cdb-tick)
    (chk "cdb-bful-hold" *cdb-fad* 300)
    (chk "cdb-bful-hirq" (logand *cdb-hirq* +hirq-bful+) +hirq-bful+)
    (setq *cdisc-open* saved-open *cdb-status* +cdb-stat-nodisc+ *cdb-cddev-con* #xFF))
  (sat-write16 #x25890018 #x48FC) (sat-write16 #x2589001C 0) (sat-write16 #x25890020 #xFF00) (sat-write16 #x25890024 0)

  ;; 3f. CD Block track-end play bounds (pregap exclusion) and audio-speed POSTGAP playback
  (macrolet ((put-str (dst s)
               (let ((n (length s)))
                 `(progn
                    ,@(loop for i below n collect `(mem-write 8 (+ ,dst ,i) ,(char-code (char s i))))
                    ,n))))
    (macrolet ((write-tmp (path-buf name-str data-buf data-len)
                 `(let* ((nlen (put-str ,path-buf ,name-str))
                         (h (host-file-create ,path-buf nlen)))
                    (declare (type u32 nlen) (type s32 h))
                    (when (>= h 0)
                      (host-file-write h 0 ,data-buf ,data-len)
                      (host-file-close h))
                    nil))
               (rm-tmp (path-buf name-str)
                 `(let ((nlen (put-str ,path-buf ,name-str)))
                    (declare (type u32 nlen))
                    (host-file-remove ,path-buf nlen)
                    nil)))
      (let* ((saved-top *stage-top*)
             (path (stage-alloc 512))
             (txt (stage-alloc 2048))
             (zbuf (stage-alloc (* 2 2352))))
        (declare (type u32 saved-top path txt zbuf))
        (guest-zero zbuf (* 2 2352))
        (write-tmp path "satdev-t1.bin" zbuf 2352)
        (write-tmp path "satdev-t2.bin" zbuf (* 2 2352))
        (write-tmp path "satdev-t3.bin" zbuf 2352)
        (let ((clen (put-str txt
                      "FILE \"satdev-t1.bin\" BINARY
  TRACK 01 MODE1/2352
    INDEX 01 00:00:00
FILE \"satdev-t2.bin\" BINARY
  TRACK 02 AUDIO
    PREGAP 00:00:02
    INDEX 01 00:00:00
FILE \"satdev-t3.bin\" BINARY
  TRACK 03 AUDIO
    INDEX 01 00:00:00
")))
          (declare (type u32 clen))
          (write-tmp path "satdev-pg.cue" txt clen))
        (let ((nlen (put-str path "satdev-pg.cue")))
          (declare (type u32 nlen))
          (chk "cdb-pg-cue-open" (wrap 32 (cdisc-open-path path nlen)) 0))
        ;; Play Track 2 to end of Track 2: excludes Track 2 pregap and stops at inclusive last sector (154)
        (sat-write16 #x25890018 #x1000) (sat-write16 #x2589001C #x0201)
        (sat-write16 #x25890020 #x0000) (sat-write16 #x25890024 #x02FF)
        (chk "cdb-play-tr2-start" *cdb-play-start* 153)
        (chk "cdb-play-tr2-end"   *cdb-play-end* 154)
        ;; Play to lead-out (#xAA): stops at inclusive last disc sector (*cdisc-end* - 1 = 155)
        (sat-write16 #x25890018 #x1000) (sat-write16 #x2589001C #x0101)
        (sat-write16 #x25890020 #x0000) (sat-write16 #x25890024 #xAA00)
        (chk "cdb-play-leadout-end" *cdb-play-end* 155)
        (cdisc-close)

        ;; Audio POSTGAP (FAD 153..154 between Track 2 Audio and Track 3 Audio) runs at 210 lines/sec without BFUL
        (let ((glen (put-str txt
                      "3
1 0 4 2352 satdev-t1.bin 0
2 1 0 2352 satdev-t2.bin 0
3 5 0 2352 satdev-t3.bin 0
")))
          (declare (type u32 glen))
          (write-tmp path "satdev-gap.gdi" txt glen))
        (let ((nlen (put-str path "satdev-gap.gdi")))
          (declare (type u32 nlen))
          (chk "cdb-gap-gdi-open" (wrap 32 (cdisc-open-path path nlen)) 0))
        (chk "cdb-gap-tr153" (cdisc-track-of 153) 0)
        (sat-write16 #x25890018 #x6400) (sat-write16 #x2589001C 0)
        (sat-write16 #x25890020 #x0000) (sat-write16 #x25890024 200)
        (sat-write16 #x25890018 #x0600) (sat-write16 #x2589001C 0) (sat-write16 #x25890020 0) (sat-write16 #x25890024 0)
        (sat-write16 #x25890008 #x0000)
        (setq *cdb-status* +cdb-stat-play+ *cdb-cddev-con* 0
              *cdb-fad* 153 *cdb-play-end* 155 *cdb-play-lines* 99)
        (cdb-tick)
        (chk "cdb-postgap-hold100"   *cdb-fad* 153)
        (chk "cdb-postgap-nobful100" (logand *cdb-hirq* +hirq-bful+) 0)
        (setq *cdb-play-lines* 209)
        (cdb-tick)
        (chk "cdb-postgap-adv210"    *cdb-fad* 154)
        (chk "cdb-postgap-nobful210" (logand *cdb-hirq* +hirq-bful+) 0)
        ;; Lead-out (>= *cdisc-end*) still uses data speed / BFUL backpressure
        (setq *cdb-fad* 156 *cdb-play-end* 160 *cdb-play-lines* 99)
        (cdb-tick)
        (chk "cdb-leadout-hold" *cdb-fad* 156)
        (chk "cdb-leadout-bful" (logand *cdb-hirq* +hirq-bful+) +hirq-bful+)
        (cdisc-close)

        ;; Gap after a DATA track (Track 1 Data -> gap -> Track 2 Audio) still uses data speed / BFUL
        (let ((glen (put-str txt
                      "2
1 0 4 2352 satdev-t1.bin 0
2 3 0 2352 satdev-t3.bin 0
")))
          (declare (type u32 glen))
          (write-tmp path "satdev-dgap.gdi" txt glen))
        (let ((nlen (put-str path "satdev-dgap.gdi")))
          (declare (type u32 nlen))
          (chk "cdb-dgap-gdi-open" (wrap 32 (cdisc-open-path path nlen)) 0))
        (sat-write16 #x25890008 #x0000)
        (setq *cdb-status* +cdb-stat-play+ *cdb-cddev-con* 0
              *cdb-fad* 151 *cdb-play-end* 153 *cdb-play-lines* 99)
        (cdb-tick)
        (chk "cdb-dgap-hold" *cdb-fad* 151)
        (chk "cdb-dgap-bful" (logand *cdb-hirq* +hirq-bful+) +hirq-bful+)
        (cdisc-close)

        (cdb-reset)
        (rm-tmp path "satdev-t1.bin")
        (rm-tmp path "satdev-t2.bin")
        (rm-tmp path "satdev-t3.bin")
        (rm-tmp path "satdev-pg.cue")
        (rm-tmp path "satdev-gap.gdi")
        (rm-tmp path "satdev-dgap.gdi")
        (setq *cdisc-sec-buf* 0 *stage-top* saved-top))))

  ;; 4. SCU DMA Channel 0 synchronous transfer + SCU VER
  (chk "scu-ver" (sat-read32 #x25FE00C8) 4)
  (sat-write32 #x06010000 #x11223344)
  (sat-write32 #x06010004 #x55667788)
  (sat-write32 #x25FE0000 #x06010000)   ; D0R
  (sat-write32 #x25FE0004 #x05C00000)   ; D0W (VDP1 VRAM)
  (sat-write32 #x25FE0008 8)            ; D0C
  (sat-write32 #x25FE000C #x00000102)   ; D0AD (+4/+4)
  (sat-write32 #x25FE0010 #x00000101)   ; D0EN: enable + start
  (chk "dma-w0" (sat-read32 #x05C00000) #x11223344)
  (chk "dma-w1" (sat-read32 #x05C00004) #x55667788)
  (chk "dma-cnt" *scu-dma-count* 1)

  ;; 4b. SCU Indirect DMA (DXMD bit 24) reads 3-word descriptors from DXW (*dma-dst*), not DXR
  (sat-write32 #x06012000 #xAABBCCDD)   ; source payload 1
  (sat-write32 #x06012010 #x55667799)   ; source payload 2
  (sat-write32 #x06013000 0) (sat-write32 #x06013004 0) (sat-write32 #x06013008 0) ; zeroed D0R decoy
  ;; 2-entry indirect table at 06014000h: (cnt, dst, src), bit 31 of src ends table
  (sat-write32 #x06014000 4)
  (sat-write32 #x06014004 #x05C00080)
  (sat-write32 #x06014008 #x06012000)
  (sat-write32 #x0601400C 4)
  (sat-write32 #x06014010 #x05C00084)
  (sat-write32 #x06014014 #x86012010)   ; bit 31 = end of indirect table
  (sat-write32 #x25FE0000 #x06013000)   ; D0R decoy (ignored in indirect mode)
  (sat-write32 #x25FE0004 #x06014000)   ; D0W = indirect table address
  (sat-write32 #x25FE000C #x00000102)   ; D0AD (+4/+4)
  (sat-write32 #x25FE0014 #x01000007)   ; D0MD: indirect mode (bit 24)
  (sat-write32 #x25FE0010 #x00000101)   ; D0EN: enable + start
  (chk "dma-ind-w0" (sat-read32 #x05C00080) #xAABBCCDD)
  (chk "dma-ind-w1" (sat-read32 #x05C00084) #x55667799)
  (chk "dma-ind-cnt" *scu-dma-count* 2)
  (sat-write32 #x25FE0014 #x00000007)   ; restore direct mode

  ;; 4c. Declarative HID pad (saturn-pad-set): idle = FFFFh, Start (bit 3->11) + Up (bit 4->12)
  (saturn-pad-set (ash 1 32))
  (chk "hid-pad-idle" *smpc-pad1* #xFFFF)
  (saturn-pad-set (logior (ash 1 32) (ash 1 3) (ash 1 4)))
  (chk "hid-pad-start-up" *smpc-pad1* #xE7FF)
  (saturn-pad-set (ash 1 32))

  ;; 5. VDP2 Back Screen + VDP1 Polygon compositing
  (sat-write16 #x05E00000 #xFC00)       ; pure blue BGR555 at VDP2 VRAM 0
  (sat-write16 #x25F800AC 0)            ; BKTAU
  (sat-write16 #x25F800AE 0)            ; BKTAL
  (sat-write16 #x25F80000 #x8000)       ; TVMD: DISP=1, 320x224
  ;; VDP1 command 0: System Clip (0,0)-(319,223)
  (sat-write16 #x05C00000 #x0009)
  (sat-write16 #x05C00014 319)
  (sat-write16 #x05C00016 223)
  ;; VDP1 command 1: Red Polygon (#x801F) at (10,10)-(30,30)
  (sat-write16 #x05C00020 #x0004)
  (sat-write16 #x05C00026 #x801F)
  (sat-write16 #x05C0002C 10) (sat-write16 #x05C0002E 10)
  (sat-write16 #x05C00030 30) (sat-write16 #x05C00032 10)
  (sat-write16 #x05C00034 30) (sat-write16 #x05C00036 30)
  (sat-write16 #x05C00038 10) (sat-write16 #x05C0003A 30)
  ;; VDP1 command 2: End of Command List
  (sat-write16 #x05C00040 #x8000)
  (sat-write16 #x25D00004 1)            ; PTMR=1 trigger (draws into Draw FB)
  (chk "vdp1-edsr" (logand (sat-read16 #x25D00010) 2) 2)
  (vdp1-vblank-out)                    ; 1-cycle auto swap -> Display FB now holds red polygon
  (vdp2-render-frame)
  (chk "vdp2-bg-blue" (screen-pixel 0 0) #x0000FF)
  (chk "vdp1-poly-red" (screen-pixel 20 20) #xFF0000)

  ;; 6. The same sprite is an end marker with bit 15 set. Only the second list draws it.
  (sat-write16 #x05C00000 #x8000)
  (sat-write16 #x05C00004 #x0028)       ; 16-bit dots
  (sat-write16 #x05C00008 #x0020)       ; texture at byte 0x100
  (sat-write16 #x05C0000A #x0101)       ; eight dots, one row
  (sat-write16 #x05C0000C 0)
  (sat-write16 #x05C0000E 0)
  (sat-write16 #x05C00020 #x8000)
  (sat-write16 #x05C00100 #x83E0)
  (sat-write16 #x25D00006 #x801F)
  (vdp1-vblank-in) (vdp1-vblank-out)   ; erase Display FB to #x801F & swap into Draw FB
  (sat-write16 #x25D00004 1)
  (chk "end-skips-sprite" (sat-read16 #x05C80000) #x801F)
  (chk "end-count" *vdp1-cmds-run* 2)
  (sat-write16 #x05C00000 0)
  (sat-write16 #x25D00004 1)
  (chk "normal-sprite" (sat-read16 #x05C80000) #x83E0)
  (chk "sprite-count" *vdp1-cmds-run* 3)

  ;; 7. VDP1 CM=0..4, DIR H-flip, User Clip (8h), Scaled/Distorted/Polyline/Line and JP Call/Return
  (vdp-reset)
  (sat-write16 #x25D00006 #x0000)       ; EWDR = 0 (clear FB)
  ;; Cmd 0 (0000h): System Clip (0,0)-(319,223)
  (sat-write16 #x05C00000 #x0009) (sat-write16 #x05C00014 319) (sat-write16 #x05C00016 223)
  ;; Cmd 1 (0020h): User Clip (4,4)-(20,20)
  (sat-write16 #x05C00020 #x0008)
  (sat-write16 #x05C0002C 4) (sat-write16 #x05C0002E 4)
  (sat-write16 #x05C00034 20) (sat-write16 #x05C00036 20)
  ;; Cmd 2 (0040h): CM=1 4bpp LUT normal sprite (8x1) at (0,0), LUT at byte 200h, tex at 100h
  (sat-write16 #x05C00100 #x1200)       ; nibbles 1, 2, 0, 0
  (sat-write16 #x05C00202 #x801F)       ; LUT[1] = red
  (sat-write16 #x05C00204 #x83E0)       ; LUT[2] = green
  (sat-write16 #x05C00040 #x0000)       ; COMM=0 normal sprite
  (sat-write16 #x05C00044 #x0008)       ; CM=1 (4bpp LUT)
  (sat-write16 #x05C00046 #x0040)       ; CMDCOLR = 40h -> byte 200h
  (sat-write16 #x05C00048 #x0020)       ; CMDSRCA = 20h -> byte 100h
  (sat-write16 #x05C0004A #x0101)       ; 8x1
  (sat-write16 #x05C0004C 0) (sat-write16 #x05C0004E 0)
  ;; Cmd 3 (0060h): Distorted sprite (2h) with User Clip + DIR H-flip, drawing CM=1 into (2,6)-(9,6)
  (sat-write16 #x05C00060 #x0012)       ; COMM=2 distorted sprite, DIR=H-flip (bit 4)
  (sat-write16 #x05C00064 #x0408)       ; CLIP=1 (bit 10), CM=1
  (sat-write16 #x05C00066 #x0040) (sat-write16 #x05C00068 #x0020) (sat-write16 #x05C0006A #x0101)
  (sat-write16 #x05C0006C 2) (sat-write16 #x05C0006E 6)
  (sat-write16 #x05C00070 9) (sat-write16 #x05C00072 6)
  (sat-write16 #x05C00074 9) (sat-write16 #x05C00076 6)
  (sat-write16 #x05C00078 2) (sat-write16 #x05C0007A 6)
  ;; Cmd 4 (0080h): JP=2 Draw + Call subroutine at link=0018h (18h * 8 = byte C0h)
  (sat-write16 #x05C00080 #x2006)       ; JP=2 (Call), COMM=6 (Line) from (10,10)-(12,10)
  (sat-write16 #x05C00082 #x0018)       ; CMDLINK -> 18h * 8 = C0h
  (sat-write16 #x05C00084 #x0000)       ; CMDPMOD = 0 (plain replace)
  (sat-write16 #x05C00086 #xFC00)       ; blue
  (sat-write16 #x05C0008C 10) (sat-write16 #x05C0008E 10)
  (sat-write16 #x05C00090 12) (sat-write16 #x05C00092 10)
  ;; Cmd 5 (00A0h): End of Command List (reached after Return from C0h)
  (sat-write16 #x05C000A0 #x8000)
  ;; Subroutine at 00C0h: JP=3 Draw + Return, COMM=6 Line (10,12)-(10,12) yellow (#x83FF)
  (sat-write16 #x05C000C0 #x3006)
  (sat-write16 #x05C000C6 #x83FF)
  (sat-write16 #x05C000CC 10) (sat-write16 #x05C000CE 12)
  (sat-write16 #x05C000D0 10) (sat-write16 #x05C000D2 12)
  (sat-write16 #x25D00004 1)
  (chk "vdp1-cm1-px0" (sat-read16 #x05C80000) #x801F) ; nib 1 -> red
  (chk "vdp1-cm1-px1" (sat-read16 #x05C80002) #x83E0) ; nib 2 -> green
  (chk "vdp1-uclip-out" (sat-read16 (+ #x05C80000 (* 6 1024) (* 2 2))) 0)      ; x=2 clipped out (<4)
  (chk "vdp1-hflip-in"  (sat-read16 (+ #x05C80000 (* 6 1024) (* 9 2))) #x801F) ; u=0 flipped to x=9 -> red
  (chk "vdp1-line"      (sat-read16 (+ #x05C80000 (* 10 1024) (* 11 2))) #xFC00)
  (chk "vdp1-call-ret"  (sat-read16 (+ #x05C80000 (* 12 1024) (* 10 2))) #x83FF)

  ;; 7b. Normal sprite (0h) DIR+CLIP, 1-row degenerate quad (no double-plot), and Scaled Sprite (1h) ZP=Left width
  (vdp-reset)
  (sat-write16 #x25D00006 #x0000)
  ;; 8x2 CM=1 texture at byte 100h: row 0 = nib 1 (red), row 1 = nib 2 (green)
  (sat-write16 #x05C00100 #x1000) (sat-write16 #x05C00102 #x0000)
  (sat-write16 #x05C00104 #x2222) (sat-write16 #x05C00106 #x2222)
  ;; Cmd 0: System Clip (0,0)-(319,223); Cmd 1: User Clip (4,4)-(20,20)
  (sat-write16 #x05C00000 #x0009) (sat-write16 #x05C00014 319) (sat-write16 #x05C00016 223)
  (sat-write16 #x05C00020 #x0008) (sat-write16 #x05C0002C 4) (sat-write16 #x05C0002E 4)
  (sat-write16 #x05C00034 20) (sat-write16 #x05C00036 20)
  ;; Cmd 2: Normal sprite (0h) with DIR=H-flip (#x10) and CLIP=1 (#x408) at (2,8) -> x=2 clipped, x=9 gets u=0 red
  (sat-write16 #x05C00040 #x0010) (sat-write16 #x05C00044 #x0408)
  (sat-write16 #x05C00046 #x0040) (sat-write16 #x05C00048 #x0020) (sat-write16 #x05C0004A #x0101)
  (sat-write16 #x05C0004C 2) (sat-write16 #x05C0004E 8)
  ;; Cmd 3: 1-row degenerate distorted sprite (2h) of 8x2 tex at y=14 -> must plot row 0 (red), not row 1 (green)
  (sat-write16 #x05C00060 #x0002) (sat-write16 #x05C00064 #x0008)
  (sat-write16 #x05C00066 #x0040) (sat-write16 #x05C00068 #x0020) (sat-write16 #x05C0006A #x0102)
  (sat-write16 #x05C0006C 10) (sat-write16 #x05C0006E 14)
  (sat-write16 #x05C00070 17) (sat-write16 #x05C00072 14)
  (sat-write16 #x05C00074 17) (sat-write16 #x05C00076 14)
  (sat-write16 #x05C00078 10) (sat-write16 #x05C0007A 14)
  ;; Cmd 4: Scaled sprite (1h) ZP=Left/Top (#x0501), CMDXB=4, CMDYB=1 at (10,16), solid red 16bpp tex at 120h
  (dotimes (i 8) (sat-write16 (+ #x05C00120 (* i 2)) #x801F))
  (sat-write16 #x05C00080 #x0501) (sat-write16 #x05C00084 #x0028)
  (sat-write16 #x05C00088 #x0024) (sat-write16 #x05C0008A #x0101)
  (sat-write16 #x05C0008C 10) (sat-write16 #x05C0008E 16)
  (sat-write16 #x05C00090 4)  (sat-write16 #x05C00092 1)
  ;; Cmd 5: End
  (sat-write16 #x05C000A0 #x8000)
  (sat-write16 #x25D00004 1)
  (chk "vdp1-norm-uclip"  (sat-read16 (+ #x05C80000 (* 8 1024) (* 2 2))) 0)
  (chk "vdp1-norm-hflip"  (sat-read16 (+ #x05C80000 (* 8 1024) (* 9 2))) #x801F)
  (chk "vdp1-1row-nodeg"  (sat-read16 (+ #x05C80000 (* 14 1024) (* 10 2))) #x801F)
  (chk "vdp1-scale-last"  (sat-read16 (+ #x05C80000 (* 16 1024) (* 13 2))) #x801F)
  (chk "vdp1-scale-after" (sat-read16 (+ #x05C80000 (* 16 1024) (* 14 2))) 0)

  ;; 8. VDP2 16.77M XBGR8888 bitmap + 4bpp NBG1 cell + CRMD 24-bit CRAM + Window 0
  (vdp-reset)
  (guest-zero +vdp1-fb+ #x40000)
  (sat-write16 #x25F80000 #x8000)       ; TVMD: DISP=1, 320x224
  (sat-write16 #x25F8000E #x2000)       ; RAMCTL: CRMD=2 (24-bit CRAM)
  (sat-write16 #x25F80020 #x0003)       ; BGON: NBG0 + NBG1
  (sat-write16 #x25F80028 #x0042)       ; CHCTLA: NBG0 16M bitmap (N0CHCN=4, N0BMEN=1), NBG1 4bpp 8x8 cell
  (sat-write16 #x25F80032 #x8000)       ; PNCN1: 1-word pattern name
  (sat-write16 #x25F8003C #x0000)       ; MPOFN = 0
  (sat-write16 #x25F80044 #x0101)       ; MPABN1: page 1 (word 1000h = byte 2000h)
  (sat-write16 #x25F800F8 #x0502)       ; PRINA: NBG0 prio 2, NBG1 prio 5 (NBG1 in front)
  ;; NBG0 16M XBGR8888 pixel (0,0) = opaque pure red (B=0, G=0, R=FF -> 8000_00FFh)
  (sat-write32 #x05E00000 #x800000FF)
  ;; NBG1 cell map at byte 2000h: tile 16 (word 100h = byte 200h), pal 0; pixel (0,0) nib=1, (1,0) nib=0
  (sat-write16 #x05E02000 #x0010)
  (sat-write16 #x05E00200 #x1000)
  ;; 24-bit CRAM[1] at byte 4..7 = pure green (0000_FF00h)
  (sat-write32 #x05F00004 #x0000FF00)
  ;; Window 0 clips NBG0 to x=[0..0] (WPSX0=0, WPEX0=1, WPSY0=0, WPEY0=0, WCTLA=0003h)
  (sat-write16 #x25F800C0 0) (sat-write16 #x25F800C2 0)
  (sat-write16 #x25F800C4 1) (sat-write16 #x25F800C6 0)
  (sat-write16 #x25F800D0 #x0003)
  ;; Also put opaque red at NBG0 (2,0) — must be clipped out by Window 0
  (sat-write32 #x05E00008 #x800000FF)
  (vdp2-render-frame)
  (chk "vdp2-nbg1-prio" (screen-pixel 0 0) #x00FF00) ; NBG1 (prio 5) over NBG0 (prio 2), 24-bit CRAM green
  (chk "vdp2-win0-clip" (screen-pixel 2 0) #x000000) ; NBG0 (2,0) clipped outside Window 0
  ;; Disable NBG1 -> NBG0 16M XBGR8888 red shows at (0,0)
  (sat-write16 #x25F80020 #x0001)
  (vdp2-render-frame)
  (chk "vdp2-nbg0-16m"  (screen-pixel 0 0) #xFF0000)

  ;; 8b. VDP2 BMPNA/CRAOFA on nbg0-256 + nbg0-cell LSTA0/VCSTA0 + LWTA0 line window
  (vdp-reset)
  (guest-zero +vdp2-vram+ #x8000)
  (sat-write16 #x25F80000 #x8000)       ; TVMD: DISP=1, 320x224
  (sat-write16 #x25F8000E #x1000)       ; RAMCTL: CRMD=1 (2048x15-bit CRAM)
  (sat-write16 #x25F80020 #x0001)       ; BGON: NBG0
  (sat-write16 #x25F80028 #x0012)       ; CHCTLA: NBG0 256-col bitmap (N0CHCN=1, N0BMEN=1)
  (sat-write16 #x25F8002C #x0001)       ; BMPNA: N0BMP = 1 (+256)
  (sat-write16 #x25F800E4 #x0002)       ; CRAOFA: N0CAOS = 2 (+512 -> logior = 768)
  (sat-write16 #x25F800F8 #x0004)       ; PRINA: NBG0 prio 4
  (sat-write16 #x05E00000 #x0100)       ; pixel (0,0) = index 1
  (sat-write16 (+ #x05F00000 (* (+ 768 1) 2)) #xFC00) ; CRAM[769] = pure blue
  (vdp2-render-frame)
  (chk "vdp2-bmpna-craofa" (screen-pixel 0 0) #x0000FF)
  ;; Clear VRAM word 0 (back screen colour) before switching NBG0 to 4bpp 8x8 cell + LSTA0/VCSTA0 + LWTA0
  (sat-write16 #x05E00000 0)
  (sat-write16 #x25F80028 #x0000)       ; CHCTLA: NBG0 4bpp 8x8 cell
  (sat-write16 #x25F80030 #x8000)       ; PNCN0: 1-word pattern name
  (sat-write16 #x25F80040 #x0101)       ; MPABN0: page 1 (word 1000h = byte 2000h)
  (sat-write16 #x25F800E4 #x0000)       ; CRAOFA = 0
  ;; Tile 16 at word 100h (byte 200h): row 0 = nib 1 (red), row 1 = nib 2 (green)
  (sat-write16 #x05E00200 #x1111) (sat-write16 #x05E00202 #x1111)
  (sat-write16 #x05E00204 #x2222) (sat-write16 #x05E00206 #x2222)
  ;; Page 1 tile (1,0) and (2,0) = tile 16
  (sat-write16 #x05E02002 #x0010) (sat-write16 #x05E02004 #x0010)
  (sat-write16 (+ #x05F00000 2) #x801F) ; CRAM[1] = red
  (sat-write16 (+ #x05F00000 4) #x83E0) ; CRAM[2] = green
  ;; SCRCTL: N0VCSC(1) + N0LSCX(2) + N0LSCY(4) = 7; LSTA0 = word 1800h (byte 3000h), VCSTA0 = word 1900h (byte 3200h)
  (sat-write16 #x25F8009A #x0007)
  (sat-write16 #x25F8009C #x0000) (sat-write16 #x25F8009E #x1900)
  (sat-write16 #x25F800A0 #x0000) (sat-write16 #x25F800A2 #x1800)
  ;; LSTA0 line 0: scx = 8 (shifts x=0..7 -> tile 1, x=8..15 -> tile 2), scy = 0.8000h (0.5)
  (sat-write32 #x05E03000 #x00080000)
  (sat-write32 #x05E03004 #x00008000)
  ;; VCSTA0 col 0 (x=0..7): +0.0000h -> y=0 (red); col 1 (x=8..15): +0.8000h -> frac carry -> y=1 (green)
  (sat-write32 #x05E03200 #x00000000)
  (sat-write32 #x05E03204 #x00008000)
  ;; LWTA0 enabled at word 1A00h (byte 3400h): line 0 allows wx in [0..18] (x in [0..9]), clips x=10+
  (sat-write16 #x25F800D8 #x8000) (sat-write16 #x25F800DA #x1A00)
  (sat-write16 #x05E03400 0) (sat-write16 #x05E03402 18)
  (sat-write16 #x25F800D0 #x0003)       ; WCTLA: N0W0E=1, N0W0A=1 (inside)
  (vdp2-render-frame)
  (chk "vdp2-cell-lsta0"  (screen-pixel 0 0) #xFF0000) ; x=0 -> tile 1 row 0 = red
  (chk "vdp2-cell-vcsta0" (screen-pixel 8 0) #x00FF00) ; x=8 -> tile 2 row 1 (carry!) = green
  (chk "vdp2-lwta0-clip"  (screen-pixel 10 0) #x000000) ; x=10 (wx=20 > 18) clipped out by LWTA0

  ;; 11. VDP2 Colour Offset (CLOFEN/CLOFSL/COAR..COBB), RBG0 rotation, and VDP1 Gouraud/Mesh/CC/ECD
  (vdp-reset)
  (sat-write16 #x25F80000 #x8000)       ; TVMD: DISP=1, 320x224
  (sat-write16 #x25F800AC 0) (sat-write16 #x25F800AE 0)
  (sat-write16 #x05E00000 #x4210)       ; Back colour: R=16, G=16, B=16 (mid grey)
  ;; Offset A = (-256, -256, -256) fades Back Screen to pure black
  (sat-write16 #x25F80110 #x0020)       ; CLOFEN: bit 5 = Back Screen
  (sat-write16 #x25F80112 #x0000)       ; CLOFSL: 0 = Offset A
  (sat-write16 #x25F80114 #x0100)       ; COAR = -256
  (sat-write16 #x25F80116 #x0100)       ; COAG = -256
  (sat-write16 #x25F80118 #x0100)       ; COAB = -256
  (vdp2-render-frame)
  (chk "vdp2-co-fade-black" (screen-pixel 0 0) #x000000)
  ;; Offset B = (+120, 0, -128) on Back Screen: R=16+15=31 (FF), G=16 (84), B=16-16=0 (00)
  (sat-write16 #x25F80112 #x0020)       ; CLOFSL: bit 5 = Offset B
  (sat-write16 #x25F8011A #x0078)       ; COBR = +120 (+15 in 5-bit)
  (sat-write16 #x25F8011C #x0000)       ; COBG = 0
  (sat-write16 #x25F8011E #x0180)       ; COBB = -128 (-16 in 5-bit)
  (vdp2-render-frame)
  (chk "vdp2-co-offset-b" (screen-pixel 0 0) #xFF8400)
  (sat-write16 #x25F80110 #x0000)       ; disable colour offset

  ;; 11b. VDP2 RBG0 Rotation Background (bitmap 512x256, 32768-col RGB555, 90-deg rotation + OVR=2)
  ;; RPA at word 0x10000 (byte 0x20000): RPTAU=1, RPTAL=0
  ;; Xst=0, Yst=0, Zst=0, dXst=0, dYst=1.0, dX=1.0, dY=0, A=0, B=1.0, D=1.0, E=0 (transpose X<->Y!), kx=ky=1.0
  (dotimes (i 48) (sat-write16 (+ #x05E20000 (* i 2)) 0))
  (sat-write32 (+ #x05E20000 #x10) #x00010000) ; dYst = +1.0
  (sat-write32 (+ #x05E20000 #x14) #x00010000) ; dX   = +1.0
  (sat-write32 (+ #x05E20000 #x20) #x00010000) ; B    = +1.0 -> X_map = y
  (sat-write32 (+ #x05E20000 #x28) #x00010000) ; D    = +1.0 -> Y_map = x
  (sat-write32 (+ #x05E20000 #x4C) #x00010000) ; kx   = +1.0
  (sat-write32 (+ #x05E20000 #x50) #x00010000) ; ky   = +1.0
  ;; Put bright green (#x83E0) at bitmap (X_map=5, Y_map=2) -> word 2*512 + 5 = 1029 (byte 0x80A)
  (sat-write16 (+ #x05E00000 (* (+ (* 2 512) 5) 2)) #x83E0)
  (sat-write16 #x25F80020 #x0010)       ; BGON: R0ON (bit 4)
  (sat-write16 #x25F8002A #x3200)       ; CHCTLB: R0CHCN=3 (RGB555), R0BMEN=1 (bitmap 512x256)
  (sat-write16 #x25F8003A #x0800)       ; PLSZ: RAOVR=2 (transparent outside 512x256)
  (sat-write16 #x25F8003E #x0000)       ; MPOFR: RAMP=0 (bank 0)
  (sat-write16 #x25F800B0 #x0000)       ; RPMD: 0 (RPA)
  (sat-write16 #x25F800BC #x0001)       ; RPTAU = 1
  (sat-write16 #x25F800BE #x0000)       ; RPTAL = 0 -> word 0x10000
  (sat-write16 #x25F800FC #x0005)       ; PRIR: RBG0 priority = 5
  (vdp2-render-frame)
  ;; Screen (x=2, y=5) samples bitmap (X_map=5, Y_map=2) = green (#x00FF00)
  (chk "vdp2-rbg0-rot" (screen-pixel 2 5) #x00FF00)
  ;; Screen (x=260, y=5) samples bitmap (X_map=5, Y_map=260 >= 256) -> OVR=2 transparent -> back colour
  (chk "vdp2-rbg0-ovr2" (screen-pixel 260 5) #x848484)

  ;; 11b2. VDP2 RBG0 Cell Mode (4bpp 8x8, 1-word PND) + OVR=1 (OVPNRA repeat outside map)
  ;; Shift Xst = -8.0 so x=8 -> Y_map=0 (in-bounds, plane A tile 16 = red), x=0 -> Y_map=-8 (OOB -> OVPNRA tile 18 = green)
  (sat-write32 (+ #x05E20000 #x00) #xFFF80000) ; Xst = -8.0
  (sat-write16 (+ #x05F00000 2) #x801F)        ; CRAM[1] = red
  (sat-write16 (+ #x05F00000 4) #x83E0)        ; CRAM[2] = green
  (dotimes (i 16)
    (sat-write16 (+ #x05E00200 (* i 2)) #x1111) ; tile 16 = red
    (sat-write16 (+ #x05E00240 (* i 2)) #x2222)) ; tile 18 = green
  (sat-write16 #x05E02000 #x0010)              ; page 1 cell (0,0) = tile 16
  (sat-write16 #x25F8002A #x0000)              ; CHCTLB: R0CHCN=0 (4bpp), R0BMEN=0 (cell), R0CHSZ=0 (8x8)
  (sat-write16 #x25F80038 #x8000)              ; PNCR: 1-word pattern name
  (sat-write16 #x25F8003A #x0400)              ; PLSZ: RAPLSZ=0, RAOVR=1 (OVPNRA)
  (sat-write16 #x25F80050 #x0001)              ; MPABRA (050h): plane A = page 1
  (sat-write16 #x25F800B8 #x0012)              ; OVPNRA (0B8h): tile 18
  (vdp2-render-frame)
  (chk "vdp2-rbg0-cell" (screen-pixel 8 0) #xFF0000)
  (chk "vdp2-rbg0-ovr1" (screen-pixel 0 0) #x00FF00)

  ;; 11c. VDP1 Gouraud shading (CC=4), Mesh (bit 8), Half-Lum (CC=2), Half-Trans (CC=3), Shadow (CC=1), ECD
  (vdp-reset)
  (sat-write16 #x25D00006 #x0000)       ; EWDR = 0
  ;; Cmd 0: Sys Clip (0,0)-(319,223)
  (sat-write16 #x05C00000 #x0009) (sat-write16 #x05C00014 319) (sat-write16 #x05C00016 223)
  ;; Gouraud table at byte 0x400 (CMDGRDA = 0x80): A=(16+8,16,16)=#x4218, B=(16-8,16,16)=#x4208, C=B, D=A
  (sat-write16 #x05C00400 #x4218) (sat-write16 #x05C00402 #x4208)
  (sat-write16 #x05C00404 #x4208) (sat-write16 #x05C00406 #x4218)
  ;; Cmd 1 (0020h): Gouraud Polygon (4h, CC=4) mid-red #x8010 at (0,0)-(4,0) -> x=0 gets R=24 (#x8018), x=4 gets R=8 (#x8008)
  (sat-write16 #x05C00020 #x0004)
  (sat-write16 #x05C00024 #x0004)       ; CC=4 (Gouraud)
  (sat-write16 #x05C00026 #x8010)       ; R=16, G=0, B=0
  (sat-write16 #x05C0002C 0) (sat-write16 #x05C0002E 0)
  (sat-write16 #x05C00030 4) (sat-write16 #x05C00032 0)
  (sat-write16 #x05C00034 4) (sat-write16 #x05C00036 0)
  (sat-write16 #x05C00038 0) (sat-write16 #x05C0003A 0)
  (sat-write16 #x05C0003C #x0080)       ; CMDGRDA = 0x80 -> byte 0x400
  ;; Cmd 2 (0040h): Half-Lum (CC=2) + Mesh (bit 8) polygon #x801E at (10,0)-(11,0) -> (10,0) gets #x800F, (11,0) skipped by mesh
  (sat-write16 #x05C00040 #x0004)
  (sat-write16 #x05C00044 #x0102)       ; MESH=1 (bit 8), CC=2 (Half-Luminance)
  (sat-write16 #x05C00046 #x801E)
  (sat-write16 #x05C0004C 10) (sat-write16 #x05C0004E 0)
  (sat-write16 #x05C00050 11) (sat-write16 #x05C00052 0)
  (sat-write16 #x05C00054 11) (sat-write16 #x05C00056 0)
  (sat-write16 #x05C00058 10) (sat-write16 #x05C0005A 0)
  ;; Cmd 3 (0060h): Half-Transparency (CC=3) polygon #x83E0 (G=31) over (0,0) (#x8018) -> R=12, G=15 (#x81EC)
  (sat-write16 #x05C00060 #x0004)
  (sat-write16 #x05C00064 #x0003)       ; CC=3 (Half-Transparency)
  (sat-write16 #x05C00066 #x83E0)
  (sat-write16 #x05C0006C 0) (sat-write16 #x05C0006E 0)
  (sat-write16 #x05C00070 0) (sat-write16 #x05C00072 0)
  (sat-write16 #x05C00074 0) (sat-write16 #x05C00076 0)
  (sat-write16 #x05C00078 0) (sat-write16 #x05C0007A 0)
  ;; Cmd 4 (0080h): Shadow (CC=1) over (4,0) (#x8008 -> #x8004)
  (sat-write16 #x05C00080 #x0004)
  (sat-write16 #x05C00084 #x0001)       ; CC=1 (Shadow)
  (sat-write16 #x05C00086 #x8000)
  (sat-write16 #x05C0008C 4) (sat-write16 #x05C0008E 0)
  (sat-write16 #x05C00090 4) (sat-write16 #x05C00092 0)
  (sat-write16 #x05C00094 4) (sat-write16 #x05C00096 0)
  (sat-write16 #x05C00098 4) (sat-write16 #x05C0009A 0)
  ;; Cmd 5 (00A0h): Normal sprite (0h) CM=0 with ECD=0 (bit 7=0): nibbles [F, 1, F, 2, 3, 4, 5, 6]
  ;;   1st F skipped (x=20 stays 0), nib 1 drawn at x=21, 2nd F terminates row (x=23..27 stay 0)
  (sat-write16 #x05C00500 #xF1F2)
  (sat-write16 #x05C00502 #x3456)
  (sat-write16 #x05C000A0 #x0000)       ; Normal sprite
  (sat-write16 #x05C000A4 #x0000)       ; CM=0, ECD=0 (End Codes enabled)
  (sat-write16 #x05C000A6 #x0100)       ; bank 0x0100
  (sat-write16 #x05C000A8 #x00A0)       ; byte 0x500
  (sat-write16 #x05C000AA #x0101)       ; 8x1
  (sat-write16 #x05C000AC 20) (sat-write16 #x05C000AE 0)
  ;; Cmd 6 (00C0h): End
  (sat-write16 #x05C000C0 #x8000)
  (sat-write16 #x25D00004 1)
  (chk "vdp1-gouraud-mid"  (sat-read16 (+ #x05C80000 (* 2 2))) #x8010) ; x=2: midpoint R=16
  (chk "vdp1-halftrans"    (sat-read16 (+ #x05C80000 (* 0 2))) #x81EC) ; x=0: avg(#x8018, #x83E0) = R12 G15
  (chk "vdp1-shadow"       (sat-read16 (+ #x05C80000 (* 4 2))) #x8004) ; x=4: #x8008 >> 1 = #x8004
  (chk "vdp1-halflum-mesh" (sat-read16 (+ #x05C80000 (* 10 2))) #x800F)
  (chk "vdp1-mesh-skip"    (sat-read16 (+ #x05C80000 (* 11 2))) 0)
  (chk "vdp1-ecd-skip1"    (sat-read16 (+ #x05C80000 (* 20 2))) 0)
  (chk "vdp1-ecd-draw"     (sat-read16 (+ #x05C80000 (* 21 2))) #x0101)
  (chk "vdp1-ecd-stop2"    (sat-read16 (+ #x05C80000 (* 23 2))) 0)

  ;; 12. VDP2 BKTAU.BKCLMD per-line back colour, SPCTL Types 0..15 + PRISA..PRISD + SPCAOS, RBG0 KTCTL/KTAOF
  (vdp-reset)
  (guest-zero +vdp1-fb+ #x40000)
  (guest-zero +vdp2-vram+ #x40000)
  (sat-write16 #x25F80000 #x8000)       ; TVMD: DISP=1, 320x224
  ;; 12a. BKTAU.BKCLMD=1 (bit 15): line 0 = red, line 1 = green, line 2 = blue at VRAM word 100h..102h
  (sat-write16 #x05E00200 #x001F)       ; line 0: red
  (sat-write16 #x05E00202 #x03E0)       ; line 1: green
  (sat-write16 #x05E00204 #x7C00)       ; line 2: blue
  (sat-write16 #x25F800AC #x8000)       ; BKTAU: BKCLMD=1, hi=0
  (sat-write16 #x25F800AE #x0100)       ; BKTAL: word 100h
  (vdp2-render-frame)
  (chk "vdp2-bkclmd-y0" (screen-pixel 0 0) #xFF0000)
  (chk "vdp2-bkclmd-y1" (screen-pixel 0 1) #x00FF00)
  (chk "vdp2-bkclmd-y2" (screen-pixel 0 2) #x0000FF)

  ;; 12b. SPCTL Type 1 (16bpp, PR=15:13, DC=10:0) + SPCLMD=0 + PRISA..PRISD interleaving around NBG0 (prio 4)
  (sat-write16 #x25F800AC 0) (sat-write16 #x25F800AE 0) ; black back screen
  (sat-write16 #x25F80020 #x0001)       ; BGON: NBG0
  (sat-write16 #x25F80028 #x0032)       ; CHCTLA: NBG0 RGB555 bitmap
  (sat-write16 #x25F800F8 #x0004)       ; PRINA: NBG0 prio = 4
  ;; Fill NBG0 row 0 pixels 0..3 with yellow (#x83FF)
  (dotimes (i 4) (sat-write16 (+ #x05E00000 (* i 2)) #x83FF))
  ;; CRAM[0x101] = red, CRAM[0x102] = green, CRAM[0x103] = blue (with SPCAOS=1 -> +0x100)
  (sat-write16 (+ #x05F00000 (* #x101 2)) #x001F)
  (sat-write16 (+ #x05F00000 (* #x102 2)) #x03E0)
  (sat-write16 (+ #x05F00000 (* #x103 2)) #x7C00)
  (sat-write16 #x25F800E0 #x0001)       ; SPCTL: Type 1, SPCLMD=0 (palette only)
  (sat-write16 #x25F800E6 #x0010)       ; CRAOFB: SPCAOS=1 (+0x100)
  (sat-write16 #x25F800F0 #x0600)       ; PRISA: PRIS0=0 (hidden), PRIS1=6 (above NBG0)
  (sat-write16 #x25F800F2 #x0002)       ; PRISB: PRIS2=2 (below NBG0), PRIS3=0 (hidden)
  ;; VDP1 Display FB row 0: x=0 PR=1 DC=1 (red, prio 6 > 4); x=1 PR=2 DC=2 (green, prio 2 < 4 -> NBG0 yellow wins);
  ;;                        x=2 PR=3 DC=3 (blue, prio 0 -> hidden -> NBG0 yellow wins)
  (mem-write 16 (+ +vdp1-fb-disp+ 0) #x2001) ; PR=1 (1<<13), DC=1
  (mem-write 16 (+ +vdp1-fb-disp+ 2) #x4002) ; PR=2 (2<<13), DC=2
  (mem-write 16 (+ +vdp1-fb-disp+ 4) #x6003) ; PR=3 (3<<13), DC=3
  (vdp2-render-frame)
  (chk "vdp2-sp-t1-above"  (screen-pixel 0 0) #xFF0000) ; PRIS1=6 beats NBG0=4
  (chk "vdp2-sp-t1-below"  (screen-pixel 1 0) #xFFFF00) ; PRIS2=2 loses to NBG0=4
  (chk "vdp2-sp-t1-hide0"  (screen-pixel 2 0) #xFFFF00) ; PRIS3=0 hidden -> NBG0 shows
  ;; Type 3 + SPCLMD=1: #x8000 is opaque RGB555 black when SPWINEN=0, transparent when SPWINEN=1
  (sat-write16 #x25F800F0 #x0707)       ; PRIS0=7
  (mem-write 16 (+ +vdp1-fb-disp+ 6) #x8000)
  (sat-write16 #x25F800E0 #x0023)       ; Type 3, SPCLMD=1, SPWINEN=0
  (vdp2-render-frame)
  (chk "vdp2-sp-t3-rgb0"   (screen-pixel 3 0) #x000000) ; opaque black beats yellow NBG0
  (sat-write16 #x25F800E0 #x0033)       ; Type 3, SPCLMD=1, SPWINEN=1
  (vdp2-render-frame)
  (chk "vdp2-sp-t3-winen"  (screen-pixel 3 0) #xFFFF00) ; #x8000 transparent -> yellow NBG0 shows

  ;; 12c. RBG0 Coefficient Table (KTCTL/KTAOF): 1-word KMD=0 (2x scale + TP transparent) & 2-word KMD=3 (Xp)
  (sat-write16 #x05E00300 #x7C00)       ; Back colour at word 180h = pure blue
  (sat-write16 #x25F800AC 0) (sat-write16 #x25F800AE #x0180)
  (sat-write16 #x25F80020 #x0010)       ; BGON: RBG0 only
  (sat-write16 #x25F8002A #x3200)       ; CHCTLB: R0CHCN=3 (RGB555), R0BMEN=1 (bitmap 512x256)
  (sat-write16 #x25F8003A #x0800)       ; PLSZ: RAOVR=2 (transparent outside)
  (sat-write16 #x25F8003E #x0000)       ; MPOFR = 0
  (sat-write16 #x25F800B0 #x0000)       ; RPMD = 0 (RPA)
  (sat-write16 #x25F800BC #x0001) (sat-write16 #x25F800BE #x0000) ; RPTAU/L = word 0x10000 (byte 0x20000)
  (sat-write16 #x25F800FC #x0005)       ; PRIR: RBG0 prio = 5
  (guest-zero +vdp1-fb-disp+ #x1000)
  ;; RPA identity: dYst=1.0, dX=1.0, A=1.0, E=1.0, kx=1.0, ky=1.0, KAst=0, dKAst=1.0, dKAx=0
  (dotimes (i 48) (sat-write16 (+ #x05E20000 (* i 2)) 0))
  (sat-write32 (+ #x05E20000 #x10) #x00010000) ; dYst = 1.0
  (sat-write32 (+ #x05E20000 #x14) #x00010000) ; dX   = 1.0
  (sat-write32 (+ #x05E20000 #x1C) #x00010000) ; A    = 1.0
  (sat-write32 (+ #x05E20000 #x2C) #x00010000) ; E    = 1.0
  (sat-write32 (+ #x05E20000 #x4C) #x00010000) ; kx   = 1.0
  (sat-write32 (+ #x05E20000 #x50) #x00010000) ; ky   = 1.0
  (sat-write32 (+ #x05E20000 #x54) #x00000000) ; KAst = 0
  (sat-write32 (+ #x05E20000 #x58) #x00010000) ; dKAst = 1.0 (1 entry per scanline)
  ;; Bitmap pixels: (10, 0) = green (#x83E0), (12, 2) = blue (#xFC00), (20, 0) = red (#x801F)
  (sat-write16 (+ #x05E00000 (* 10 2)) #x83E0)
  (sat-write16 (+ #x05E00000 (* (+ (* 2 512) 12) 2)) #xFC00)
  (sat-write16 (+ #x05E00000 (* 20 2)) #x801F)
  ;; 1-word coeff table at KTAOS=2 -> word 0x20000 (byte 0x40000):
  ;;   line 0: kx=ky=2.0 (signed 5.10 = 2<<10 = #x0800) -> screen (5,0) samples (10,0) = green
  ;;   line 1: TP=1 (#x8400) -> transparent -> black back screen!
  (sat-write16 #x05E40000 #x0800)       ; entry 0: +2.0 (5.10)
  (sat-write16 #x05E40002 #x8400)       ; entry 1: TP=1
  (sat-write16 #x25F800B4 #x0003)       ; KTCTL: KTE=1, KDBS=1 (1-word), KMD=0 (kx & ky)
  (sat-write16 #x25F800B6 #x0002)       ; KTAOF: KTAOS=2
  (vdp2-render-frame)
  (chk "vdp2-kt-1w-scale" (screen-pixel 5 0) #x00FF00)
  (chk "vdp2-kt-1w-tp"    (screen-pixel 10 1) #x0000FF)
  ;; 2-word coeff table at KTAOS=1 -> word 0x20000 (byte 0x40000), KMD=3 (Xp in 16.8):
  ;;   line 0: Xp = +15.0 (15<<8 = #x00000F00) -> screen (5,0) samples (5+15=20, 0) = red
  (sat-write32 #x05E40000 #x00000F00)   ; entry 0: Xp = +15.0 (16.8)
  (sat-write16 #x25F800B4 #x000D)       ; KTCTL: KTE=1, KDBS=0 (2-word), KMD=3 (Xp)
  (sat-write16 #x25F800B6 #x0001)       ; KTAOF: KTAOS=1 (word 0x20000 in 2-word mode)
  (vdp2-render-frame)
  (chk "vdp2-kt-2w-xp"    (screen-pixel 5 0) #xFF0000)

  ;; 12d. VDP1 EWLR/EWRR partial erase, MODR mirroring, and TVMR 8bpp framebuffer + VDP2 SPCTL Type 8/12
  (vdp-reset)
  ;; Pre-fill Display FB words at (0,0), (8,4), and (16,4) with sentinel #xBEEF
  (mem-write 16 (+ +vdp1-fb-disp+ 0) #xBEEF)
  (mem-write 16 (+ +vdp1-fb-disp+ (* 4 1024) (* 8 2)) #xBEEF)
  (mem-write 16 (+ +vdp1-fb-disp+ (* 4 1024) (* 16 2)) #xBEEF)
  ;; Set EWLR=(x=8 words, y=4), EWRR=(x=16 words excl, y=5 incl), EWDR=#x1234, empty cmd list
  (sat-write16 #x05C00000 #x8000)       ; End immediately
  (sat-write16 #x25D00006 #x1234)       ; EWDR
  (sat-write16 #x25D00008 (logior (ash 1 9) 4))  ; EWLR: X1=1 (8 words), Y1=4
  (sat-write16 #x25D0000A (logior (ash 2 9) 5))  ; EWRR: X3=2 (16 words excl), Y3=5 incl
  (sat-write16 #x25D00002 #x000B)       ; FBCR: DIE(8) + FCM(2) + FCT(1) -> MODR bits 7:4 = 5 (0050h), manual swap
  (sat-write16 #x25D00000 #x0001)       ; TVMR: TVM=1 (1024x256x8bpp) -> MODR bits 3:0 = 1
  (sat-write16 #x25D00004 #x0002)       ; PTMR=2 (PTM1=1 -> MODR bit 8 = 0100h, plots on swap)
  (chk "vdp1-modr"        (sat-read16 #x25D00016) #x1151)
  (vdp1-vblank-in) (vdp1-vblank-out)    ; erase Display FB rect & swap into Draw FB
  (chk "vdp1-ew-before"   (sat-read16 (+ #x05C80000 0)) #xBEEF) ; (0,0) untouched
  (chk "vdp1-ew-inside"   (sat-read16 (+ #x05C80000 (* 4 1024) (* 8 2))) #x1234) ; (8,4) erased
  (chk "vdp1-ew-afterx"   (sat-read16 (+ #x05C80000 (* 4 1024) (* 16 2))) #xBEEF) ; x=16 exclusive -> untouched
  ;; Draw 8bpp polygon (TVMR=1, 1024x256x8bpp) at x=600..601, y=2 with byte #x82 (PR=1, DC=2 for Type 8)
  (guest-zero +vdp1-fb+ #x40000)
  (sat-write16 #x25D00002 #x0003)       ; FBCR: manual swap
  (sat-write16 #x05C00000 #x0009) (sat-write16 #x05C00014 703) (sat-write16 #x05C00016 223) ; Sys Clip 703x223
  (sat-write16 #x05C00020 #x0004) (sat-write16 #x05C00026 #x0082) ; Polygon col #x82
  (sat-write16 #x05C0002C 600) (sat-write16 #x05C0002E 2)
  (sat-write16 #x05C00030 601) (sat-write16 #x05C00032 2)
  (sat-write16 #x05C00034 601) (sat-write16 #x05C00036 2)
  (sat-write16 #x05C00038 600) (sat-write16 #x05C0003A 2)
  (sat-write16 #x05C00040 #x8000)
  (sat-write16 #x25D00004 1)
  (chk "vdp1-8bpp-hi-px"  (sat-read16 (+ #x05C80000 (* 2 1024) 600)) #x8282)
  (vdp1-vblank-out)                     ; swap Draw -> Display for VDP2 scanout
  ;; Composite 640x224 hi-res with VDP2 SPCTL Type 8 (8bpp: PR=bit 7=1 -> PRIS1=7, DC=bit 6:0=2) + SPCAOS=1 -> CRAM[0x102]=green!
  (sat-write16 #x25F80000 #x8002)       ; TVMD: DISP=1, 640x224 hi-res
  (sat-write16 #x25F800E0 #x0008)       ; SPCTL: Type 8 (8bpp)
  (sat-write16 #x25F800E6 #x0010)       ; CRAOFB: SPCAOS=1 (+0x100)
  (sat-write16 #x25F800F0 #x0700)       ; PRISA: PRIS0=0, PRIS1=7
  (sat-write16 (+ #x05F00000 (* #x102 2)) #x03E0) ; CRAM[0x102] = green
  (vdp2-render-frame)
  (chk "vdp2-sp-t8-hires" (screen-pixel 600 2) #x00FF00)
  ;; Also verify Type 12 (8bpp shared PR=bit 7, DC=7:0=#x82 -> CRAM[0x182] = red!)
  (sat-write16 (+ #x05F00000 (* #x182 2)) #x001F) ; CRAM[0x182] = red
  (sat-write16 #x25F800E0 #x000C)       ; SPCTL: Type 12 (8bpp shared DC=7:0)
  (vdp2-render-frame)
  (chk "vdp2-sp-t12-8bpp" (screen-pixel 601 2) #xFF0000)
  ;; Verify TVMR=3 (Rot8 512x512x8bpp) writes at y=300 (stride 512 bytes)
  (sat-write16 #x25D00000 #x0003)       ; TVMR: TVM=3 (512x512x8bpp)
  (sat-write16 #x25D0000A #x41FF)       ; EWRR: X3=32 (256 words), Y3=511
  (sat-write16 #x05C00000 #x0009) (sat-write16 #x05C00014 511) (sat-write16 #x05C00016 511)
  (sat-write16 #x05C00020 #x0004) (sat-write16 #x05C00026 #x005A)
  (sat-write16 #x05C0002C 10) (sat-write16 #x05C0002E 300)
  (sat-write16 #x05C00030 10) (sat-write16 #x05C00032 300)
  (sat-write16 #x05C00034 10) (sat-write16 #x05C00036 300)
  (sat-write16 #x05C00038 10) (sat-write16 #x05C0003A 300)
  (sat-write16 #x05C00040 #x8000)
  (sat-write16 #x25D00004 1)
  (chk "vdp1-rot8-y300"   (sat-read8 (+ #x05C80000 (* 300 512) 10)) #x5A)

  ;; 13. VDP2 RBG1, Sprite Window (WCTLA..WCTLD), CCCTL/CCRSA..CCRLB, LNCLEN/LCTA, and SDCTL Shadow
  (vdp-reset)
  (guest-zero +vdp1-fb+ #x40000)
  (guest-zero +vdp2-vram+ #x40000)
  (sat-write16 #x25F80000 #x8000)       ; TVMD: DISP=1, 320x224
  ;; 13a. RBG1 (BGON bit 5): RPB at word 0x10040 (byte 0x20080) with 90-deg transpose, paired with NBG0 regs
  ;;      Also enable NBG0 (bit 0) and NBG1 (bit 1): R1ON disables NBG0, while NBG1 stays on until R0ON=1!
  (dotimes (i 96) (sat-write16 (+ #x05E20000 (* i 2)) 0))
  ;; RPA (word 0x10000, byte 0x20000): identity
  (sat-write32 (+ #x05E20000 #x10) #x00010000) (sat-write32 (+ #x05E20000 #x14) #x00010000)
  (sat-write32 (+ #x05E20000 #x1C) #x00010000) (sat-write32 (+ #x05E20000 #x2C) #x00010000)
  (sat-write32 (+ #x05E20000 #x4C) #x00010000) (sat-write32 (+ #x05E20000 #x50) #x00010000)
  ;; RPB (word 0x10040, byte 0x20080): transpose X_map=y, Y_map=x
  (sat-write32 (+ #x05E20080 #x10) #x00010000) ; dYst = 1.0
  (sat-write32 (+ #x05E20080 #x14) #x00010000) ; dX   = 1.0
  (sat-write32 (+ #x05E20080 #x20) #x00010000) ; B    = 1.0 -> X_map = y
  (sat-write32 (+ #x05E20080 #x28) #x00010000) ; D    = 1.0 -> Y_map = x
  (sat-write32 (+ #x05E20080 #x4C) #x00010000) ; kx   = 1.0
  (sat-write32 (+ #x05E20080 #x50) #x00010000) ; ky   = 1.0
  ;; Tile 16 (byte 200h) = nib 1 (red), Tile 18 (byte 240h) = nib 2 (green)
  (dotimes (i 16)
    (sat-write16 (+ #x05E00200 (* i 2)) #x1111)
    (sat-write16 (+ #x05E00240 (* i 2)) #x2222))
  (sat-write16 (+ #x05F00000 2) #x001F) ; CRAM[1] = red
  (sat-write16 (+ #x05F00000 4) #x03E0) ; CRAM[2] = green
  (sat-write16 (+ #x05F00000 6) #x7C00) ; CRAM[3] = blue
  ;; Page 1 (word 1000h = byte 2000h): cell (col=1, row=0) = tile 16 (red) -> X_map in [8..15], Y_map in [0..7] -> screen (x=0..7, y=8..15)
  (sat-write16 #x05E02002 #x0010)
  ;; NBG1 page 2 (word 2000h = byte 4000h): cell (0,0) = tile 18 (green) at screen (0..7, 0..7)
  (sat-write16 #x05E04000 #x0012)
  (sat-write16 #x25F80020 #x0023)       ; BGON: R1ON (bit 5) + NBG0 (bit 0, suppressed!) + NBG1 (bit 1, active!)
  (sat-write16 #x25F80028 #x0000)       ; CHCTLA: 4bpp 8x8 cell for NBG0/RBG1 & NBG1
  (sat-write16 #x25F80030 #x8000)       ; PNCN0: 1-word (shared by RBG1)
  (sat-write16 #x25F80032 #x8000)       ; PNCN1: 1-word
  (sat-write16 #x25F80044 #x0202)       ; MPABN1: page 2
  (sat-write16 #x25F80060 #x0001)       ; MPABRB (060h): RPB plane A = page 1
  (sat-write16 #x25F800BC #x0001) (sat-write16 #x25F800BE #x0000) ; RPTAU/L = word 0x10000
  (sat-write16 #x25F800F8 #x0504)       ; PRINA: NBG0/RBG1 prio 4, NBG1 prio 5
  (vdp2-render-frame)
  (chk "vdp2-rbg1-rot"   (screen-pixel 2 10) #xFF0000) ; RBG1 rotated tile 16 at (x=2, y=10 -> X_map=10, Y_map=2)
  (chk "vdp2-rbg1-nbg1"  (screen-pixel 0 0)  #x00FF00) ; NBG1 active when R0ON=0
  ;; Now enable R0ON too (BGON = #x0033): NBG1..3 are suppressed!
  (sat-write16 #x25F80020 #x0033)
  (sat-write16 #x25F8002A #x0000) (sat-write16 #x25F80038 #x8000) (sat-write16 #x25F800FC #x0001)
  (vdp2-render-frame)
  (chk "vdp2-rbg01-excl" (screen-pixel 0 0)  #x000000) ; NBG1 disabled when both R0ON & R1ON set

  ;; 13b. Sprite Window (SPCTL.SPWINEN=1, Type 3, drawn=#x8000 sets SW=1 without drawing sprite) clipping NBG0
  (vdp-reset)
  (guest-zero +vdp1-fb+ #x40000)
  (guest-zero +vdp2-vram+ #x40000)
  (sat-write16 #x25F80000 #x8000)
  (sat-write16 #x25F800AC 0) (sat-write16 #x25F800AE #x0180) ; black back screen at word 180h
  (sat-write16 #x25F80020 #x0001)       ; NBG0 on
  (sat-write16 #x25F80028 #x0032)       ; NBG0 RGB555 bitmap
  (sat-write16 #x25F800F8 #x0004)       ; PRINA: NBG0 prio 4
  (sat-write16 (+ #x05E00000 0) #x801F) ; NBG0 (0,0) = red
  (sat-write16 (+ #x05E00000 2) #x801F) ; NBG0 (1,0) = red
  (mem-write 16 (+ +vdp1-fb-disp+ 0) #x8000) ; Display FB (0,0) = #x8000 (Sprite Window inside, transparent sprite!)
  (sat-write16 #x25F800E0 #x0033)       ; SPCTL: Type 3, SPCLMD=1, SPWINEN=1
  (sat-write16 #x25F800F0 #x0007)       ; PRISA: PRIS0=7
  (sat-write16 #x25F800D0 #x0030)       ; WCTLA: N0SWE=1 (bit 5), N0SWA=1 (bit 4, visible inside SW only)
  (vdp2-render-frame)
  (chk "vdp2-sw-in"      (screen-pixel 0 0) #xFF0000) ; inside SW -> NBG0 visible
  (chk "vdp2-sw-out"     (screen-pixel 1 0) #x000000) ; outside SW -> NBG0 clipped out

  ;; 13c. Colour Calculation (CCCTL/CCRNA/CCRLB): 50:50 ratio (R=15), CCRTMD second ratio, CCMD additive, LNCLEN/LCTA, WCTLD CC window
  (sat-write16 #x25F800D0 #x0000)       ; disable WCTLA
  (mem-write 16 (+ +vdp1-fb-disp+ 0) 0) ; clear Display FB
  ;; Back colour = pure blue (#x7C00) at VRAM word 180h
  (sat-write16 #x05E00300 #x7C00)
  (sat-write16 #x25F800AC 0) (sat-write16 #x25F800AE #x0180)
  ;; NBG0 (0,0) = pure red (R=31), CCRNA N0CCRT = 15 (16:16 -> R=(31*16)/32=15 -> 7B, B=(31*16)/32=15 -> 7B)
  (sat-write16 #x25F800EC #x0001)       ; CCCTL: N0CCEN=1, CCMD=0 (ratio), CCRTMD=0 (top)
  (sat-write16 #x25F80108 #x000F)       ; CCRNA: N0CCRT=15 (50/50)
  (vdp2-render-frame)
  (chk "vdp2-cc-ratio50" (screen-pixel 0 0) #x7B007B)
  ;; CCRTMD=1 (second layer ratio): BKCCRT=7 (24:8 -> R=(31*24)/32=23 -> BD, B=(31*8)/32=7 -> 39)
  (sat-write16 #x25F800EC #x0201)       ; CCCTL: N0CCEN=1, CCRTMD=1
  (sat-write16 #x25F8010E #x0700)       ; CCRLB: BKCCRT=7
  (vdp2-render-frame)
  (chk "vdp2-cc-secrt"   (screen-pixel 0 0) #xBD0039)
  ;; CCMD=1 (additive saturate): red + blue = magenta (#xFF00FF)
  (sat-write16 #x25F800EC #x0101)       ; CCCTL: N0CCEN=1, CCMD=1
  (vdp2-render-frame)
  (chk "vdp2-cc-add"     (screen-pixel 0 0) #xFF00FF)
  ;; LNCLEN (N0LCEN=1) + LCTAU/LCTAL per-line CRAM index: line 0 -> CRAM[2]=green (#x03E0) -> red + green = yellow (#xFFFF00)!
  (sat-write16 (+ #x05F00000 4) #x03E0) ; CRAM[2] = green
  (sat-write16 #x05E00400 #x0002)       ; LCTA word 200h (line 0) = CRAM index 2
  (sat-write16 #x25F800A8 #x8000) (sat-write16 #x25F800AA #x0200) ; LCTAU LCCLMD=1, LCTAL=200h
  (sat-write16 #x25F800E8 #x0001)       ; LNCLEN: N0LCEN=1
  (vdp2-render-frame)
  (chk "vdp2-lncl-add"   (screen-pixel 0 0) #xFFFF00)
  ;; WCTLD CC Window clips CC off outside x=[1..1] -> (0,0) gets unblended red (#xFF0000)
  (sat-write16 #x25F800C0 2) (sat-write16 #x25F800C4 2) (sat-write16 #x25F800C2 0) (sat-write16 #x25F800C6 0)
  (sat-write16 #x25F800D6 #x0300)       ; WCTLD: CCW0E=1, CCW0A=1 (inside W0 only)
  (vdp2-render-frame)
  (chk "vdp2-cc-win-off" (screen-pixel 0 0) #xFF0000)

  ;; 13d. SDCTL Shadow: Normal shadow sprite (DC=7FEh), Transparent MSB shadow (TPSDSL=1), and MSB self-shadow
  (sat-write16 #x25F800D6 #x0000)
  (sat-write16 #x25F800EC #x0000) (sat-write16 #x25F800E8 #x0000)
  ;; NBG0 (0..2, 0) = pure red (R=31); shadow halves R=31 -> 15 (#x7B0000)
  (dotimes (i 3) (sat-write16 (+ #x05E00000 (* i 2)) #x801F))
  (sat-write16 #x25F800E0 #x0003)       ; SPCTL: Type 3 (16bpp, bit 15=SD, PR=14:13, DC=10:0), SPCLMD=0, SPWINEN=0
  (sat-write16 #x25F800F0 #x0006)       ; PRISA: PRIS0=6 (> NBG0 prio 4)
  (sat-write16 #x25F800E2 #x0101)       ; SDCTL: TPSDSL=1 (bit 8), N0SDEN=1 (bit 0)
  (sat-write16 (+ #x05F00000 6) #x7C00) ; CRAM[3] = pure blue (B=31 -> half=15 -> #x00007B)
  ;; x=0: normal shadow sprite (PR=0, DC=#x7FE) shadows NBG0 red -> #x7B0000
  ;; x=1: transparent MSB shadow (#x8000, TPSDSL=1) shadows NBG0 red -> #x7B0000
  ;; x=2: non-transparent MSB self-shadow (#x8003, DC=3 blue) halves sprite itself -> #x00007B
  (mem-write 16 (+ +vdp1-fb-disp+ 0) #x07FE)
  (mem-write 16 (+ +vdp1-fb-disp+ 2) #x8000)
  (mem-write 16 (+ +vdp1-fb-disp+ 4) #x8003)
  (vdp2-render-frame)
  (chk "vdp2-sd-normal"  (screen-pixel 0 0) #x7B0000)
  (chk "vdp2-sd-trans"   (screen-pixel 1 0) #x7B0000)
  (chk "vdp2-sd-self"    (screen-pixel 2 0) #x00007B)

  ;; 14. VDP1 double-buffered FBCR swap (FCM/FCT, TVMR.VBE, EDSR.BEF/CEF, PTMR=2 auto-plot)
  (vdp-reset)
  (sat-write16 #x05E00000 #x0000)       ; back-screen colour at VRAM word 0 = black
  (sat-write16 #x25F80000 #x8000)       ; TVMD: DISP=1, 320x224
  (sat-write16 #x25F800E0 #x0020)       ; SPCTL: mixed RGB555, Type 0
  (sat-write16 #x25F800F0 #x0707)       ; PRISA: PRIS0=7
  ;; 14a. 1-cycle auto (FCM=0): draw red pixel into Draw FB; Display FB still blank until VBlank-out swap!
  (sat-write16 #x05C00000 #x0004) (sat-write16 #x05C00006 #x801F) ; Red 1x1 poly at (0,0)
  (sat-write16 #x05C0000C 0) (sat-write16 #x05C0000E 0) (sat-write16 #x05C00010 0) (sat-write16 #x05C00012 0)
  (sat-write16 #x05C00014 0) (sat-write16 #x05C00016 0) (sat-write16 #x05C00018 0) (sat-write16 #x05C0001A 0)
  (sat-write16 #x05C00020 #x8000)
  (sat-write16 #x25D00006 #x83E0)       ; EWDR = green
  (sat-write16 #x25D00004 1)            ; PTMR=1 draws red into Draw FB (EDSR.CEF=1, BEF=0 -> 2)
  (chk "vdp1-db-edsr-pre" (sat-read16 #x25D00010) 2)
  (vdp2-render-frame)
  (chk "vdp1-db-preswap"  (screen-pixel 0 0) #x000000) ; Display FB still blank before swap!
  (vdp1-vblank-in)                      ; active erase clears Display FB to green (#x83E0)
  (vdp1-vblank-out)                     ; 1-cycle swap: Display=red, Draw=green, EDSR: CEF->BEF (1)
  (chk "vdp1-db-edsr-swp" (sat-read16 #x25D00010) 1)
  (chk "vdp1-db-draw-ers" (sat-read16 #x05C80000) #x83E0)
  (vdp2-render-frame)
  (chk "vdp1-db-postswap" (screen-pixel 0 0) #xFF0000) ; Display FB now shows red!
  ;; 14b. Manual swap-only (FCM=1, FCT=1, VBE=0): one-shot swap preserves Draw/Display without erasing
  (sat-write16 #x25D00006 #xFC00)       ; EWDR = blue (unused since VBE=0 and no manual erase)
  (sat-write16 #x25D00002 #x0003)       ; FBCR: FCM=1, FCT=1 (one-shot swap)
  (let ((sw0 *vdp1-swaps*))
    (declare (type u32 sw0))
    (vdp1-vblank-out)                   ; swaps green->Display, red->Draw (no erase!)
    (chk "vdp1-man-swp1"  (- *vdp1-swaps* sw0) 1)
    (chk "vdp1-man-keep"  (sat-read16 #x05C80000) #x801F) ; old Display (red) preserved in Draw!
    (vdp2-render-frame)
    (chk "vdp1-man-disp"  (screen-pixel 0 0) #x00FF00)   ; green now displayed
    (vdp1-vblank-out)                   ; FBCR not rewritten -> NO second swap!
    (chk "vdp1-man-idle"  (- *vdp1-swaps* sw0) 1))
  ;; 14c. Manual VBlank erase + swap (FCM=1, FCT=1, TVMR.VBE=1): VBlank-in erases Display to blue, swap puts blue in Draw
  (sat-write16 #x25D00000 #x0008)       ; TVMR: VBE=1
  (sat-write16 #x25D00002 #x0003)       ; FBCR: FCM=1, FCT=1
  (vdp1-vblank-in) (vdp1-vblank-out)
  (chk "vdp1-vbe-draw"    (sat-read16 #x05C80000) #xFC00) ; freshly erased blue in Draw!
  (sat-write16 #x25D00000 #x0000)       ; VBE=0
  ;; 14d. Manual erase-only (FCM=1, FCT=0): does NOT swap, schedules active-display erase of Display FB to #x0000
  (sat-write16 #x25D00006 #x0000)
  (sat-write16 #x25D00002 #x0002)       ; FBCR: FCM=1, FCT=0
  (let ((sw1 *vdp1-swaps*))
    (declare (type u32 sw1))
    (vdp1-vblank-out)                   ; arms erase, does NOT swap
    (chk "vdp1-ers-noswp" (- *vdp1-swaps* sw1) 0)
    (vdp1-vblank-in)                    ; erases Display FB to 0
    (vdp2-render-frame)
    (chk "vdp1-ers-done"  (screen-pixel 0 0) #x000000))
  ;; 14e. PTMR=2 (auto-plot on swap): does NOT execute on write, executes automatically into Draw FB on VBlank-out swap
  (let ((c0 *vdp1-cmds-run*))
    (declare (type u32 c0))
    (sat-write16 #x05C00006 #x83FF)     ; yellow 1x1 poly at (0,0)
    (sat-write16 #x25D00004 #x0002)     ; PTMR=2: must NOT execute immediately
    (chk "vdp1-ptmr2-wait" (- *vdp1-cmds-run* c0) 0)
    (sat-write16 #x25D00002 #x0003)     ; FBCR: manual swap
    (vdp1-vblank-out)                   ; swaps AND auto-plots yellow into new Draw FB!
    (chk "vdp1-ptmr2-ran"  (- *vdp1-cmds-run* c0) 1)
    (chk "vdp1-ptmr2-px"   (sat-read16 #x05C80000) #x83FF))

  ;; 15. VDP2 Mosaic (MZCTL), Rotation Parameter Window (WCTLD[7:0], RPMD 2/3), and Extended CC (EXCCEN Table 12.2)
  ;; 15a. MZCTL: NBG0 4x2 mosaic + VCS override, and RBG0 horizontal-only mosaic
  (vdp-reset)
  (guest-zero +vdp2-vram+ #x60000)
  (sat-write16 #x25F80000 #x8000)       ; TVMD: DISP=1, 320x224 normal
  (sat-write16 #x05E00300 #x7C00)       ; Back screen at word 0x180 = blue (#x0000FF)
  (sat-write16 #x25F800AC 0) (sat-write16 #x25F800AE #x0180)
  (sat-write16 #x25F80020 #x0001)       ; BGON: NBG0 on
  (sat-write16 #x25F80028 #x0032)       ; CHCTLA: NBG0 RGB555 512x256 bitmap
  (sat-write16 #x25F800F8 #x0004)       ; PRINA: NBG0 prio 4
  (sat-write16 (+ #x05E00000 0)    #x801F) ; (0,0) = red
  (sat-write16 (+ #x05E00000 2)    #x83E0) ; (1,0) = green
  (sat-write16 (+ #x05E00000 8)    #x83E0) ; (4,0) = green
  (sat-write16 (+ #x05E00000 1024) #xFC00) ; (0,1) = blue
  ;; VCS table at VRAM word 0x1000 (byte 0x2000) shifts Y by +1 -> overridden when N0MZE=1
  (sat-write16 #x05E02000 1)
  (sat-write16 #x25F8009A #x0001)       ; SCRCTL: N0VCSC=1
  (sat-write16 #x25F8009C 0) (sat-write16 #x25F8009E #x1000) ; VCSTA0 = word 0x1000
  (sat-write16 #x25F80022 #x1301)       ; MZCTL: V=2 (MZSZV=1), H=4 (MZSZH=3), N0MZE=1
  (vdp2-render-frame)
  (chk "vdp2-mz-n0-snap" (screen-pixel 3 1) #xFF0000) ; (3,1) snaps to (0,0) red; VCS disabled!
  (chk "vdp2-mz-n0-blk1" (screen-pixel 4 0) #x00FF00) ; (4,0) starts next H=4 block (green)
  ;; RBG0 horizontal-only mosaic (V=2, H=4, R0MZE=1): bitmap in bank 2 (word 0x20000 = byte 0x40000), RPA at word 0x10000
  (sat-write16 #x25F80020 #x0010)       ; BGON: RBG0 only
  (sat-write16 #x25F8002A #x3200)       ; CHCTLB: RBG0 RGB555 512x256 bitmap
  (sat-write16 #x25F8003E #x0022)       ; MPOFR: RPA/RPB bitmap bank 2 (word 0x20000)
  (sat-write16 #x25F800FC #x0004)       ; PRIR: RBG0 prio 4
  (sat-write16 #x25F800BC #x0001) (sat-write16 #x25F800BE #x0000) ; RPTAU/L = word 0x10000
  ;; Identity RPA at word 0x10000 (byte 0x20000): dxst=0, dyst=1, dx=1, dy=0, A=1, E=1, kx=1, ky=1
  (sat-write16 (+ #x05E20000 (* 8 2))  #x0001) ; dyst = 1.0
  (sat-write16 (+ #x05E20000 (* 10 2)) #x0001) ; dx = 1.0
  (sat-write16 (+ #x05E20000 (* 14 2)) #x0001) ; A = 1.0
  (sat-write16 (+ #x05E20000 (* 22 2)) #x0001) ; E = 1.0
  (sat-write16 (+ #x05E20000 (* 38 2)) #x0001) ; kx = 1.0
  (sat-write16 (+ #x05E20000 (* 40 2)) #x0001) ; ky = 1.0
  ;; RPB at word 0x10040 (byte 0x20080): identity + mx = 4 (shifts ix by +4)
  (sat-write16 (+ #x05E20080 (* 8 2))  #x0001)
  (sat-write16 (+ #x05E20080 (* 10 2)) #x0001)
  (sat-write16 (+ #x05E20080 (* 14 2)) #x0001)
  (sat-write16 (+ #x05E20080 (* 22 2)) #x0001)
  (sat-write16 (+ #x05E20080 (* 34 2)) #x0004) ; mx = +4
  (sat-write16 (+ #x05E20080 (* 38 2)) #x0001)
  (sat-write16 (+ #x05E20080 (* 40 2)) #x0001)
  ;; Bitmap pixels at bank 2 (byte 0x40000): (0,0)=red, (1,0)=red, (4,0)=green, (5,0)=green, (0,1)=blue
  (sat-write16 (+ #x05E40000 0)    #x801F)
  (sat-write16 (+ #x05E40000 2)    #x801F)
  (sat-write16 (+ #x05E40000 8)    #x83E0)
  (sat-write16 (+ #x05E40000 10)   #x83E0)
  (sat-write16 (+ #x05E40000 1024) #xFC00)
  (sat-write16 #x25F80022 #x1310)       ; MZCTL: V=2, H=4, R0MZE=1
  (vdp2-render-frame)
  (chk "vdp2-mz-r0-horiz" (screen-pixel 3 0) #xFF0000) ; (3,0) snaps horizontally to (0,0) red
  (chk "vdp2-mz-r0-nover" (screen-pixel 0 1) #x0000FF) ; (0,1) NOT vertically mosaiced -> blue!

  ;; 15b. Rotation Parameter Window (WCTLD[7:0], RPMD=3) and RPA coeff-table switch (RPMD=2)
  (sat-write16 #x25F80022 #x0000)       ; disable mosaic
  (sat-write16 #x25F800C0 2) (sat-write16 #x25F800C4 2) ; W0 X=[1..1] (wx=2..2)
  (sat-write16 #x25F800C2 0) (sat-write16 #x25F800C6 0) ; W0 Y=[0..0]
  (sat-write16 #x25F800B0 #x0003)       ; RPMD=3 (Rotation Parameter Window)
  (sat-write16 #x25F800D6 #x0002)       ; WCTLD: RPW0E=1, RPW0A=0 (inside W0 -> RPB, outside -> RPA)
  (vdp2-render-frame)
  (chk "vdp2-rpw-out-a"  (screen-pixel 0 0) #xFF0000) ; outside W0 -> RPA (red)
  (chk "vdp2-rpw-in-b"   (screen-pixel 1 0) #x00FF00) ; inside W0 -> RPB (green)
  (sat-write16 #x25F800D6 #x0003)       ; WCTLD: RPW0E=1, RPW0A=1 (outside W0 -> RPB, inside -> RPA)
  (vdp2-render-frame)
  (chk "vdp2-rpw-inv-b"  (screen-pixel 0 0) #x00FF00) ; outside W0 -> RPB (green)
  (chk "vdp2-rpw-inv-a"  (screen-pixel 1 0) #xFF0000) ; inside W0 -> RPA (red)
  ;; RPMD=2: RPA 1-word coeff table at word 0 (dKAx=1.0): x=0 TP=0 (RPA), x=1 TP=1 (switches to RPB!)
  (sat-write16 (+ #x05E20000 (* 46 2)) #x0001) ; RPA dKAx = 1.0
  (sat-write16 #x05E00000 #x0400)       ; coeff[0]: K=1.0, TP=0 -> RPA
  (sat-write16 #x05E00002 #x8400)       ; coeff[1]: K=1.0, TP=1 -> switch to RPB
  (sat-write16 #x25F800B4 #x0003)       ; KTCTL: RPA KTE=1, KDBS=1 (1-word), KMD=0
  (sat-write16 #x25F800B6 #x0000)       ; KTAOF: 0
  (sat-write16 #x25F800B0 #x0002)       ; RPMD=2
  (vdp2-render-frame)
  (chk "vdp2-rpmd2-a"    (screen-pixel 0 0) #xFF0000) ; TP=0 -> RPA (red)
  (chk "vdp2-rpmd2-b"    (screen-pixel 1 0) #x00FF00) ; TP=1 -> RPB (green)

  ;; 15c. Extended 3-/4-layer Colour Calculation (EXCCEN, CCCTL bit 10, [VDP2UM] Table 12.2)
  (vdp-reset)
  (guest-zero +vdp2-vram+ #x40000)
  (sat-write16 #x25F80000 #x8000)       ; TVMD: DISP=1, 320x224 normal
  (sat-write16 #x25F80020 #x0003)       ; BGON: NBG0 + NBG1
  (sat-write16 #x25F80028 #x3232)       ; CHCTLA: NBG0 & NBG1 RGB555 bitmaps
  (sat-write16 #x25F8003C #x0010)       ; MPOFN: NBG0 bank 0 (word 0), NBG1 bank 1 (word 0x10000 = byte 0x20000)
  (sat-write16 #x25F800F8 #x0405)       ; PRINA: NBG0 prio 5 (top), NBG1 prio 4 (2nd)
  (sat-write16 #x05E00000 #x801F)       ; NBG0 (0,0) = red (31,0,0)
  (sat-write16 #x05E20000 #x83E0)       ; NBG1 (0,0) = green (0,31,0)
  (sat-write16 #x05E00300 #x7C00)       ; Back screen at word 0x180 = blue (0,0,31)
  (sat-write16 #x25F800AC 0) (sat-write16 #x25F800AE #x0180)
  (sat-write16 (+ #x05F00000 4) #x7FFF) ; CRAM[2] = white (31,31,31) for LNCL
  (sat-write16 #x05E00400 #x0002)       ; LCTA word 0x200 = CRAM index 2
  (sat-write16 #x25F800A8 #x8000) (sat-write16 #x25F800AA #x0200)
  (sat-write16 #x25F80108 #x000F)       ; CCRNA: N0CCRT=15 (50/50)
  ;; 3-layer EXCCEN=1 (CRAM Mode 0): S_eff = (G+B)>>1 = (0,15,15) -> (R+S_eff)>>1 = (15,7,7) = #x7B3939
  (sat-write16 #x25F800EC #x0403)       ; CCCTL: EXCCEN | N1CCEN | N0CCEN
  (vdp2-render-frame)
  (chk "vdp2-excc-3l"    (screen-pixel 0 0) #x7B3939)
  ;; 4-layer EXCCEN=1 with LNCL in CRAM Mode 0 (2:1:0 hardware quirk: 4th=0!) -> (23,11,7) = #xBD5A39
  (sat-write16 #x25F800E8 #x0001)       ; LNCLEN: N0LCEN=1
  (sat-write16 #x25F800EC #x0423)       ; CCCTL: EXCCEN | LCCCEN | N1CCEN | N0CCEN
  (vdp2-render-frame)
  (chk "vdp2-excc-4l-m0" (screen-pixel 0 0) #xBD5A39)
  ;; 4-layer EXCCEN=1 with LNCL in CRAM Mode 1 (2:1:1 full RGB!) -> (23,11,11) = #xBD5A5A
  (sat-write16 #x25F8000E #x1000)       ; RAMCTL: CRMD=1
  (vdp2-render-frame)
  (chk "vdp2-excc-4l-m1" (screen-pixel 0 0) #xBD5A5A)
  ;; CRAM Mode 1 palette suppression: NBG1 as 256-col palette bitmap -> 4:0:0 (LNCL only) -> (31,15,15) = #xFF7B7B
  (sat-write16 (+ #x05F00000 6) #x03E0) ; CRAM[3] = green
  (sat-write16 #x05E20000 #x0300)       ; NBG1 pixel (0,0) = palette index 3
  (sat-write16 #x25F80028 #x1232)       ; CHCTLA: NBG1 256-col palette bitmap
  (vdp2-render-frame)
  (chk "vdp2-excc-m1-pal" (screen-pixel 0 0) #xFF7B7B)

  ;; 16. VDP2 Gradation (CCCTL.BOKEN bit 15, BOKN bits 14..12, 1:1:2 horizontal blur, CRMD=0 Normal TV)
  ;; 16a. NBG0 (BOKN=2) as Top layer: left-edge x=0/1, 3-tap x=2, transparent neighbour x=4, and 50/50 ratio
  (vdp-reset)
  (guest-zero +vdp2-vram+ #x40000)
  (sat-write16 #x25F80000 #x8000)       ; TVMD: DISP=1, 320x224 normal
  (sat-write16 #x05E00300 #x7C00)       ; Back screen at word 0x180 = blue (#x0000FF)
  (sat-write16 #x25F800AC 0) (sat-write16 #x25F800AE #x0180)
  (sat-write16 #x25F80020 #x0001)       ; BGON: NBG0
  (sat-write16 #x25F80028 #x0032)       ; CHCTLA: NBG0 RGB555 bitmap
  (sat-write16 #x25F800F8 #x0005)       ; PRINA: NBG0 prio 5
  (sat-write16 (+ #x05E00000 0) #x801C) ; (0,0) = R=28
  (sat-write16 (+ #x05E00000 2) #x800C) ; (1,0) = R=12
  (sat-write16 (+ #x05E00000 4) #x8004) ; (2,0) = R=4
  (sat-write16 (+ #x05E00000 6) #x0000) ; (3,0) = transparent (RGB 0)
  (sat-write16 (+ #x05E00000 8) #x8014) ; (4,0) = R=20
  (sat-write16 #x25F80108 #x001F)       ; CCRNA: N0CCRT=31 (0:32 -> output = grad[x])
  (sat-write16 #x25F800EC #xA001)       ; CCCTL: BOKEN=1 | BOKN=2 (NBG0) | N0CCEN=1
  (vdp2-render-frame)
  (chk "vdp2-bok-x0"     (screen-pixel 0 0) #xE70000) ; x=0 clamp -> R=28 (#xE7)
  (chk "vdp2-bok-x1"     (screen-pixel 1 0) #xA50000) ; x=1: (28+12)>>1 = 20 (#xA5)
  (chk "vdp2-bok-x2"     (screen-pixel 2 0) #x630000) ; x=2: (((28+12)>>1)+4)>>1 = 12 (#x63)
  (chk "vdp2-bok-trans"  (screen-pixel 4 0) #x5A0000) ; x=4: (((4+0)>>1)+20)>>1 = 11 (#x5A)
  (sat-write16 #x25F80108 #x000F)       ; CCRNA: N0CCRT=15 (50/50 Top=12 + grad=20 -> 16 = #x84)
  (vdp2-render-frame)
  (chk "vdp2-bok-mix50"  (screen-pixel 1 0) #x840000)
  ;; 16b. NBG1 (BOKN=4) as 2nd layer behind NBG0 Top
  (sat-write16 #x25F80020 #x0003)       ; BGON: NBG0 + NBG1
  (sat-write16 #x25F80028 #x3232)       ; NBG0 & NBG1 RGB555 bitmaps
  (sat-write16 #x25F8003C #x0010)       ; MPOFN: NBG1 bank 1 (word 0x10000 = byte 0x20000)
  (sat-write16 #x25F800F8 #x0405)       ; PRINA: NBG0 prio 5, NBG1 prio 4
  (sat-write16 (+ #x05E00000 4) #xFC00) ; NBG0 (2,0) = blue
  (sat-write16 (+ #x05E20000 0) #x83E0) ; NBG1 (0,0) = G=31
  (sat-write16 (+ #x05E20000 2) #x81E0) ; NBG1 (1,0) = G=15
  (sat-write16 (+ #x05E20000 4) #x80E0) ; NBG1 (2,0) = G=7 -> (((31+15)>>1)+7)>>1 = 15 (#x7B)
  (sat-write16 #x25F80108 #x001F)       ; N0CCRT=31 -> output = grad[NBG1]
  (sat-write16 #x25F800EC #xC001)       ; CCCTL: BOKEN=1 | BOKN=4 (NBG1) | N0CCEN=1
  (vdp2-render-frame)
  (chk "vdp2-bok-sec"    (screen-pixel 2 0) #x007B00)
  ;; 16c. Sprite (BOKN=0) gradation
  (sat-write16 #x25F80020 #x0000)       ; BGON: BGs off
  (sat-write16 #x25F800E0 #x3020)       ; SPCTL: SPCCCS=3 (CC on RGB sprites), SPCLMD=1, Type 0
  (sat-write16 #x25F800F0 #x0006)       ; PRISA: PRIS0=6
  (sat-write16 #x25F80100 #x001F)       ; CCRSA: SPCCRT0=31
  (sat-write16 #x25F800EC #x8040)       ; CCCTL: BOKEN=1 | BOKN=0 (Sprite) | SPCCEN=1
  (mem-write 16 (+ +vdp1-fb-disp+ 0) #x801C) ; R=28
  (mem-write 16 (+ +vdp1-fb-disp+ 2) #x8004) ; R=4 -> x=1: (28+4)>>1 = 16 (#x84)
  (mem-write 16 (+ +vdp1-fb-disp+ 4) #x8004) ; R=4 -> x=2: (16+4)>>1 = 10 (#x52)
  (vdp2-render-frame)
  (chk "vdp2-bok-sp1"    (screen-pixel 1 0) #x840000)
  (chk "vdp2-bok-sp2"    (screen-pixel 2 0) #x520000)
  ;; 16d. Horizontal mosaic + gradation on NBG0 (H=2 snaps x=1 to x=0 -> c[1]=28 instead of 0)
  (guest-zero +vdp1-fb-disp+ 16)
  (sat-write16 #x25F80020 #x0001)       ; BGON: NBG0
  (sat-write16 (+ #x05E00000 0) #x801C) ; (0,0) = R=28
  (sat-write16 (+ #x05E00000 2) #x0000) ; (1,0) = 0 (overridden by H=2 mosaic -> 28!)
  (sat-write16 (+ #x05E00000 4) #x8004) ; (2,0) = R=4 -> (((28+28)>>1)+4)>>1 = 16 (#x84)
  (sat-write16 #x25F80022 #x0101)       ; MZCTL: H=2 (MZSZH=1), N0MZE=1
  (sat-write16 #x25F800EC #xA001)       ; CCCTL: BOKEN=1 | BOKN=2 (NBG0) | N0CCEN=1
  (vdp2-render-frame)
  (chk "vdp2-bok-mz"     (screen-pixel 2 0) #x840000)
  ;; 16e. CRMD=1 disables gradation -> N0CCRT=31 falls back to blue back screen (#x0000FF)
  (sat-write16 #x25F80022 #x0000)
  (sat-write16 #x25F8000E #x1000)       ; RAMCTL: CRMD=1 (gradation requires CRMD=0!)
  (vdp2-render-frame)
  (chk "vdp2-bok-crmd1"  (screen-pixel 2 0) #x0000FF)

  ;; 17. SH-2 SLEEP fast-forward (single & dual SH-2) and immediate IRQ wake-up
  (saturn-reset)
  (sat-write16 #x06004000 #x001B)       ; SLEEP
  (sat-write16 #x06004002 #x0009)       ; NOP
  (sat-write16 #x06005000 #xE02A)       ; mov #42, r0 (VBlank-in ISR)
  (sat-write16 #x06005002 #x001B)       ; SLEEP
  (sat-write32 #x06000100 #x06005000)   ; VBR+100h (vector 40h = VBlank-in)
  ;; 17a. Master SH-2 enters SLEEP and fast-forwards 1,000,000 cycles in O(1)
  (saturn-sh2-step-one *msh2*)
  (chk "sleep-msh2-halted" (sh-stop *msh2*) 1)
  (chk "sleep-fast-ret"    (saturn-sh2-run *msh2* 1000000) 1000000)
  (chk "sleep-still-halt"  (sh-stop *msh2*) 1)
  ;; 17b. Master SH-2 wakes immediately when unmasked VBlank-in IRQ arrives
  (sat-write32 #x25FE00A0 #x0000BFFE)   ; IMS: unmask VBlank-in (bit 0)
  (scu-raise-irq +scu-irq-vbl-in+)
  (chk "sleep-irq-wake"    (saturn-sh2-run *msh2* 20) 20)
  (chk "sleep-isr-r0"      (aref (sh-r *msh2*) 0) 42)
  (chk "sleep-isr-rehalt"  (sh-stop *msh2*) 1)
  ;; 17c. Dual SH-2: both halted in SLEEP fast-forward the full scanline budget
  (sat-write32 #x25FE00A0 #x0000BFFF)   ; mask SCU IRQs again
  (sat-write32 #x25FE00A4 #xFFFFFFFE)   ; ack VBlank-in
  (setq *ssh2-on* 1)
  (setf (sh-stop *msh2*) 1 (sh-stop *ssh2*) 1)
  (let ((n0 *now*) (i0 *insns*) (si0 *sh2-insns*) (ev *next-event*))
    (declare (type u64 n0 i0 si0 ev))
    (saturn-step-block 1)
    (let ((d (- ev n0)))
      (declare (type u64 d))
      (chk "sleep-dual-insns"  (wrap 32 (- *insns* i0)) (wrap 32 d))
      (chk "sleep-dual-sh2"    (wrap 32 (- *sh2-insns* si0)) (wrap 32 (* 2 d)))
      (chk "sleep-dual-mstop"  (sh-stop *msh2*) 1)
      (chk "sleep-dual-sstop"  (sh-stop *ssh2*) 1)))
  ;; 17d. Dual SH-2: Slave halted in SLEEP wakes immediately on FRT IRQ
  (sat-write16 #x06006000 #xE177)       ; mov #119, r1 (Slave ISR)
  (sat-write16 #x06006002 #x001B)       ; SLEEP
  (sat-write32 (+ #x06000400 (* 4 #x64)) #x06006000) ; Slave VBR + vec 64h
  (setf (sh-irq *ssh2*) 15 (sh-ivec *ssh2*) #x64)
  (setq *active-sh2* 1)
  (chk "sleep-ssh2-wake"   (saturn-sh2-run *ssh2* 20) 20)
  (setq *active-sh2* 0)
  (chk "sleep-ssh2-r1"     (aref (sh-r *ssh2*) 1) 119)
  (chk "sleep-ssh2-rehalt" (sh-stop *ssh2*) 1)

  (chk "unmapped-zero" (wrap 32 *sat-unmapped*) 0)

  (format t "saturn_dev: ~D failures~%" *fail*))

(run-dev-tests)
