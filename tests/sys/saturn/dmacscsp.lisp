;;;; dmacscsp.lisp - unit tests for Saturn SH7604 DMAC, YMF292-F SCSP 32-slot synth, 128-step DSP & CD-DA.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.saturn)

(declaim (type u32 *dmacscsp-fails*))
(defparameter *dmacscsp-fails* 0)

(defmacro check-eq (label got want)
  (let ((g (gensym "G")) (w (gensym "W")))
    `(let ((,g ,got) (,w ,want))
       (declare (type u32 ,g ,w))
       (if (= ,g ,w)
           (say 0 "ok " ,label)
           (progn
             (setq *dmacscsp-fails* (+ *dmacscsp-fails* 1))
             (say 0 "FAIL " ,label " got " (hex ,g 8) " want " (hex ,w 8))))
       nil)))

(defmacro check-s32 (label got want)
  (let ((g (gensym "G")) (w (gensym "W")))
    `(let ((,g ,got) (,w ,want))
       (declare (type s32 ,g ,w))
       (if (= ,g ,w)
           (say 0 "ok " ,label)
           (progn
             (setq *dmacscsp-fails* (+ *dmacscsp-fails* 1))
             (say 0 "FAIL " ,label " got " (hex (wrap 32 ,g) 8) " want " (hex (wrap 32 ,w) 8))))
       nil)))

(defun test-sh7604-dmac ()
  (saturn-reset)
  (setq *audio-on* 0)

  ;; 1. DRCR0/1 (FFFFFE71h/72h) and IPRA (FFFFFEE2h) readback & masking
  (sat-write8 #xFFFFFE71 #xFF)
  (sat-write8 #xFFFFFE72 #x02)
  (check-eq "dmac-drcr0" (sat-read8 #xFFFFFE71) #x03)
  (check-eq "dmac-drcr1" (sat-read8 #xFFFFFE72) #x02)
  (sat-write16 #xFFFFFEE2 #xABCD)
  (check-eq "dmac-ipra" (sat-read16 #xFFFFFEE2) #xABC0)

  ;; 2. Level-sensitive CHCR1.DE before DMAOR.DME (16-bit auto-request, CHCR=5601h, DMAOR=09h)
  (dotimes (i 8)
    (sat-write16 (+ #x06040000 (* i 2)) (wrap 16 (+ #x1000 i)))
    (sat-write16 (+ #x06040100 (* i 2)) 0))
  (sat-write32 #xFFFFFF90 #x06040000)   ; SAR1
  (sat-write32 #xFFFFFF94 #x06040100)   ; DAR1
  (sat-write32 #xFFFFFF98 8)            ; TCR1 = 8 words (16 bytes)
  (sat-write32 #xFFFFFF9C #x5601)       ; CHCR1: DM=01, SM=01, TS=01 (16-bit), AR=1, DE=1 (DME still 0)
  (check-eq "dmac-ch1-armed-idle" (sat-read16 #x06040100) 0)
  (sat-write32 #xFFFFFFB0 #x0009)       ; DMAOR: PR=1, DME=1 -> triggers armed CH1
  (check-eq "dmac-ch1-16b-first" (sat-read16 #x06040100) #x1000)
  (check-eq "dmac-ch1-16b-last"  (sat-read16 #x0604010E) #x1007)
  (check-eq "dmac-ch1-sar-adv"   (sat-read32 #xFFFFFF90) #x06040010)
  (check-eq "dmac-ch1-dar-adv"   (sat-read32 #xFFFFFF94) #x06040110)
  (check-eq "dmac-ch1-tcr-zero"  (sat-read32 #xFFFFFF98) 0)

  ;; 3. Hardware read-1-then-write-0 TE clearing rule
  (sat-write32 #xFFFFFF9C 0)            ; write 0 BEFORE reading CHCR1 -> TE stays 1
  (check-eq "dmac-te-sticky" (logand (sat-read32 #xFFFFFF9C) 2) 2)
  (sat-write32 #xFFFFFF9C 0)            ; write 0 AFTER reading CHCR1 -> TE clears
  (check-eq "dmac-te-cleared" (logand (sat-read32 #xFFFFFF9C) 2) 0)

  ;; 4. 16-byte burst transfer (TS=3, 8 longwords = 32 bytes, DM=01 inc & DM=10 dec)
  (dotimes (i 8)
    (sat-write32 (+ #x06040200 (* i 4)) (wrap 32 (+ #xCAFE0000 i)))
    (sat-write32 (+ #x06040300 (* i 4)) 0))
  (sat-write32 #xFFFFFF80 #x06040200)   ; SAR0
  (sat-write32 #xFFFFFF84 #x06040300)   ; DAR0
  (sat-write32 #xFFFFFF88 8)            ; TCR0 = 8 longwords (2 x 16-byte bursts)
  (sat-write32 #xFFFFFF8C #x5E01)       ; CHCR0: DM=01, SM=01, TS=11 (16B), AR=1, DE=1
  (check-eq "dmac-16B-w0" (sat-read32 #x06040300) #xCAFE0000)
  (check-eq "dmac-16B-w7" (sat-read32 #x0604031C) #xCAFE0007)
  (check-eq "dmac-16B-sar" (sat-read32 #xFFFFFF80) #x06040220)
  (check-eq "dmac-16B-dar" (sat-read32 #xFFFFFF84) #x06040320)
  (sat-read32 #xFFFFFF8C)
  (sat-write32 #xFFFFFF8C 0)

  ;; 5. 8-bit fixed-source fill (TS=0, SM=00 fixed, DM=01 inc)
  (sat-write8 #x06040400 #x5A)
  (sat-write32 #x06040410 0)
  (sat-write32 #xFFFFFF80 #x06040400)
  (sat-write32 #xFFFFFF84 #x06040410)
  (sat-write32 #xFFFFFF88 4)
  (sat-write32 #xFFFFFF8C #x4201)       ; DM=01, SM=00, TS=00 (8-bit), AR=1, DE=1
  (check-eq "dmac-8b-fill" (sat-read32 #x06040410) #x5A5A5A5A)
  (sat-read32 #xFFFFFF8C)
  (sat-write32 #xFFFFFF8C 0)

  ;; 6. DMAC IRQ routing (IPRA[11:8] + VCRDMA0/1, Ch0 beats Ch1 on tie) and Slave SH-2 isolation
  (sat-write16 #xFFFFFEE2 #x0A00)       ; DMAC priority = 10
  (sat-write32 #xFFFFFFA0 #x68)         ; VCRDMA0 = 0x68
  (sat-write32 #xFFFFFFA8 #x69)         ; VCRDMA1 = 0x69
  (sat-write32 #xFFFFFF90 #x06040200)
  (sat-write32 #xFFFFFF94 #x06040500)
  (sat-write32 #xFFFFFF98 1)
  (sat-write32 #xFFFFFF9C #x5A05)       ; CH1 32-bit, AR=1, IE=1, DE=1
  (check-eq "dmac-irq-ch1-lvl" (sh-irq *msh2*) 10)
  (check-eq "dmac-irq-ch1-vec" (sh-ivec *msh2*) #x69)
  (sat-write32 #xFFFFFF80 #x06040200)
  (sat-write32 #xFFFFFF84 #x06040504)
  (sat-write32 #xFFFFFF88 1)
  (sat-write32 #xFFFFFF8C #x5A05)       ; CH0 32-bit, AR=1, IE=1, DE=1 -> Ch0 wins tie
  (check-eq "dmac-irq-ch0-tie" (sh-ivec *msh2*) #x68)
  ;; Slave SH-2 has independent DMAC state
  (setq *active-sh2* 1)
  (check-eq "dmac-slave-isolated" (sat-read32 #xFFFFFFB0) 0)
  (setq *active-sh2* 0)

  ;; 7. Misaligned 32-bit DAR sets DMAOR.AE and aborts without writing
  (sat-read32 #xFFFFFF8C)
  (sat-write32 #xFFFFFF8C 0)
  (sat-write32 #x06040600 #x11223344)
  (sat-write32 #xFFFFFF80 #x06040200)
  (sat-write32 #xFFFFFF84 #x06040602)   ; misaligned for 32-bit
  (sat-write32 #xFFFFFF88 1)
  (sat-write32 #xFFFFFF8C #x5A01)
  (check-eq "dmac-ae-set" (logand (sat-read32 #xFFFFFFB0) 4) 4)
  (check-eq "dmac-ae-no-write" (sat-read32 #x06040600) #x11223344)
  nil)

(defun test-scsp-synth ()
  (saturn-reset)
  (setq *audio-on* 0)

  ;; 1. 16-bit big-endian PCM playback with SDIR=1, DISDL=7, DIPAN=0 (center), MVOL=15
  (mem-write 16 (+ +scsp-ram+ #x1000) #x4000) ; +16384
  (mem-write 16 (+ +scsp-ram+ #x1002) #x2000) ; +8192
  (mem-write 16 (+ +scsp-ram+ #x1004) #xE000) ; -8192
  (mem-write 16 (+ +scsp-ram+ #x1006) #xC000) ; -16384
  (scsp-write16 #x400 #x020F)           ; MEM4MB=1, MVOL=15 (0 dB)
  (scsp-write16 #x002 #x1000)           ; Slot 0 SA = 0x1000
  (scsp-write16 #x004 0)                ; LSA = 0
  (scsp-write16 #x006 4)                ; LEA = 4
  (scsp-write16 #x008 #x001F)           ; AR = 31 (instant attack)
  (scsp-write16 #x00A #x001F)           ; RR = 31
  (scsp-write16 #x00C #x0100)           ; SDIR = 1, TL = 0
  (scsp-write16 #x010 #x0000)           ; OCT = 0, FNS = 0 (1.0 sample/tick)
  (scsp-write16 #x016 #xE000)           ; DISDL = 7 (0 dB), DIPAN = 0 (center)
  (scsp-write16 #x000 #x1820)           ; KYONEX=1, KYONB=1, LPCTL=1 (Normal), PCM8B=0
  (scsp-tick-sample)
  (check-s32 "scsp-pcm16-s0-l" *scsp-last-l* 16384)
  (check-s32 "scsp-pcm16-s0-r" *scsp-last-r* 16384)
  (scsp-tick-sample)
  (check-s32 "scsp-pcm16-s1-l" *scsp-last-l* 8192)
  ;; Test DIPAN: 0Fh = hard Right (Left muted), 1Fh = hard Left (Right muted)
  (scsp-write16 #x016 #xEF00)           ; DISDL=7, DIPAN=0Fh -> Right only
  (scsp-tick-sample)
  (check-s32 "scsp-pan-r-only-l" *scsp-last-l* 0)
  (check-s32 "scsp-pan-r-only-r" *scsp-last-r* -8192)
  (scsp-write16 #x016 #xFF00)           ; DISDL=7, DIPAN=1Fh -> Left only
  (scsp-tick-sample)
  (check-s32 "scsp-pan-l-only-l" *scsp-last-l* -16384)
  (check-s32 "scsp-pan-l-only-r" *scsp-last-r* 0)
  ;; Normal loop wraps back to LSA=0 -> +16384
  (scsp-write16 #x016 #xE000)
  (scsp-tick-sample)
  (check-s32 "scsp-loop-normal-wrap" *scsp-last-l* 16384)

  ;; 2. Key-off enters Release (SGC=3 in monitor 408h) and eventually silences slot
  (scsp-write16 #x408 #x0000)           ; MSLC = slot 0
  (scsp-write16 #x00C #x0000)           ; SDIR = 0 (enable EG attenuation)
  (scsp-write16 #x000 #x1020)           ; KYONEX=1, KYONB=0 -> key-off
  (check-eq "scsp-mon-sgc-rel" (ldb (byte 2 5) (scsp-read16 #x408)) 3)
  (dotimes (k 400) (scsp-tick-sample))
  (check-eq "scsp-rel-eg-max" (ldb (byte 5 0) (scsp-read16 #x408)) 31)
  (check-s32 "scsp-rel-silent" *scsp-last-l* 0)

  ;; 3. 8-bit PCM (PCM8B=1), SBCTL bit-XOR, and LPCTL=0 one-shot stop at LEA
  (mem-write 8 (+ +scsp-ram+ #x2000) #x40) ; +16384
  (mem-write 8 (+ +scsp-ram+ #x2001) #x20) ; +8192
  (scsp-write16 #x022 #x2000)           ; Slot 1 SA = 0x2000
  (scsp-write16 #x024 0)                ; LSA = 0
  (scsp-write16 #x026 2)                ; LEA = 2
  (scsp-write16 #x028 #x001F)           ; AR = 31
  (scsp-write16 #x02C #x0100)           ; SDIR = 1
  (scsp-write16 #x030 #x0000)           ; OCT=0, FNS=0
  (scsp-write16 #x036 #xE000)           ; DISDL=7, DIPAN=0
  (scsp-write16 #x020 #x1C10)           ; KYONEX=1, KYONB=1, SBCTL1=1 (XOR 8000h), LPCTL=0, PCM8B=1
  (scsp-tick-sample)
  ;; 0x4000 ^ 0x8000 = 0xC000 = -16384
  (check-s32 "scsp-pcm8-sbctl" *scsp-last-l* -16384)
  (scsp-tick-sample)
  ;; 0x2000 ^ 0x8000 = 0xA000 = -24576
  (check-s32 "scsp-pcm8-s1" *scsp-last-l* -24576)
  (scsp-tick-sample)
  ;; Past LEA=2 in LPCTL=0 -> stopped (0)
  (check-s32 "scsp-lpctl0-stop" *scsp-last-l* 0)
  ;; Key-off slot 1
  (scsp-write16 #x020 #x1000)

  ;; 4. SSCTL=1 17-bit noise LFSR produces non-zero output
  (scsp-write16 #x048 #x001F)           ; Slot 2 AR = 31
  (scsp-write16 #x04C #x0100)           ; SDIR = 1
  (scsp-write16 #x056 #xE000)           ; DISDL = 7
  (scsp-write16 #x040 #x1880)           ; KYONEX=1, KYONB=1, SSCTL=1 (Noise)
  (scsp-tick-sample)
  (check-eq "scsp-noise-nz" (if (/= *scsp-last-l* 0) 1 0) 1)
  (scsp-write16 #x040 #x1000)           ; Key-off slot 2
  (scsp-write16 #x056 0)                ; Mute slot 2

  ;; 5. CD-DA EXTS[0..1] mix via Slot 16 (216h) and Slot 17 (236h) EFSDL/EFPAN
  (dotimes (i 588)
    (mem-write 16 (+ +stage-base+ (ash i 2)) #x3000 :le)     ; L = +12288
    (mem-write 16 (+ +stage-base+ (ash i 2) 2) #x1000 :le))  ; R = +4096
  (scsp-cdda-push +stage-base+)
  ;; EFSDL=0 on slots 16 & 17 -> muted (no fallback to DISDL)
  (scsp-write16 #x216 #xE000)           ; Slot 16 DISDL=7, EFSDL=0
  (scsp-write16 #x236 #xE000)           ; Slot 17 DISDL=7, EFSDL=0
  (scsp-tick-sample)
  (check-s32 "scsp-cdda-muted-l" *scsp-last-l* 0)
  (check-s32 "scsp-cdda-muted-r" *scsp-last-r* 0)
  (check-eq  "scsp-exts-ee0" (scsp-read16 #xEE0) #x3000)
  (check-eq  "scsp-exts-ee2" (scsp-read16 #xEE2) #x1000)
  ;; Route Slot 16 EXTS[0] hard Left (EFSDL=7, EFPAN=1Fh) and Slot 17 EXTS[1] hard Right (EFSDL=7, EFPAN=0Fh)
  (scsp-write16 #x216 #x00FF)
  (scsp-write16 #x236 #x00EF)
  (scsp-tick-sample)
  (check-s32 "scsp-cdda-mix-l" *scsp-last-l* 12288)
  (check-s32 "scsp-cdda-mix-r" *scsp-last-r* 4096)
  ;; MVOL = 0xD (-6 dB -> /2)
  (scsp-write16 #x400 #x020D)
  (scsp-tick-sample)
  (check-s32 "scsp-mvol-6db-l" *scsp-last-l* 6144)
  (check-s32 "scsp-mvol-6db-r" *scsp-last-r* 2048)
  ;; Mute CD-DA before remaining tests
  (scsp-write16 #x216 0)
  (scsp-write16 #x236 0)
  (scsp-write16 #x400 #x020F)

  ;; 6. LPCTL=3 Alternate (ping-pong) loop between LSA=1 and LEA=3
  (mem-write 16 (+ +scsp-ram+ #x3000) #x1000)
  (mem-write 16 (+ +scsp-ram+ #x3002) #x2000)
  (mem-write 16 (+ +scsp-ram+ #x3004) #x3000)
  (mem-write 16 (+ +scsp-ram+ #x3006) #x4000)
  (scsp-write16 #x062 #x3000)           ; Slot 3 SA = 0x3000
  (scsp-write16 #x064 1)                ; LSA = 1
  (scsp-write16 #x066 3)                ; LEA = 3
  (scsp-write16 #x068 #x001F)           ; AR = 31
  (scsp-write16 #x06C #x0100)           ; SDIR = 1
  (scsp-write16 #x070 #x0000)           ; OCT = 0, FNS = 0
  (scsp-write16 #x076 #xE000)           ; DISDL = 7, DIPAN = 0
  (scsp-write16 #x060 #x1860)           ; KYONEX=1, KYONB=1, LPCTL=3 (Alternate)
  (scsp-tick-sample) (check-s32 "scsp-pp-0" *scsp-last-l* #x1000)
  (scsp-tick-sample) (check-s32 "scsp-pp-1" *scsp-last-l* #x2000)
  (scsp-tick-sample) (check-s32 "scsp-pp-2" *scsp-last-l* #x3000)
  (scsp-tick-sample) (check-s32 "scsp-pp-3" *scsp-last-l* #x4000)
  (scsp-tick-sample) (check-s32 "scsp-pp-2b" *scsp-last-l* #x3000)
  (scsp-tick-sample) (check-s32 "scsp-pp-1b" *scsp-last-l* #x2000)
  (scsp-tick-sample) (check-s32 "scsp-pp-2c" *scsp-last-l* #x3000)
  (scsp-write16 #x060 #x1000)
  (scsp-write16 #x076 0)

  ;; 7. Sound stack FM modulation (Slot 4 writes +16384 to stack[4], Slot 5 MDL=9 reads offset +256)
  (mem-write 16 (+ +scsp-ram+ #x4000) #x4000) ; Slot 4 modulator = +16384
  (mem-write 16 (+ +scsp-ram+ #x5000) #x1111) ; Slot 5 carrier[0]
  (mem-write 16 (+ +scsp-ram+ #x5200) #x5555) ; Slot 5 carrier[256] (+16384 >> 6 = 256)
  (scsp-write16 #x082 #x4000) (scsp-write16 #x084 0) (scsp-write16 #x086 1)
  (scsp-write16 #x088 #x001F) (scsp-write16 #x08C #x0100) (scsp-write16 #x090 #x0000) (scsp-write16 #x096 0)
  (scsp-write16 #x0A2 #x5000) (scsp-write16 #x0A4 0) (scsp-write16 #x0A6 512)
  (scsp-write16 #x0A8 #x001F) (scsp-write16 #x0AC #x0100)
  (scsp-write16 #x0AE #x9104)           ; MDL=9, MDXSL=4, MDYSL=4 (both stack[4])
  (scsp-write16 #x0B0 #x0000) (scsp-write16 #x0B6 #xE000)
  (scsp-write16 #x080 #x0820)           ; Slot 4 KYONB=1, LPCTL=1
  (scsp-write16 #x0A0 #x1820)           ; Slot 5 KYONEX=1, KYONB=1, LPCTL=1
  (scsp-tick-sample)
  (check-s32 "scsp-fm-carrier" *scsp-last-l* #x5555)
  (scsp-write16 #x080 #x0000) (scsp-write16 #x0A0 #x1000)
  (scsp-write16 #x0B6 0)

  ;; 8. EG edge cases: LPSLNK=1 holds Attack until LSA, and D1R=0 + DL=0 advances Decay 1 -> Decay 2
  (scsp-write16 #x0C2 #x1000)           ; Slot 6 SA = 0x1000
  (scsp-write16 #x0C4 3)                ; LSA = 3
  (scsp-write16 #x0C6 8)                ; LEA = 8
  (scsp-write16 #x0C8 #x001F)           ; D2R=0, D1R=0, AR=31 (instant Attack to eg=0)
  (scsp-write16 #x0CA #x4000)           ; LPSLNK=1, DL=0, RR=0
  (scsp-write16 #x0CC #x0000)           ; SDIR=0, TL=0
  (scsp-write16 #x0D0 #x0000)           ; OCT=0, FNS=0 (1 sample/tick)
  (scsp-write16 #x0D6 #x0000)
  (scsp-write16 #x0C0 #x1820)           ; KYONEX=1, KYONB=1, LPCTL=1
  (scsp-write16 #x408 #x3000)           ; MSLC = slot 6 (6 << 11 = 0x3000)
  (scsp-tick-sample)                    ; addr 0 -> 1 (< LSA=3): stays Attack (SGC=0)
  (check-eq "scsp-lpslnk-hold" (ldb (byte 2 5) (scsp-read16 #x408)) 0)
  (scsp-tick-sample)                    ; addr 1 -> 2 (< LSA=3): still Attack (SGC=0)
  (check-eq "scsp-lpslnk-hold2" (ldb (byte 2 5) (scsp-read16 #x408)) 0)
  (scsp-tick-sample)                    ; addr 2 -> 3 (>= LSA=3): LPSLNK -> Decay 1, D1R=0 & DL=0 -> Decay 2 (SGC=2)
  (check-eq "scsp-d1r0-dl0-d2" (ldb (byte 2 5) (scsp-read16 #x408)) 2)
  nil)

(defun test-scsp-dsp ()
  (saturn-reset)
  (setq *audio-on* 0)

  ;; 1. 16-bit floating-point pack/unpack boundary vectors (normal & subnormal E=0..15)
  (check-eq  "dsp-pack-0"       (scsp-dsp-pack16 0) #x6000)
  (check-s32 "dsp-unpack-0"     (scsp-dsp-unpack16 #x6000) 0)
  (check-eq  "dsp-pack-max"     (scsp-dsp-pack16 #x7FFFFF) #x07FF)
  (check-s32 "dsp-unpack-max"   (scsp-dsp-unpack16 #x07FF) #x7FF800)
  (check-eq  "dsp-pack-400000"  (scsp-dsp-pack16 #x400000) #x0000)
  (check-s32 "dsp-unpack-400000" (scsp-dsp-unpack16 #x0000) #x400000)
  (check-eq  "dsp-pack-sub-pos" (scsp-dsp-pack16 #x0007FF) #x67FF)
  (check-s32 "dsp-unpack-sub-p" (scsp-dsp-unpack16 #x67FF) #x0007FF)
  (check-eq  "dsp-pack-nrm-pos" (scsp-dsp-pack16 #x000800) #x5800)
  (check-s32 "dsp-unpack-nrm-p" (scsp-dsp-unpack16 #x5800) #x000800)
  (check-eq  "dsp-pack-neg1"    (scsp-dsp-pack16 -1) #xE7FF)
  (check-s32 "dsp-unpack-neg1"  (scsp-dsp-unpack16 #xE7FF) -1)
  (check-s32 "dsp-unpack-e15"   (scsp-dsp-unpack16 #xFFFF) -1)
  (check-eq  "dsp-pack-n2049"   (scsp-dsp-pack16 -2049) #xDFFF)
  (check-s32 "dsp-unpack-n2049" (scsp-dsp-unpack16 #xDFFF) -2049)
  (check-eq  "dsp-pack-min"     (scsp-dsp-pack16 -8388608) #x8000)
  (check-s32 "dsp-unpack-min"   (scsp-dsp-unpack16 #x8000) -8388608)

  ;; 2. DSP register map read/write layout (COEF/MADRS/unmapped/TEMP/MEMS/MIXS/EFREG)
  (scsp-write16 #x700 #xFFF7)           ; COEF[0]: low 3 bits ignored -> FFF0h
  (check-eq "dsp-coef-mask"  (scsp-read16 #x700) #xFFF0)
  (scsp-write16 #x780 #x1234)           ; MADRS[0]
  (check-eq "dsp-madrs-rw"   (scsp-read16 #x780) #x1234)
  (scsp-write16 #x7C0 #xBEEF)           ; unmapped 7C0h..7FFh
  (check-eq "dsp-7c0-unmap"  (scsp-read16 #x7C0) 0)
  (scsp-write16 #xC00 #xFF5A)           ; TEMP[0] lo: bits [7:0] only
  (scsp-write16 #xC02 #x1234)           ; TEMP[0] hi: bits [23:8]
  (check-eq "dsp-temp-lo"    (scsp-read16 #xC00) #x005A)
  (check-eq "dsp-temp-hi"    (scsp-read16 #xC02) #x1234)
  (scsp-write16 #xE80 #xFFF9)           ; MIXS[0] lo: bits [3:0] only
  (scsp-write16 #xE82 #xABCD)           ; MIXS[0] hi: bits [19:4]
  (check-eq "dsp-mixs-lo"    (scsp-read16 #xE80) #x0009)
  (check-eq "dsp-mixs-hi"    (scsp-read16 #xE82) #xABCD)
  (scsp-write16 #xEC0 #x8001)           ; EFREG[0]
  (check-eq "dsp-efreg-rw"   (scsp-read16 #xEC0) #x8001)

  ;; 3. End-to-end 128-step DSP microcode:
  ;;    Slot 0 (+16384, DISDL=0, ISEL=2, IMXL=7) -> MIXS[2]
  ;;    Step 0: MAC = MIXS[2] * COEF[1](+0.5) = +8192<<8 (+200000h)
  ;;    Step 1: EWT->EFREG[3] (+8192), TWT->TEMP[5], MWT->ring buf (float pack, RBP=4 -> 8000h)
  ;;    Step 2: commits MWT, triggers MRD from same ring buf address
  ;;    Step 3: commits MRD (unpacks float -> ReadValue)
  ;;    Step 4: IWT->MEMS[4] (verifies 2-step MRD->IWT latency)
  ;;    Step 5: MAC = MEMS[4] * COEF[1](+0.5) + TEMP[5] = +12288<<8 (+300000h)
  ;;    Step 6: EWT->EFREG[4] (+12288)
  ;;    Slot 3 EFSDL=7, EFPAN=1Fh (hard L) + Slot 4 EFSDL=7, EFPAN=0Fh (hard R)
  (saturn-reset)
  (setq *audio-on* 0)
  (mem-write 16 (+ +scsp-ram+ #x1000) #x4000) ; Slot 0 sample = +16384
  (scsp-write16 #x400 #x020F)           ; MEM4MB=1, MVOL=15 (0 dB)
  (scsp-write16 #x402 #x0004)           ; RBL=0 (8192 words), RBP=4 (word 4000h = byte 8000h)
  (scsp-write16 #x002 #x1000)           ; Slot 0 SA = 1000h
  (scsp-write16 #x004 0) (scsp-write16 #x006 1)
  (scsp-write16 #x008 #x001F)           ; AR = 31
  (scsp-write16 #x00C #x0100)           ; SDIR = 1
  (scsp-write16 #x014 #x0017)           ; ISEL = 2 (bits 6:3), IMXL = 7 (bits 2:0, 0 dB)
  (scsp-write16 #x016 #x0000)           ; DISDL = 0 (dry muted)
  (scsp-write16 #x076 #x00FF)           ; Slot 3: EFSDL = 7, EFPAN = 1Fh (EFREG[3] hard Left)
  (scsp-write16 #x096 #x00EF)           ; Slot 4: EFSDL = 7, EFPAN = 0Fh (EFREG[4] hard Right)
  (scsp-write16 #x702 #x4000)           ; COEF[1] = +2048 (+0.5 in Q12, shifted <<3 = 4000h)
  (scsp-write16 #x780 #x0010)           ; MADRS[0] = 0x0010 -> word 4010h = byte 8020h
  ;; Step 0: XSEL=1, YSEL=1, IRA=22h (MIXS[2]), ZERO=1, CRA=1
  (scsp-write16 #x800 #x0000) (scsp-write16 #x802 #xA880)
  (scsp-write16 #x804 #x0002) (scsp-write16 #x806 #x0200)
  ;; Step 1: TWT=1 TWA=5, MWT=1 EWT=1 EWA=3 ZERO=1, MASA=0 NOFL=0
  (scsp-write16 #x808 #x0085) (scsp-write16 #x80A #x0000)
  (scsp-write16 #x80C #x5302) (scsp-write16 #x80E #x0000)
  ;; Step 2: MRD=1 ZERO=1, MASA=0 NOFL=0
  (scsp-write16 #x810 #x0000) (scsp-write16 #x812 #x0000)
  (scsp-write16 #x814 #x2002) (scsp-write16 #x816 #x0000)
  ;; Step 3: NOP (ZERO=1) while step 2 MRD commits into ReadValue
  (scsp-write16 #x818 #x0000) (scsp-write16 #x81A #x0000)
  (scsp-write16 #x81C #x0002) (scsp-write16 #x81E #x0000)
  ;; Step 4: IWT=1 IWA=4 ZERO=1
  (scsp-write16 #x820 #x0000) (scsp-write16 #x822 #x0024)
  (scsp-write16 #x824 #x0002) (scsp-write16 #x826 #x0000)
  ;; Step 5: TRA=5, XSEL=1 YSEL=1 IRA=4 (MEMS[4]), BSEL=0 ZERO=0, CRA=1
  (scsp-write16 #x828 #x0500) (scsp-write16 #x82A #xA100)
  (scsp-write16 #x82C #x0000) (scsp-write16 #x82E #x0200)
  ;; Step 6: EWT=1 EWA=4 ZERO=1
  (scsp-write16 #x830 #x0000) (scsp-write16 #x832 #x0000)
  (scsp-write16 #x834 #x1402) (scsp-write16 #x836 #x0000)
  ;; Key-on Slot 0 and run one 44.1 kHz sample
  (scsp-write16 #x000 #x1820)           ; KYONEX=1, KYONB=1, LPCTL=1
  (scsp-tick-sample)
  (check-eq  "dsp-ring-float" (mem-read 16 (+ +scsp-ram+ #x8020)) (scsp-dsp-pack16 #x200000))
  (check-s32 "dsp-mems4"      (aref *scsp-dsp-mems* 4) #x200000)
  (check-s32 "dsp-efreg3"     (aref *scsp-dsp-efreg* 3) 8192)
  (check-s32 "dsp-efreg4"     (aref *scsp-dsp-efreg* 4) 12288)
  (check-s32 "dsp-out-l"      *scsp-last-l* 8192)
  (check-s32 "dsp-out-r"      *scsp-last-r* 12288)
  (check-s32 "dsp-mixs-clr"   (aref *scsp-dsp-mixs* 2) 0)
  (check-eq  "dsp-mdec-dec"   *scsp-dsp-mdec* #xFFFF)

  ;; 4. NOFL=1 (w3 bit 8) linear mode + TABLE=1 + NXADR=1 bypasses float pack and MDEC_CT
  (scsp-write16 #x782 #x0020)           ; MADRS[1] = 0x0020 -> +NXADR=0x0021 -> word 4021h = byte 8042h
  (mem-write 16 (+ +scsp-ram+ #x8042) #x0000)
  ;; Step 10: load +1024<<8 via COEF[2]=+0.25 (2000h) * MIXS[2] (+16384<<8) -> +4096<<8
  (scsp-write16 #x704 #x2000)           ; COEF[2] = +1024 (+0.25)
  ;; Step 10 (850h): XSEL=1, YSEL=1, IRA=4 (MEMS[4] = +200000h), ZERO=1, CRA=2
  (scsp-write16 #x850 #x0000) (scsp-write16 #x852 #xA100)
  (scsp-write16 #x854 #x0002) (scsp-write16 #x856 #x0400)
  ;; Step 11 (858h): TABLE=1, MWT=1, ZERO=1, NOFL=1 (w3 bit 8), MASA=1 (bits 6:2 = 04h), NXADR=1
  (scsp-write16 #x858 #x0000) (scsp-write16 #x85A #x0000)
  (scsp-write16 #x85C #xC002) (scsp-write16 #x85E #x0105)
  (scsp-tick-sample)
  ;; MEMS[4] (+200000h) * 0.25 = +80000h -> >>8 = +2048 (0800h) written linearly at 8042h
  (check-eq "dsp-nofl-table" (mem-read 16 (+ +scsp-ram+ #x8042)) #x0800)

  ;; 5. BSEL=1/NEGB=1 accumulation, SHFT=1 (+1 bit with 24-bit clamp), and ADRL/ADREB signed -1 offset
  (saturn-reset)
  (setq *audio-on* 0)
  (scsp-write16 #x402 #x0004)           ; RBL=0, RBP=4 (word 4000h = byte 8000h)
  (scsp-write16 #x700 #x4000)           ; COEF[0] = +2048 (+0.5)
  (scsp-write16 #x780 #x0030)           ; MADRS[0] = 0x0030
  ;; Put -1<<16 (FF0000h) in MEMS[0] so ADRL (SHFT=0) latches ADRS_REG = FFFh (-1 signed 12-bit)
  (scsp-write16 #xE00 #x0000) (scsp-write16 #xE02 #xFF00)
  ;; Put +600000h in MEMS[1] (24-bit signed)
  (scsp-write16 #xE04 #x0000) (scsp-write16 #xE06 #x6000)
  ;; Step 0 (800h): IRA=0 (MEMS[0]=-10000h), ADRL=1 -> ADRS_REG=FFFh (-1); MAC = MEMS[0]*0 + 0 = 0
  ;;   Wait: put XSEL=1, YSEL=1, IRA=1 (MEMS[1]=+600000h), CRA=0 (+0.5), ZERO=1 -> SFT_REG = +300000h
  ;;   Do ADRL on step 0 with IRA=0 first, then MAC on step 1!
  ;; Step 0: IRA=0, ADRL=1, ZERO=1 -> ADRS_REG = FFFh (-1)
  (scsp-write16 #x800 #x0000) (scsp-write16 #x802 #x0000)
  (scsp-write16 #x804 #x0082) (scsp-write16 #x806 #x0000)
  ;; Step 1: XSEL=1, YSEL=1, IRA=1 (+600000h), ZERO=1, CRA=0 (+0.5) -> SFT_REG = +300000h
  (scsp-write16 #x808 #x0000) (scsp-write16 #x80A #xA040)
  (scsp-write16 #x80C #x0002) (scsp-write16 #x80E #x0000)
  ;; Step 2: XSEL=1, YSEL=1, IRA=1 (+600000h), BSEL=1, NEGB=0, ZERO=0, CRA=0 (+0.5)
  ;;   MAC = +300000h + SFT_REG(+300000h) = +600000h
  (scsp-write16 #x810 #x0000) (scsp-write16 #x812 #xA040)
  (scsp-write16 #x814 #x0001) (scsp-write16 #x816 #x0000)
  ;; Step 3: SHFT=1 (<<1 clamp: +600000h<<1 = +C00000h -> clamped +7FFFFFh!), EWT=1 EWA=0,
  ;;   TABLE=1 MWT=1 NOFL=1 MASA=0 ADREB=1 (MADRS[0] + (-1) = 002Fh -> word 402Fh = byte 805Eh)
  ;;   Also MAC with BSEL=1, NEGB=1, ZERO=0, XSEL=1, YSEL=1, IRA=1, CRA=0 (+0.5):
  ;;   +300000h + (-600000h) = -300000h
  (scsp-write16 #x818 #x0000) (scsp-write16 #x81A #xA040)
  (scsp-write16 #x81C #xD015) (scsp-write16 #x81E #x0102)
  ;; Step 4: SHFT=0, EWT=1 EWA=1 -> EFREG[1] = -300000h >> 8 = -12288 (D000h); commits step 3 MWT
  (scsp-write16 #x820 #x0000) (scsp-write16 #x822 #x0000)
  (scsp-write16 #x824 #x1102) (scsp-write16 #x826 #x0000)
  (scsp-tick-sample)
  ;; Clamped +7FFFFFh >> 8 = +32767 (7FFFh) in EFREG[0] and written to byte 805Eh
  (check-s32 "dsp-shft1-clamp" (aref *scsp-dsp-efreg* 0) 32767)
  (check-eq  "dsp-adreb-neg1"  (mem-read 16 (+ +scsp-ram+ #x805E)) #x7FFF)
  ;; NEGB=1 accumulation: +300000h - 600000h = -300000h -> -12288 in EFREG[1]
  (check-s32 "dsp-bsel-negb"   (aref *scsp-dsp-efreg* 1) -12288)
  nil)

(define-entry main "main" ()
  (test-sh7604-dmac)
  (test-scsp-synth)
  (test-scsp-dsp)
  (if (= *dmacscsp-fails* 0)
      (say 0 "PASS saturn_dmacscsp")
      (say 0 "FAIL saturn_dmacscsp count=" (udec *dmacscsp-fails*)))
  (if (= *dmacscsp-fails* 0) 0 1))
