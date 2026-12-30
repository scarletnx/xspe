;;;; units.lisp - PS2 :STREAM units (PS2-GS & PS2-SPU2) via CORE:CONCPLAN: bit-exact parity across inline, 2-thread, 4-core, and --deterministic modes.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Runs the exact same PS2 GS (DMA2 normal + chain PACKED/REGLIST/IMAGE + immediate RAM clobber,
;;;; VU1 XGKICK PATH1 + immediate VU1 data clobber, VIF1 DIRECT PATH2, MMIO GIF FIFO PATH3,
;;;; MSKPATH3/GIF_MODE masking, SIGNAL/FINISH/LABEL + CSR/SIGLBLID/INTC line 0, Local->Host TRXDIR=1
;;;; readback via VIF1 FIFO and DMA1, 3-frame VBLANK picture hash sequence, mid-stream GIF_CTRL reset)
;;;; and SPU2 (48 kHz Core 0 + Core 1 voices, icnt-due async bursts, register/DMA4/DMA7 barriers,
;;;; key-off release to silence with exact block count, AutoDMA waiting DMA, IRQA line 9) workload across:
;;;;   - Mode 1 (4-core): non-deterministic host -> both PS2-GS and PS2-SPU2 on 2 dedicated workers (lower_ps2_units)
;;;;   - Mode 1b (2-thread): non-deterministic 2-thread host -> both units packed onto 1 shared worker
;;;;   - Mode 0 (--deterministic): both units inline
;;;;   - Mode 3 (1-core): CORE:CONCPLAN keeps both units inline
;;;; Asserts 100% bit-exact 16-word digest parity (including 3-frame hash sequence) across all modes.

(in-package :sys.ps2)

(declaim (type (simple-array u64 (16)) *u-ref* *u-got*)
         (type u32 *u-at*))
(defparameter *u-ref* (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *u-got* (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *u-at* 0)

(defun u-fail (code)
  (declare (type u32 code))
  (host-write-string "FAIL ")
  (host-write-udec code)
  (host-newline)
  nil)

(defun u-check (ok code)
  (declare (type u32 code))
  (unless ok (u-fail code))
  nil)

(defun u-mix (h v)
  (declare (type u64 h v))
  (wrap 64 (* (logxor h v) #x100000001B3)))

(defun u-q (lo hi)
  (declare (type u64 lo hi))
  (ram-write64 *u-at* lo)
  (ram-write64 (+ *u-at* 8) hi)
  (setq *u-at* (+ *u-at* 16))
  nil)

(defun u-vuq (qidx lo hi)
  (declare (type u32 qidx) (type u64 lo hi))
  (let ((a (+ +vu1-data+ (ash qidx 4))))
    (declare (type u32 a))
    (mem-write 64 a (bswap 64 lo))
    (mem-write 64 (+ a 8) (bswap 64 hi)))
  nil)

(defun u-clobber-ram (base qwords)
  (declare (type u32 base qwords))
  (dotimes (i qwords)
    (ram-write64 (+ base (ash i 4)) #xDEADBEEFCAFEBABE)
    (ram-write64 (+ base (ash i 4) 8) #x0123456789ABCDEF))
  nil)

(defun u-clobber-vu1 (qwords)
  (declare (type u32 qwords))
  (dotimes (i qwords)
    (u-vuq i #xBAD0BAD0BAD0BAD0 #xFEE1DEAD00001111))
  nil)

(defun u-hash-ram64 (base qwords)
  (declare (type u32 base qwords))
  (let ((h #xCBF29CE484222325))
    (declare (type u64 h))
    (dotimes (i qwords)
      (setq h (u-mix h (ram-read64 (+ base (ash i 4))))
            h (u-mix h (ram-read64 (+ base (ash i 4) 8)))))
    h))

(defun u-hash-iop16 (base halves)
  (declare (type u32 base halves))
  (let ((h #xCBF29CE484222325))
    (declare (type u64 h))
    (dotimes (i halves)
      (setq h (u-mix h (ram-read16 (+ +iop-flat+ base (ash i 1))))))
    h))

(defun u-hash-spu2-ram ()
  (let ((h #xCBF29CE484222325)
        (ram (spu2-ram *spu2*)))
    (declare (type u64 h))
    ;; Core 0 + Core 1 capture areas (#x400..#x1FFF)
    (dotimes (i #x1C00)
      (setq h (u-mix h (aref ram (+ #x400 i)))))
    h))

(defun u-hash-sound-block ()
  (let ((h #xCBF29CE484222325)
        (blk lib::*sound-block*))
    (declare (type u64 h) (type u32 blk))
    (when (> blk 1)
      (dotimes (i 512)
        (setq h (u-mix h (core:mem-read 32 (+ blk (ash i 2)))))))
    h))

(defun u-a+d-tag (nloop eop)
  (declare (type u32 nloop) (type u8 eop))
  (u-q (logior nloop (ash eop 15) (ash 1 60)) #xE)
  nil)

(defun u-dma-tag (id qwc addr)
  (declare (type u32 id qwc addr))
  (u-q (logior qwc (ash id 28) (ash (the u64 addr) 32)) 0)
  nil)

(defun u-setup-gs ()
  "Reset GS/GIF/DMAC and configure a 320x240 PSMCT32 framebuffer at fbp=0"
  (ps2-gs-sync-all)
  (icnt-reset)
  (isa.gs:gs-reset *gsm*)
  (gif-reset *gif1*)
  (gif-reset *gif2*)
  (gif-reset *gif3*)
  (setq *pictures* 0 *pic-key* #xFFFFFFFFFFFFFFFF *pic-hash* 0 *vblanks* 0
        *intc-stat* 0 *intc-mask* #x7FFF *intc-due* 0 *ee-cycles* 1000
        *m3p* 0 *path3-beside* 0 *path3-lead* 0 *dma-busy* 0 *dma-chain-last* 0)
  (setf (d-ctrl) 1 (d-stat) 0 (io-reg #x1000F590) 0 (io-reg #x10003010) 0)
  ;; GS privileged display regs: 320x240 PSMCT32 on circuit 1
  (gs-priv-write *gsm* #x00 #x8021 64)                          ; PMODE: EN1=1, MMOD=1, ALP=80h
  (gs-priv-write *gsm* #x20 0 64)                               ; SMODE2: progressive
  (gs-priv-write *gsm* #x70 (ash 5 9) 64)                       ; DISPFB1: fbp=0, fbw=5 (320px), PSMCT32
  (gs-priv-write *gsm* #x80 (logior (ash 319 32) (ash 239 44)) 64) ; DISPLAY1: 320x240
  (gs-priv-write *gsm* #x1010 #x0000 64)                        ; IMR: unmask SIGNAL + FINISH + VSINT
  nil)

(defun u-gs-dma2-normal (addr qwc)
  (declare (type u32 addr qwc))
  (io-write32 #x1000A010 addr)
  (io-write32 #x1000A020 qwc)
  (io-write32 #x1000A000 #x101)
  nil)

(defun u-gs-dma2-chain (tadr)
  (declare (type u32 tadr))
  (io-write32 #x1000A030 tadr)
  (io-write32 #x1000A020 0)
  (io-write32 #x1000A000 #x105)
  nil)

(defun u-gs-frame1 ()
  "Build and submit Frame 1 across DMA2 normal+chain, VU1 XGKICK, VIF1 DIRECT, MMIO GIF FIFO,
   PATH3 mask, SIGNAL/FINISH/LABEL, and Local->Host readback -> readback hash"
  ;; 1. DMA2 normal mode: GS setup + 8x8 PSMCT32 texture upload at dbp=#x400 + immediate RAM clobber
  (setq *u-at* #x10000)
  (u-a+d-tag 12 0)
  (u-q (ash 5 16) #x4C)                                         ; FRAME_1: fbp=0, fbw=5, PSMCT32
  (u-q (logior 100 (ash 1 32)) #x4E)                            ; ZBUF_1: zmsk=1
  (u-q 0 #x18)                                                  ; XYOFFSET_1: (0,0)
  (u-q (logior (ash 319 16) (ash 239 48)) #x40)                 ; SCISSOR_1: 0..319 x 0..239
  (u-q #x30000 #x47)                                            ; TEST_1: ZTE=1, ZTST=ALWAYS
  (u-q 1 #x1A)                                                  ; PRMODECONT: AC=1
  (u-q 0 #x14)                                                  ; TEX1_1
  (u-q 0 #x08)                                                  ; CLAMP_1
  ;; Upload 8x8 PSMCT32 texture to dbp=#x400, dbw=1
  (u-q (logior (ash #x400 32) (ash 1 48)) #x50)                 ; BITBLTBUF
  (u-q 0 #x51)                                                  ; TRXPOS
  (u-q (logior 8 (ash 8 32)) #x52)                              ; TRXREG 8x8
  (u-q 0 #x53)                                                  ; TRXDIR host->local
  (u-q (logior 16 (ash 1 15) (ash 2 58)) 0)                     ; IMAGE tag: 16 qwords, EOP=1
  (dotimes (i 16)
    (let ((b (* i 4)))
      (declare (type u32 b))
      (u-q (logior (logior #x80000000 (* (+ b 1) #x010305))
                   (ash (the u64 (logior #x80000000 (* (+ b 2) #x020406))) 32))
           (logior (logior #x80000000 (* (+ b 3) #x030507))
                   (ash (the u64 (logior #x80000000 (* (+ b 4) #x040608))) 32)))))
  (u-gs-dma2-normal #x10000 30)
  (u-clobber-ram #x10000 30)

  ;; 2. DMA2 source chain (cnt -> ref -> call -> ret -> end) with PACKED clear sprite + REGLIST triangles
  ;; Subroutine at #x28000: draw 4 Gouraud triangles in REGLIST mode
  (setq *u-at* #x28000)
  (u-dma-tag 6 13 0)                                            ; ret, qwc=13
  ;; REGLIST tag: NLOOP=4, EOP=1, FLG=1, NREG=6 (RGBAQ, XYZ2, RGBAQ, XYZ2, RGBAQ, XYZ2), PRE=1, PRIM=3 (tri+IIP)
  (u-q (logior 4 (ash 1 15) (ash 1 46) (ash #x0B 47) (ash 1 58) (ash 6 60)) #x515151)
  (dotimes (k 4)
    (let ((x0 (* (+ 20 (* k 30)) 16))
          (y0 (* (+ 20 (* k 18)) 16)))
      (declare (type u32 x0 y0))
      (u-q (logior #x802040E0 (* k #x00102000)) (logior x0 (ash (the u64 y0) 16)))
      (u-q (logior #x80E04020 (* k #x00001010)) (logior (+ x0 (* 60 16)) (ash (the u64 (+ y0 (* 10 16))) 16)))
      (u-q (logior #x8040E040 (* k #x00080818)) (logior (+ x0 (* 24 16)) (ash (the u64 (+ y0 (* 52 16))) 16)))))
  ;; Ref payload at #x24000: clear framebuffer 320x240 to dark blue #x80301808
  (setq *u-at* #x24000)
  (u-a+d-tag 4 1)
  (u-q 6 #x00)                                                  ; PRIM: sprite
  (u-q #x80301808 #x01)                                          ; RGBAQ
  (u-q 0 #x05)                                                  ; XYZ2 (0,0)
  (u-q (logior (* 320 16) (ash (the u64 (* 240 16)) 16)) #x05)  ; XYZ2 (320,240)
  ;; Main chain at #x20000
  (setq *u-at* #x20000)
  (u-dma-tag 3 5 #x24000)                                       ; ref clear sprite
  (u-dma-tag 5 0 #x28000)                                       ; call triangles
  (u-dma-tag 7 5 0)                                             ; end: draw flat sprite at (180,20)-(240,80)
  (u-a+d-tag 4 1)
  (u-q 6 #x00)
  (u-q #x8010C0F0 #x01)
  (u-q (logior (* 180 16) (ash (the u64 (* 20 16)) 16)) #x05)
  (u-q (logior (* 240 16) (ash (the u64 (* 80 16)) 16)) #x05)
  (u-gs-dma2-chain #x20000)
  (u-clobber-ram #x20000 16)
  (u-clobber-ram #x24000 8)
  (u-clobber-ram #x28000 16)

  ;; 3. VU1 XGKICK (PATH1) + immediate VU1 data memory clobber: textured sprite from #x400 at (16,120)-(80,184)
  (u-vuq 0 (logior 7 (ash 1 15) (ash 1 60)) #xE)
  (u-vuq 1 (logior #x400 (ash 1 14) (ash 3 26) (ash 3 30) (ash 1 34) (ash 1 35)) #x06) ; TEX0_1 8x8 decal
  (u-vuq 2 (logior 6 (ash 1 4) (ash 1 8)) #x00)                 ; PRIM sprite + TME + FST
  (u-vuq 3 #x80808080 #x01)
  (u-vuq 4 0 #x03)                                              ; UV (0,0)
  (u-vuq 5 (logior (* 16 16) (ash (the u64 (* 120 16)) 16)) #x05)
  (u-vuq 6 (logior (* 8 16) (ash (the u64 (* 8 16)) 16)) #x03)  ; UV (8,8)
  (u-vuq 7 (logior (* 80 16) (ash (the u64 (* 184 16)) 16)) #x05)
  (isa.vu:vu-xgkick *vu1* 0)
  (u-clobber-vu1 8)

  ;; 4. VIF1 DIRECT (PATH2): sprite at (100,120)-(148,168)
  (isa.vu:vif-reset *vif1*)
  (vif-fifo-word 1 0) (vif-fifo-word 1 0) (vif-fifo-word 1 0) (vif-fifo-word 1 #x50000005)
  (vif-fifo-qword 1 (logior 4 (ash 1 15) (ash 1 60)) #xE)
  (vif-fifo-qword 1 6 #x00)
  (vif-fifo-qword 1 #x80F040C0 #x01)
  (vif-fifo-qword 1 (logior (* 100 16) (ash (the u64 (* 120 16)) 16)) #x05)
  (vif-fifo-qword 1 (logior (* 148 16) (ash (the u64 (* 168 16)) 16)) #x05)

  ;; 5. MMIO GIF FIFO (PATH3, #x10006000): sprite at (160,120)-(208,168)
  (io-write128 #x10006000 (logior (logior 4 (ash 1 15) (ash 1 60)) (ash (the u128 #xE) 64)))
  (io-write128 #x10006000 (logior 6 (ash (the u128 #x00) 64)))
  (io-write128 #x10006000 (logior #x8020F060 (ash (the u128 #x01) 64)))
  (io-write128 #x10006000 (logior (logior (* 160 16) (ash (the u64 (* 120 16)) 16)) (ash (the u128 #x05) 64)))
  (io-write128 #x10006000 (logior (logior (* 208 16) (ash (the u64 (* 168 16)) 16)) (ash (the u128 #x05) 64)))

  ;; 6. PATH3 mask test (GIF_MODE bit 0) + SIGNAL / LABEL / FINISH via DMA2
  (io-write32 #x10003010 1)                                     ; M3R=1 mask PATH3
  (setq *u-at* #x30000)
  (u-a+d-tag 3 1)
  (u-q (logior #x12345678 (ash (the u64 #xFFFFFFFF) 32)) #x60)  ; SIGNAL
  (u-q (logior #xABCDEF01 (ash (the u64 #xFFFFFFFF) 32)) #x62)  ; LABEL
  (u-q 0 #x61)                                                  ; FINISH
  (u-gs-dma2-normal #x30000 4)
  (u-check (= (ldb (byte 1 8) (io-read32 #x1000A000)) 1) 11)    ; held while M3R=1
  (io-write32 #x10003010 0)                                     ; unmask -> runs immediately
  (u-clobber-ram #x30000 4)
  (u-check (= (ldb (byte 1 8) (io-read32 #x1000A000)) 0) 12)
  ;; Verify kern-interrupts sees GS SIGNAL/FINISH via *ps2-gs-event-pending* sync!
  (setq *cur* 0 *in-irq* 0 *intc-stat* 0)
  (kern-interrupts)
  (let ((siglbl (ee-gs-read #x1080 8))
        (csr (logand (ee-gs-read #x1000 8) 3))
        (istat0 (bit-at *intc-stat* 0)))
    (declare (type u64 siglbl csr) (type u32 istat0))
    (u-check (= siglbl (logior #x12345678 (ash (the u64 #xABCDEF01) 32))) 13)
    (u-check (= csr 3) 14)
    (u-check (= istat0 1) 15)
    ;; Clear CSR SIGNAL+FINISH
    (gs-priv-write *gsm* #x1000 3 64)

    ;; 7. Local->Host readback (TRXDIR=1) of (16,120) 8x4 PSMCT32 (32 pixels = 16 doublewords = 8 qwords)
    (setq *u-at* #x32000)
    (u-a+d-tag 4 1)
    (u-q (logior 0 (ash 5 16)) #x50)                            ; BITBLTBUF: sbp=0, sbw=5, spsm=PSMCT32
    (u-q (logior 16 (ash 120 16)) #x51)                         ; TRXPOS: ssax=16, ssay=120
    (u-q (logior 8 (ash 4 32)) #x52)                            ; TRXREG: 8x4
    (u-q 1 #x53)                                                ; TRXDIR: local->host
    (u-gs-dma2-normal #x32000 5)
    (u-clobber-ram #x32000 5)
    ;; First 4 doublewords via VIF1 FIFO MMIO read (must drain PS2-GS!)
    (let ((rbh #xCBF29CE484222325))
      (declare (type u64 rbh))
      (dotimes (i 4)
        (setq rbh (u-mix rbh (vif1-fifo-read64))))
      ;; Remaining 6 quadwords via DMA channel 1 (VIF1->RAM, from-memory=0)
      (io-write32 #x10009010 #x38000)
      (io-write32 #x10009020 6)
      (io-write32 #x10009000 #x100)                             ; DIR=0 (to memory), STR=1
      (setq rbh (u-mix rbh (u-hash-ram64 #x38000 6)))
      (u-mix rbh (logior siglbl (ash (the u64 istat0) 63))))))

(defun u-gs-draw-extra (frame-idx)
  "Draw additional animated primitives for frame 2 and frame 3"
  (declare (type u32 frame-idx))
  (setq *u-at* #x40000)
  (u-a+d-tag 12 1)
  (dotimes (k 3)
    (let ((x0 (* (+ 40 (* frame-idx 36) (* k 44)) 16))
          (y0 (* (+ 30 (* frame-idx 28) (* k 22)) 16))
          (col (logior #x80000000 (logand (* (+ (* frame-idx 7) k 1) #x173153) #xFFFFFF))))
      (declare (type u32 x0 y0 col))
      (u-q 6 #x00)
      (u-q col #x01)
      (u-q (logior x0 (ash (the u64 y0) 16)) #x05)
      (u-q (logior (+ x0 (* 36 16)) (ash (the u64 (+ y0 (* 36 16))) 16)) #x05)))
  (u-gs-dma2-normal #x40000 13)
  (u-clobber-ram #x40000 13)
  nil)

(defun u-spu2-setup-voices (kon-p)
  "Populate SPU2 RAM with deterministic looping ADPCM blocks and configure voices on Core 0 and Core 1"
  (declare (type u8 kon-p))
  (let ((ram (spu2-ram *spu2*)))
    (dotimes (i #x100000) (setf (aref ram i) 0))
    ;; Core 0 blocks at #x3000..#x3017 (looping), Core 1 blocks at #x5000..#x5017 (looping)
    (dotimes (blk 3)
      (let ((a0 (+ #x3000 (* blk 8)))
            (a1 (+ #x5000 (* blk 8))))
        (declare (type u32 a0 a1))
        (setf (aref ram a0) (logior (ash (if (= blk 2) 3 (if (= blk 0) 4 0)) 8) (logand (+ blk 1) 3))
              (aref ram a1) (logior (ash (if (= blk 2) 3 (if (= blk 0) 4 0)) 8) (logand (+ blk 2) 3)))
        (dotimes (k 7)
          (setf (aref ram (+ a0 1 k)) (logand (+ #x2345 (* blk #x1111) (* k #x0709)) #xFFFF)
                (aref ram (+ a1 1 k)) (logand (+ #x3456 (* blk #x1317) (* k #x050B)) #xFFFF))))))
  ;; Core 0 & Core 1 master/mix volumes, ATTR (on, unmute, IRQ off)
  (iop-spu2-write16 #x19A #x8000)
  (iop-spu2-write16 #x59A #x8000)
  (iop-spu2-write16 #x188 #x0003) (iop-spu2-write16 #x190 #x0003)
  (iop-spu2-write16 #x588 #x0003) (iop-spu2-write16 #x590 #x0003)
  (iop-spu2-write16 #x760 #x3FFF) (iop-spu2-write16 #x762 #x3FFF)
  (iop-spu2-write16 #x788 #x3FFF) (iop-spu2-write16 #x78A #x3FFF)
  (iop-spu2-write16 #x790 #x7FFF) (iop-spu2-write16 #x792 #x7FFF)
  (iop-spu2-write16 #x7A0 #x3FFF) (iop-spu2-write16 #x7A2 #x3FFF)
  (iop-spu2-write16 #x7B8 #x3FFF) (iop-spu2-write16 #x7BA #x3FFF)
  ;; Core 0 voices 0..1 at #x3000, Core 1 voices 0..1 at #x5000
  (dotimes (v 2)
    (let ((vo (* v 16))
          (sa (* v 12)))
      (declare (type u32 vo sa))
      ;; Core 0
      (iop-spu2-write16 (+ vo 0) #x3800)
      (iop-spu2-write16 (+ vo 2) #x3400)
      (iop-spu2-write16 (+ vo 4) (+ #x1000 (* v #x300)))
      (iop-spu2-write16 (+ vo 6) #x000F)
      (iop-spu2-write16 (+ vo 8) #x0000)
      (iop-spu2-write16 (+ #x1C0 sa) 0)
      (iop-spu2-write16 (+ #x1C2 sa) #x3000)
      ;; Core 1
      (iop-spu2-write16 (+ #x400 vo 0) #x3600)
      (iop-spu2-write16 (+ #x400 vo 2) #x3200)
      (iop-spu2-write16 (+ #x400 vo 4) (+ #x1200 (* v #x280)))
      (iop-spu2-write16 (+ #x400 vo 6) #x000F)
      (iop-spu2-write16 (+ #x400 vo 8) #x0000)
      (iop-spu2-write16 (+ #x5C0 sa) 0)
      (iop-spu2-write16 (+ #x5C2 sa) #x5000)))
  (when (= kon-p 1)
    (iop-spu2-write16 #x1A0 #x0003)                             ; Core 0 KON voices 0..1
    (iop-spu2-write16 #x5A0 #x0003))                            ; Core 1 KON voices 0..1
  nil)

(defun u-run-workload (out)
  "Run the full GS (3 frames) + SPU2 (async bursts + barriers + release + AutoDMA + IRQA) workload -> 16-word digest"
  (declare (type (simple-array u64 (16)) out))
  ;; Reset audio output counters cleanly
  (ps2-spu2-sync)
  (lib:sound-frames-restart)
  (u-setup-gs)

  ;; Frame 1
  (let ((prims0 (isa.gs:gsm-prims *gsm*))
        (pixels0 (isa.gs:gsm-pixels *gsm*))
        (xfers0 (isa.gs:gsm-xfers *gsm*))
        (rbh (u-gs-frame1)))
    (declare (type u64 prims0 pixels0 xfers0 rbh))
    (vblank-start)
    (let ((fh1 (ps2-frame-hash)))
      (declare (type u64 fh1))
      ;; Frame 2
      (u-gs-draw-extra 1)
      (vblank-start)
      (let ((fh2 (ps2-frame-hash)))
        (declare (type u64 fh2))
        ;; Frame 3
        (u-gs-draw-extra 2)
        (vblank-start)
        (let ((fh3 (ps2-frame-hash))
              (prims (- (isa.gs:gsm-prims *gsm*) prims0))
              (pixels (- (isa.gs:gsm-pixels *gsm*) pixels0))
              (xfers (- (isa.gs:gsm-xfers *gsm*) xfers0)))
          (declare (type u64 fh3 prims pixels xfers))
          ;; Mid-stream GIF_CTRL reset barrier
          (u-gs-draw-extra 3)
          (io-write32 #x10003000 1)
          (u-check (ps2-gif-idle-p 3) 16)

          ;; ---- SPU2 workload ----
          (iop-cpu-reset)
          (setq *iop-cycles* 0 *spu2-last* 0)
          (u-spu2-setup-voices 1)
          ;; 6 x 256-sample async bursts via icnt-due (iop-spu2-tick)
          (dotimes (b 6)
            (setq *iop-cycles* (+ *iop-cycles* (* 256 +spu2-cycles+)))
            (icnt-due))
          ;; Mid-stream register read + pitch write + DMA4 write + DMA4 readback of capture RAM
          (let ((env0 (iop-spu2-read16 #x00A)))
            (declare (type u32 env0))
            (iop-spu2-write16 #x004 #x1500)
            (dotimes (k 64) (ram-write16 (+ +iop-flat+ #x40000 (* 2 k)) (logand (+ #x100 k) #xFFFF)))
            (iop-spu2-write16 #x1A8 0) (iop-spu2-write16 #x1AA #x8000)
            (iop-spu2-write16 #x19A #x8020)
            (iop-io-write32 #x1F8010F4 #x00900000)
            (iop-io-write32 #x1F8010C0 #x40000) (iop-io-write32 #x1F8010C4 #x00020010)
            (iop-io-write32 #x1F8010C8 #x01000201)
            (iop-io-write32 #x1F8010F4 #x10900000)
            (iop-spu2-write16 #x19A #x8000)
            ;; DMA4 readback from capture area #x400 -> IOP RAM #x50000
            (iop-spu2-write16 #x1A8 0) (iop-spu2-write16 #x1AA #x0400)
            (iop-spu2-write16 #x19A #x8030)
            (iop-io-write32 #x1F8010C0 #x50000) (iop-io-write32 #x1F8010C4 #x00020010)
            (iop-io-write32 #x1F8010C8 #x01000200)
            (iop-io-write32 #x1F8010F4 #x10900000)
            (iop-spu2-write16 #x19A #x8000)
            ;; 2 more async bursts
            (dotimes (b 2)
              (setq *iop-cycles* (+ *iop-cycles* (* 256 +spu2-cycles+)))
              (icnt-due))
            ;; Key off all voices and advance 6 bursts past silence: must stop without extra silent blocks!
            (iop-spu2-write16 #x1A4 #x0003)
            (iop-spu2-write16 #x5A4 #x0003)
            (dotimes (b 6)
              (setq *iop-cycles* (+ *iop-cycles* (* 256 +spu2-cycles+)))
              (icnt-due))
            (ps2-spu2-sync)
            (let ((dma4-hash (u-hash-iop16 #x50000 64))
                  (spu2-ram-h (u-hash-spu2-ram))
                  (snd-per lib:*sound-periods*)
                  (snd-blk-h (u-hash-sound-block)))
              (declare (type u64 dma4-hash spu2-ram-h snd-per snd-blk-h))

              ;; AutoDMA waiting DMA check (must fall back to sync & complete at 256 samples)
              (dotimes (k 512) (ram-write16 (+ +iop-flat+ #x44000 (* 2 k)) (logand (+ #x2000 k) #xFFFF)))
              (iop-spu2-write16 #x1B0 1)
              (iop-spu2-write16 #x19A #x8020)
              (iop-io-write32 #x1F8010F4 #x00900000)
              (setq *iop-istat* 0)
              (iop-io-write32 #x1F8010C0 #x44000) (iop-io-write32 #x1F8010C4 #x00100010)
              (iop-io-write32 #x1F8010C8 #x01000201)            ; half 0 fills immediately
              (iop-io-write32 #x1F8010F4 #x10900000) (setq *iop-istat* 0)
              (iop-io-write32 #x1F8010C8 #x01000201)            ; half 1 fills immediately
              (iop-io-write32 #x1F8010F4 #x10900000) (setq *iop-istat* 0)
              (iop-io-write32 #x1F8010C8 #x01000201)            ; 3rd waits on half 0
              (u-check (= (iop-io-read32 #x1F8010C8) #x01000201) 17)
              (setq *iop-cycles* (+ *iop-cycles* (* 256 +spu2-cycles+)))
              (icnt-due)
              (let ((adma-state (logior (wrap 64 (iop-io-read32 #x1F8010C8))
                                        (ash (wrap 64 *iop-istat*) 32))))
                (declare (type u64 adma-state))
                (u-check (= (iop-io-read32 #x1F8010C8) #x201) 18)
                (u-check (/= (logand *iop-istat* 8) 0) 19)
                (iop-spu2-write16 #x1B0 0)

                ;; IRQA line 9 exact-sample check (must fall back to sync)
                (iop-cpu-reset)
                (setq *iop-cycles* 0 *spu2-last* 0 *iop-istat* 0)
                (u-spu2-setup-voices 0)
                (iop-spu2-write16 #x19C 0) (iop-spu2-write16 #x19E #x3008) ; IRQA = #x3008
                (iop-spu2-write16 #x19A #x8040)                            ; IRQ enable
                (iop-spu2-write16 #x1A0 #x0001)                            ; KON voice 0 at #x3000
                (setq *iop-cycles* (+ *iop-cycles* (* 28 +spu2-cycles+)))
                (icnt-due)
                (let ((irq9-state (logior (wrap 64 *iop-istat*)
                                          (ash (wrap 64 (iop-spu2-read16 #x7C2)) 16))))
                  (declare (type u64 irq9-state))
                  (u-check (= (logand *iop-istat* #x200) #x200) 20)
                  (u-check (= (iop-spu2-read16 #x7C2) 4) 21)
                  (units-rest)
                  (setf (aref out 0) fh1
                        (aref out 1) fh2
                        (aref out 2) fh3
                        (aref out 3) rbh
                        (aref out 4) prims
                        (aref out 5) pixels
                        (aref out 6) xfers
                        (aref out 7) env0
                        (aref out 8) dma4-hash
                        (aref out 9) spu2-ram-h
                        (aref out 10) snd-per
                        (aref out 11) snd-blk-h
                        (aref out 12) adma-state
                        (aref out 13) irq9-state
                        (aref out 14) (wrap 64 (logand (spu2-mixl *spu2*) #xFFFFFFFF))
                        (aref out 15) (wrap 64 (logand (spu2-mixr *spu2*) #xFFFFFFFF)))))))))))
  nil)

(defun u-compare (code)
  (declare (type u32 code))
  (dotimes (i 16)
    (unless (= (aref *u-ref* i) (aref *u-got* i))
      (host-write-string "MISMATCH mode=") (host-write-udec code)
      (host-write-string " idx=") (host-write-udec i)
      (host-write-string " ref=") (host-write-hex (aref *u-ref* i) 16)
      (host-write-string " got=") (host-write-hex (aref *u-got* i) 16)
      (host-newline)
      (u-fail (+ code i))))
  nil)

(define-entry main "main" ()
  (stage-reset)
  (setq *fmt-verbose* 0 *kern-log* 0)

  ;; 1. Verify unit declarations & CORE:CONCPLAN roles
  (build-case
    (:threads-host
     (u-check (= (sched:os-unit-role 0) +cc-role-compute+) 1)
     (u-check (= (sched:os-unit-role 1) +cc-role-io-wait+) 2)))

  ;; Configure 4-core multi-core table so concplan picks threaded execution even on small CI boxes
  (sched:sched-threads-reset)
  (sched:sched-reset)
  (setf (ccrt-nclusters sched:*sched-conc-table*) 1
        (ccrt-total-cores sched:*sched-conc-table*) 4)
  (sched:sched-conc-set-cluster 0 0 4 4000 15 0)

  (let ((m1-gs 0) (m1-spu2 0) (m1b-gs 0) (m1b-spu2 0))
    (declare (type u8 m1-gs m1-spu2 m1b-gs m1b-spu2))

    ;; Mode 1: 4-core non-deterministic host -> both PS2-GS and PS2-SPU2 on 2 dedicated workers
    (sched:sched-conc-set-deterministic 0)
    (sched:sched-host-set 1)
    (ps2-units-reset)
    (ps2-units-start)
    (setq m1-gs *ps2-gs-thread* m1-spu2 *ps2-spu2-thread*)
    (build-case
      (:threads-host
       (u-check (= (sched:sched-conc-units-default-p) 1) 3)
       (when (= *ps2-gs-thread* 1)
         (u-check (= (aref sched:*unit-worker* 0) 0) 4)
         (u-check (= (aref sched:*unit-host* 0) 1) 5))
       (when (= *ps2-spu2-thread* 1)
         (u-check (= (aref sched:*unit-worker* 1) 1) 6)
         (u-check (= (aref sched:*unit-host* 1) 1) 7)))
      (t
       (u-check (= *ps2-gs-thread* 0) 8)
       (u-check (= *ps2-spu2-thread* 0) 9)))
    (u-run-workload *u-ref*)
    (u-check (/= (aref *u-ref* 0) 0) 30)
    (u-check (/= (aref *u-ref* 1) (aref *u-ref* 0)) 31)
    (u-check (/= (aref *u-ref* 2) (aref *u-ref* 1)) 32)
    (u-check (> (aref *u-ref* 4) 0) 33)
    (u-check (> (aref *u-ref* 5) 0) 34)
    (u-check (> (aref *u-ref* 10) 0) 35)
    (when (= *ps2-gs-thread* 1)
      (u-check (> *ps2-gs-submitted* 80) 36)
      (u-check (= *ps2-gs-submitted* *ps2-gs-completed*) 37)
      (u-check (> *ps2-gs-syncs* 0) 38)
      (u-check (> *ps2-gs-enqueues* 0) 39))
    (when (= *ps2-spu2-thread* 1)
      (u-check (>= *ps2-spu2-submitted* 8) 40)
      (u-check (= *ps2-spu2-submitted* *ps2-spu2-completed*) 41)
      (u-check (> *ps2-spu2-syncs* 0) 42))

    ;; Mode 1b: 2-thread host -> both PS2-GS and PS2-SPU2 pack onto 1 shared worker (worker 0)
    (setf (ccrt-nclusters sched:*sched-conc-table*) 1
          (ccrt-total-cores sched:*sched-conc-table*) 2)
    (sched:sched-conc-set-cluster 0 0 2 3200 3 0)
    (ps2-units-reset)
    (ps2-units-start)
    (setq m1b-gs *ps2-gs-thread* m1b-spu2 *ps2-spu2-thread*)
    (build-case
      (:threads-host
       (u-check (= (sched:sched-conc-unit-worker-budget) 1) 50)
       (when (and (= m1-gs 1) (= m1-spu2 1))
         (u-check (= *ps2-gs-thread* 1) 51)
         (u-check (= *ps2-spu2-thread* 1) 52)
         (u-check (= (aref sched:*unit-worker* 0) 0) 53)
         (u-check (= (aref sched:*unit-worker* 1) 0) 54)
         (u-check (= (logand sched:*unit-shared-mask* 1) 1) 55))))
    (u-run-workload *u-got*)
    (u-compare 100)

    ;; Restore 4-core table for remaining checks
    (setf (ccrt-nclusters sched:*sched-conc-table*) 1
          (ccrt-total-cores sched:*sched-conc-table*) 4)
    (sched:sched-conc-set-cluster 0 0 4 4000 15 0)

    ;; Mode 0: --deterministic -> both PS2-GS and PS2-SPU2 stay inline
    (sched:sched-conc-set-deterministic 1)
    (sched:sched-host-set 0)
    (ps2-units-reset)
    (ps2-units-start)
    (u-check (= (sched:sched-conc-units-default-p) 0) 60)
    (u-check (= *ps2-gs-thread* 0) 61)
    (u-check (= *ps2-spu2-thread* 0) 62)
    (u-run-workload *u-got*)
    (u-compare 200)

    ;; Mode 3: 1-core host -> CORE:CONCPLAN keeps both units inline
    (sched:sched-conc-set-deterministic 0)
    (sched:sched-host-set 1)
    (setf (ccrt-nclusters sched:*sched-conc-table*) 1
          (ccrt-total-cores sched:*sched-conc-table*) 1)
    (sched:sched-conc-set-cluster 0 0 1 3200 1 0)
    (ps2-units-reset)
    (ps2-units-start)
    (u-check (= (sched:sched-conc-units-default-p) 0) 70)
    (u-check (= *ps2-gs-thread* 0) 71)
    (u-check (= *ps2-spu2-thread* 0) 72)
    (u-run-workload *u-got*)
    (u-compare 300)

    ;; Cleanly park worker threads before process exit (lower_ps2_units)
    (build-case
      (:threads-host
       (when (or (= (aref sched:*unit-host* 0) 1)
                 (= (aref sched:*unit-host* 1) 1))
         (sched:sched-lock-enter sched::+sched-lc-loop+)
         (setq sched:*sched-stop* sched:sched-stop-exit)
         (sched:sched-lock-broadcast)
         (dotimes (u 2)
           (when (= (aref sched:*unit-host* u) 1)
             (loop while (= (aref sched:*unit-parked* u) 0) do
               (sched:sched-lock-wait sched:thread-max 1000 sched::+sched-lc-loop+))))
         (sched:sched-lock-leave))))

    (host-write-string "ps2_units: m1=") (host-write-udec m1-gs)
    (host-write-string ",") (host-write-udec m1-spu2)
    (host-write-string " m1b=") (host-write-udec m1b-gs)
    (host-write-string ",") (host-write-udec m1b-spu2)
    (host-write-string " prims=") (host-write-udec (aref *u-ref* 4))
    (host-write-string " pixels=") (host-write-udec (aref *u-ref* 5))
    (host-write-string " periods=") (host-write-udec (aref *u-ref* 10))
    (host-write-string " fh=") (host-write-hex (aref *u-ref* 0) 16)
    (host-write-string ",") (host-write-hex (aref *u-ref* 1) 16)
    (host-write-string ",") (host-write-hex (aref *u-ref* 2) 16)
    (host-write-string " PASS")
    (host-newline))
  nil)

(main)
