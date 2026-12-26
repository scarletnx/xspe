;;;; io.lisp - NeXT System ASIC, INT, SCR1/SCR2, RTC, SCC, SCSI, FDC, MO, Ethernet & KMS.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Described from [NEXTHW], [MAME] (src/mame/next/next.cpp), [Z8530],
;;;; [NCR53C9X], and [82077AA] *(unverified)*:
;;;;   02006000h        Brightness / Sound / Video control
;;;;   02007000h/7800h  INT_STATUS / INT_MASK (7-level 68k IPL arbiter)
;;;;   0200C000h/D000h  SCR1 / SCR2 (board ID, softints, ROM overlay, RTC SPI, DSP reset)
;;;;   0200E000h..E01Fh Soundbox / KMS (Keyboard/Mouse serial bus)
;;;;   02010000h..101Fh Fujitsu MB8795 Ethernet (TX/RX status, mask, mode, MAC)
;;;;   02012000h..121Fh Canon Magneto-Optical (MO) disk controller
;;;;   02014000h..1402F NCR 53C90 SCSI (reusing :dev.storage.scsi) + SCSI DMA CSR
;;;;   02014100h..1410F Intel 82077AA Floppy (reusing :dev.storage.fdc)
;;;;   02016000h..1600F Hardclock 16-bit timer & CSR
;;;;   02018000h..1800F Zilog Z8530 SCC (reusing :dev.io.z8530)
;;;;   0201A000h..1A00F Microsecond Event Counter
;;;;   0201C000h..1C0FF NeXTstation Color Video CSR / Bt463 RAMDAC

(in-package :sys.next)

(declaim (type z8530 *next-scc*)
         (type esp53c9x *next-scsi*)
         (type fdc *next-fdc*)
         (type blk *next-scsi-blk* *next-fdc-blk*)
         (type u32 *next-scr1* *next-scr2* *next-int-stat* *next-int-mask*
               *next-bright* *next-tmr-latch* *next-tmr-cnt* *next-tmr-csr*
               *next-scsi-csr* *kms-csr* *kms-data* *kms-mon*)
         (type u8 *next-rom-ovl* *scsi-attached* *fdc-attached*
               *rtc-phase* *rtc-bit* *rtc-cmd* *rtc-val* *rtc-out* *rtc-last-clk*
               *enet-txstat* *enet-txmask* *enet-rxstat* *enet-rxmask*
               *enet-txmode* *enet-rxmode* *mo-csr* *mo-ctrl*)
         (type u64 *next-tx-chars*)
         (type (simple-array u8 (64)) *rtc-ram*)
         (type (simple-array u8 (6)) *enet-mac*)
         (type (simple-array u8 (16)) *mo-regs*))

(defparameter *next-scc* (make-z8530))
(defparameter *next-scsi* (make-esp53c9x))
(defparameter *next-fdc* (make-fdc))
(defparameter *next-scsi-blk* (make-blk))
(defparameter *next-fdc-blk* (make-blk))

(defparameter *next-scr1* #x00011002)
(defparameter *next-scr2* 0)
(defparameter *next-int-stat* 0)
(defparameter *next-int-mask* 0)
(defparameter *next-bright* #x3D)
(defparameter *next-tmr-latch* 0)
(defparameter *next-tmr-cnt* 0)
(defparameter *next-tmr-csr* 0)
(defparameter *next-scsi-csr* 0)
(defparameter *kms-csr* 0)
(defparameter *kms-data* 0)
(defparameter *kms-mon* 0)
(defparameter *next-rom-ovl* 1)
(defparameter *scsi-attached* 0)
(defparameter *fdc-attached* 0)
(defparameter *next-tx-chars* 0)

;; Serial RTC state (MC68HC68T1 for 68030, MCS1850 for 68040)
(defparameter *rtc-ram* (make-array 64 :element-type 'u8 :initial-element 0))
(defparameter *rtc-phase* 0)            ; 0: cmd byte, 1: data byte
(defparameter *rtc-bit* 0)
(defparameter *rtc-cmd* 0)
(defparameter *rtc-val* 0)
(defparameter *rtc-out* 0)
(defparameter *rtc-last-clk* 0)

;; MB8795 Ethernet registers (02010000h)
(defparameter *enet-txstat* #x80)       ; TX_READY
(defparameter *enet-txmask* 0)
(defparameter *enet-rxstat* 0)
(defparameter *enet-rxmask* 0)
(defparameter *enet-txmode* 0)
(defparameter *enet-rxmode* 0)
(defparameter *enet-mac* (make-array 6 :element-type 'u8 :initial-contents '(#x00 #x00 #x0F #x01 #x02 #x03)))

;; Canon Magneto-Optical drive registers (02012000h)
(defparameter *mo-csr* 0)
(defparameter *mo-ctrl* 0)
(defparameter *mo-regs* (make-array 16 :element-type 'u8 :initial-element 0))

(defun rtc-init-nvram ()
  "Populate 32-byte NeXT RTC NVRAM with valid default boot config and 16-bit checksum."
  (dotimes (i 64) (setf (aref *rtc-ram* i) 0))
  ;; Default NeXT boot command 'sd' (SCSI disk) + valid checksum in bytes 30..31 [MAME] *(unverified)*
  (setf (aref *rtc-ram* 0)  #x94
        (aref *rtc-ram* 1)  #x0F
        (aref *rtc-ram* 2)  #x40
        (aref *rtc-ram* 3)  #x00
        (aref *rtc-ram* 14) #x73        ; 's'
        (aref *rtc-ram* 15) #x64)       ; 'd'
  ;; Compute 1's complement 16-bit checksum over words 0..14 into bytes 30..31
  (let ((sum 0))
    (declare (type u32 sum))
    (dotimes (w 15)
      (setq sum (+ sum (logior (ash (aref *rtc-ram* (* w 2)) 8)
                               (aref *rtc-ram* (+ (* w 2) 1)))))
      (when (> sum #xFFFF)
        (setq sum (+ (logand sum #xFFFF) 1))))
    (let ((chk (logxor (logand sum #xFFFF) #xFFFF)))
      (declare (type u16 chk))
      (setf (aref *rtc-ram* 30) (ldb (byte 8 8) chk)
            (aref *rtc-ram* 31) (ldb (byte 8 0) chk))))
  nil)

(defun next-connect-floppy ()
  ;; 80 tracks per side, 512-byte sectors on DD, HD and ED media.
  (let ((size (blk-bytes *next-fdc-blk*)))
    (declare (type u64 size))
    (fdc-attach *next-fdc* 0 *next-fdc-blk* 80 2
                (cond ((= size 737280) 9) ((= size 2949120) 36) (t 18)))))

(defun next-io-reset ()
  (setq *next-scr1* (with-machine-model (next) (model-value :scr1-id))
        *next-scr2* 0 *next-int-stat* 0 *next-int-mask* 0
        *next-bright* #x3D *next-tmr-latch* 0 *next-tmr-cnt* 0 *next-tmr-csr* 0
        *next-scsi-csr* 0 *kms-csr* 0 *kms-data* 0 *kms-mon* 0
        *next-rom-ovl* 1 *next-tx-chars* 0
        *rtc-phase* 0 *rtc-bit* 0 *rtc-cmd* 0 *rtc-val* 0 *rtc-out* 0 *rtc-last-clk* 0
        *enet-txstat* #x80 *enet-txmask* 0 *enet-rxstat* 0 *enet-rxmask* 0
        *enet-txmode* 0 *enet-rxmode* 0 *mo-csr* 0 *mo-ctrl* 0)
  (dotimes (i 16) (setf (aref *mo-regs* i) 0))
  (rtc-init-nvram)
  (z8530-reset *next-scc*)
  (esp53c9x-reset *next-scsi*)
  (fdc-reset *next-fdc*)
  (when (= *scsi-attached* 1)
    (esp53c9x-attach *next-scsi* 0 *next-scsi-blk* 512 0))
  (when (= *fdc-attached* 1)
    (next-connect-floppy))
  (setf (m68k-irq *cpu*) 0 (m68k-ivec *cpu*) +ivec-autovector+)
  nil)

;;; ---- Interrupt Priority Encoder (02007000h / 02007800h) --------------------

(defun next-irq-update ()
  "Map active (INT_STATUS & INT_MASK) bits to 68k autovector IPL 0..7 [NEXTHW] *(unverified)*."
  (let ((active (logand *next-int-stat* *next-int-mask*))
        (lvl 0))
    (declare (type u32 active) (type u8 lvl))
    (cond
      ((/= (logand active #x80000000) 0) (setq lvl 7))
      ((/= (logand active #x3FFF0000) 0) (setq lvl 6))
      ((/= (logand active #x0000C000) 0) (setq lvl 5))
      ((/= (logand active #x08000000) 0) (setq lvl 4))
      ((/= (logand active #x00003FFC) 0) (setq lvl 3))
      ((/= (logand active #x00000002) 0) (setq lvl 2))
      ((/= (logand active #x00000001) 0) (setq lvl 1))
      (t (setq lvl 0)))
    (setf (m68k-irq *cpu*) lvl
          (m68k-ivec *cpu*) +ivec-autovector+))
  nil)

(defun next-irq-raise (bit)
  (declare (type u8 bit))
  (setq *next-int-stat* (logior *next-int-stat* (ash 1 bit)))
  (next-irq-update)
  nil)

(defun next-irq-clear (bit)
  (declare (type u8 bit))
  (setq *next-int-stat* (logandc2 *next-int-stat* (ash 1 bit)))
  (next-irq-update)
  nil)

;;; ---- Serial Bit-Banged RTC (MC68HC68T1 / MCS1850 via SCR2) -----------------

(defun rtc-step-spi (scr2)
  "Handle NeXT SCR2 RTC SPI pins: bit 8 RTCE, bit 9 RTCLK, bit 10 RTDATA [MAME] *(unverified)*."
  (declare (type u32 scr2))
  (let ((ce  (if (logbitp 8 scr2) 1 0))
        (clk (if (logbitp 9 scr2) 1 0))
        (din (if (logbitp 10 scr2) 1 0)))
    (declare (type u8 ce clk din))
    (if (= ce 0)
        (setq *rtc-phase* 0 *rtc-bit* 0 *rtc-cmd* 0 *rtc-val* 0)
        (when (and (= clk 0) (= *rtc-last-clk* 1)) ; Falling clock edge shifts bit
          (if (= *rtc-phase* 0)
              (progn
                (setq *rtc-cmd* (logior (logand (ash *rtc-cmd* 1) #xFE) din)
                      *rtc-bit* (+ *rtc-bit* 1))
                (when (= *rtc-bit* 8)
                  (setq *rtc-phase* 1 *rtc-bit* 0
                        *rtc-val* (aref *rtc-ram* (logand *rtc-cmd* #x3F))
                        *rtc-out* (ldb (byte 1 7) *rtc-val*))))
              (if (logbitp 7 *rtc-cmd*)
                  ;; Write to RTC register / NVRAM
                  (progn
                    (setq *rtc-val* (logior (logand (ash *rtc-val* 1) #xFE) din)
                          *rtc-bit* (+ *rtc-bit* 1))
                    (when (= *rtc-bit* 8)
                      (setf (aref *rtc-ram* (logand *rtc-cmd* #x3F)) *rtc-val*)
                      (setq *rtc-bit* 0 *rtc-cmd* (logior #x80 (logand (+ *rtc-cmd* 1) #x3F)))))
                  ;; Read from RTC register / NVRAM
                  (progn
                    (setq *rtc-bit* (+ *rtc-bit* 1))
                    (if (= *rtc-bit* 8)
                        (setq *rtc-bit* 0
                              *rtc-cmd* (logand (+ *rtc-cmd* 1) #x3F)
                              *rtc-val* (aref *rtc-ram* *rtc-cmd*)
                              *rtc-out* (ldb (byte 1 7) *rtc-val*))
                        (setq *rtc-out* (ldb (byte 1 (- 7 *rtc-bit*)) *rtc-val*))))))))
    (setq *rtc-last-clk* clk))
  nil)

;;; ---- Z8530 SCC Console Drain & Block Media Attach --------------------------

(defun next-drain-scc ()
  (loop
    (let ((b (z8530-take-tx *next-scc* +z8530-ch-a+)))
      (declare (type u32 b))
      (when (= b 0) (return))
      (host-write-char (logand b #xFF))
      (setq *next-tx-chars* (wrap 64 (+ *next-tx-chars* 1)))))
  (loop
    (let ((b (z8530-take-tx *next-scc* +z8530-ch-b+)))
      (declare (type u32 b))
      (when (= b 0) (return))
      (host-write-char (logand b #xFF))
      (setq *next-tx-chars* (wrap 64 (+ *next-tx-chars* 1)))))
  nil)

(defun next-attach-disk (arg)
  "Attach SCSI disk image at CLI argument ARG to NCR 53C90 target ID 0."
  (declare (type u32 arg))
  (let* ((p (stage-alloc 4096))
         (n (host-arg arg p 4096)))
    (declare (type u32 p) (type s64 n))
    (when (<= n 0) (return-from next-attach-disk fmt-e-io))
    (let ((r (blk-open *next-scsi-blk* p (wrap 32 n) 512)))
      (declare (type s32 r))
      (when (= r 0) (say 0 "next: cannot open SCSI disk") (return-from next-attach-disk fmt-e-io))
      (setq *scsi-attached* 1)
      (esp53c9x-attach *next-scsi* 0 *next-scsi-blk* 512 0)
      fmt-ok)))

(defun next-attach-floppy (arg)
  "Attach floppy disk image at CLI argument ARG to Intel 82077AA drive 0."
  (declare (type u32 arg))
  (let* ((p (stage-alloc 4096))
         (n (host-arg arg p 4096)))
    (declare (type u32 p) (type s64 n))
    (when (<= n 0) (return-from next-attach-floppy fmt-e-io))
    (let ((r (blk-open *next-fdc-blk* p (wrap 32 n) 512)))
      (declare (type s32 r))
      (when (= r 0) (say 0 "next: cannot open floppy image") (return-from next-attach-floppy fmt-e-io))
      (setq *fdc-attached* 1)
      (next-connect-floppy)
      fmt-ok)))

;;; ---- Periodic Ticking (Hardclock, Sound DMA, KMS Keyboard/Mouse) -----------

(defun next-tick-line ()
  "Advance Hardclock timer (~17 usec per scanline) and Sound Out 44.1 kHz DMA."
  (dma-tick-sound)
  (when (and (logbitp 7 *next-tmr-csr*) (> *next-tmr-latch* 0))
    (if (<= *next-tmr-cnt* 17)
        (progn
          (setq *next-tmr-cnt* *next-tmr-latch*
                *next-tmr-csr* (logior *next-tmr-csr* #x80000000))
          (next-irq-raise +irq-timer+))
        (setq *next-tmr-cnt* (- *next-tmr-cnt* 17))))
  nil)

(defun next-tick-frame ()
  "Poll host keyboard/pointer into NeXT KMS registers and raise VBlank IRQ."
  (let ((kev (host-key-event)))
    (declare (type u32 kev))
    (when (/= kev 0)
      (let ((code (logand kev #x7F))
            (up   (if (logbitp 16 kev) 0 #x80))
            (mods (ldb (byte 8 24) kev)))
        (declare (type u8 code up mods))
        (setq *kms-data* (logior #x10000000 (ash mods 8) up code)
              *kms-csr*  (logior *kms-csr* #x00010000))
        (next-irq-raise +irq-kms+))))
  (next-irq-raise +irq-video+)
  nil)

;;; ---- Unified NeXT I/O Space (02000000h..0201FFFFh) -------------------------

(defun next-io-read (off bytes)
  (declare (type u32 off bytes))
  (cond
    ;; 12-channel DMA CSRs (02000000h..020001FFh)
    ((< off #x00200) (dma-csr-read off))
    ;; 12-channel DMA Pointers (02004000h..0200421Fh)
    ((and (>= off #x04000) (< off #x04220)) (dma-ptr-read (- off #x04000)))
    ;; Brightness / Soundbox misc
    ((= off #x06000) *next-bright*)
    ;; INT_STATUS / INT_MASK
    ((= off #x07000) *next-int-stat*)
    ((= off #x07800) *next-int-mask*)
    ;; Motorola DSP56001 Host Interface (02008000h..0200800Fh)
    ((and (>= off #x08000) (< off #x08010)) (dsp-read (- off #x08000)))
    ;; SCR1 / SCR2 (with RTC serial output on SCR2 bit 10)
    ((= off #x0C000) *next-scr1*)
    ((= off #x0D000) (dpb *rtc-out* (byte 1 10) *next-scr2*))
    ;; Soundbox / KMS (0200E000h..0200E00Fh)
    ((= off #x0E000) *kms-csr*)
    ((= off #x0E004) (prog1 *kms-data*
                       (setq *kms-csr* (logandc2 *kms-csr* #x00010000))
                       (next-irq-clear +irq-kms+)))
    ((= off #x0E008) *kms-mon*)
    ;; Fujitsu MB8795 Ethernet (02010000h..0201000Fh)
    ((and (>= off #x10000) (< off #x10010))
     (let ((r (- off #x10000)))
       (case r
         (0 *enet-txstat*) (1 *enet-txmask*) (2 *enet-rxstat*) (3 *enet-rxmask*)
         (4 *enet-txmode*) (5 *enet-rxmode*)
         ((8 9 10 11 12 13) (aref *enet-mac* (- r 8)))
         (t 0))))
    ;; Canon Magneto-Optical (MO) Controller (02012000h..0201200Fh)
    ((and (>= off #x12000) (< off #x12010))
     (aref *mo-regs* (- off #x12000)))
    ;; NCR 53C90 SCSI (02014000h..0201400Fh) + SCSI DMA CSR (02014020h)
    ((and (>= off #x14000) (< off #x14010))
     (esp53c9x-read *next-scsi* (- off #x14000)))
    ((= off #x14020) *next-scsi-csr*)
    ;; Intel 82077AA Floppy (02014100h..02014107h)
    ((and (>= off #x14100) (< off #x14108))
     (fdc-read *next-fdc* (- off #x14100)))
    ;; Hardclock 16-bit Timer (02016000h..02016007h)
    ((= off #x16000) (ldb (byte 16 0) *next-tmr-cnt*))
    ((= off #x16004) *next-tmr-csr*)
    ;; Zilog Z8530 SCC (02018000h..02018003h)
    ((and (>= off #x18000) (< off #x18004))
     (z8530-read *next-scc* (- off #x18000)))
    ;; Microsecond Event Counter (0201A000h..0201A003h)
    ((and (>= off #x1A000) (< off #x1A004))
     (let ((us (wrap 32 (next-clock-usec))))
       (declare (type u32 us))
       (case bytes
         (1 (ldb (byte 8 (* (- 3 (- off #x1A000)) 8)) us))
         (2 (ldb (byte 16 (* (- 2 (logand (- off #x1A000) 2)) 8)) us))
         (t us))))
    ;; NeXTstation Color Video CSR / Bt463 RAMDAC (0201C000h..0201C0FFh)
    ((and (>= off #x1C000) (< off #x1C100))
     (video-ctrl-read (- off #x1C000)))
    (t 0)))

(defun next-io-write (off bytes val)
  (declare (type u32 off bytes val) (ignorable bytes))
  (cond
    ((< off #x00200) (dma-csr-write off val))
    ((and (>= off #x04000) (< off #x04220)) (dma-ptr-write (- off #x04000) val))
    ((= off #x06000) (setq *next-bright* (logand val #xFF)))
    ((= off #x07800) (setq *next-int-mask* val) (next-irq-update))
    ((and (>= off #x08000) (< off #x08010)) (dsp-write (- off #x08000) (wrap 8 val)))
    ((= off #x0D000)
     (setq *next-scr2* val)
     (when (logbitp 0 val) (setq *next-rom-ovl* 0))
     ;; Softint 0 (bit 2) & Softint 1 (bit 3)
     (if (logbitp 2 val) (next-irq-raise +irq-softint0+) (next-irq-clear +irq-softint0+))
     (if (logbitp 3 val) (next-irq-raise +irq-softint1+) (next-irq-clear +irq-softint1+))
     ;; DSP reset bit (bit 16 cleared = reset)
     (when (not (logbitp 16 val)) (dsp-reset))
     (rtc-step-spi val))
    ((= off #x0E000) (setq *kms-csr* val))
    ((= off #x0E008) (setq *kms-mon* val))
    ((and (>= off #x10000) (< off #x10010))
     (let ((r (- off #x10000)) (b (wrap 8 val)))
       (case r
         (0 (setq *enet-txstat* (logior #x80 (logandc2 *enet-txstat* b)))
            (next-irq-clear +irq-enet-tx+))
         (1 (setq *enet-txmask* b))
         (2 (setq *enet-rxstat* (logandc2 *enet-rxstat* b))
            (next-irq-clear +irq-enet-rx+))
         (3 (setq *enet-rxmask* b))
         (4 (setq *enet-txmode* b))
         (5 (setq *enet-rxmode* b))
         (6 (when (logbitp 7 b) (setq *enet-txstat* #x80 *enet-rxstat* 0)))
         ((8 9 10 11 12 13) (setf (aref *enet-mac* (- r 8)) b))
         (t nil))))
    ((and (>= off #x12000) (< off #x12010))
     (setf (aref *mo-regs* (- off #x12000)) (wrap 8 val)))
    ((and (>= off #x14000) (< off #x14010))
     (esp53c9x-write *next-scsi* (- off #x14000) (wrap 8 val))
     (when (/= (dev-irq *next-scsi*) 0)
       (next-irq-raise +irq-scsi+)))
    ((= off #x14020) (setq *next-scsi-csr* val))
    ((and (>= off #x14100) (< off #x14108))
     (fdc-write *next-fdc* (- off #x14100) (wrap 8 val))
     (when (/= (dev-irq *next-fdc*) 0)
       (next-irq-raise +irq-disk+)))
    ((= off #x16000) (setq *next-tmr-latch* (logand val #xFFFF) *next-tmr-cnt* (logand val #xFFFF)))
    ((= off #x16004)
     (setq *next-tmr-csr* val)
     (when (logbitp 7 val) (next-irq-clear +irq-timer+)))
    ((and (>= off #x18000) (< off #x18004))
     (z8530-write *next-scc* (- off #x18000) (wrap 8 val))
     (next-drain-scc)
     (when (/= (dev-irq *next-scc*) 0)
       (next-irq-raise +irq-scc+)))
    ((and (>= off #x1C000) (< off #x1C100))
     (video-ctrl-write (- off #x1C000) val))
    (t nil))
  nil)
