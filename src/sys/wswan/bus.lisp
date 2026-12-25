;;;; bus.lisp - WonderSwan 20-bit memory bus, I/O ports 00h-FFh, GDMA/SDMA, timers, IRQs & i386 hooks.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts [MAME src/mame/bandai/wswan.cpp]:
;;;;   - 20-bit physical space (00000h-FFFFFh):
;;;;       00000h-0FFFFh : 16 KiB (WS, 90h open bus above 3FFFh) / 64 KiB (WSC) internal RAM
;;;;       10000h-1FFFFh : Cartridge SRAM bank (BANK_RAM, C1h)
;;;;       20000h-2FFFFh : Cartridge ROM Bank 0 (BANK_ROM0, C2h)
;;;;       30000h-3FFFFh : Cartridge ROM Bank 1 (BANK_ROM1, C3h)
;;;;       40000h-FFFFFh : Linear ROM Bank (BANK_ROM2, C0h; top 768 KiB of selected 1 MiB bank)
;;;;   - I/O ports 00h-FFh: ASWAN/SPHINX PPU, GDMA/SDMA, Sound/HyperVoice, Timers, IRQs, Keypad, EEPROM, Cart.

(in-package :sys.wswan)

;;; ---- System, Timers, IRQs, Keypad, GDMA & SDMA State -------------------------------------------

(declaim (type u8 *sys-ctrl1* *tmr-ctrl* *int-base* *int-enable* *int-status*
               *ser-data* *ser-status* *keypad-sel* *nmi-ctrl*
               *dma-ctrl* *sdma-ctrl*
               *pad-y* *pad-x* *pad-btn*)
         (type u16 *hbl-pre* *vbl-pre* *hbl-cnt* *vbl-cnt* *dma-dst* *dma-len*)
         (type u32 *dma-src* *sdma-src* *sdma-len* *sdma-acc*))

(defparameter *sys-ctrl1* 0)
(defparameter *tmr-ctrl* 0)
(defparameter *hbl-pre* 0)
(defparameter *vbl-pre* 0)
(defparameter *hbl-cnt* 0)
(defparameter *vbl-cnt* 0)
(defparameter *int-base* 0)
(defparameter *int-enable* 0)
(defparameter *int-status* 0)
(defparameter *ser-data* 0)
(defparameter *ser-status* #x04)        ; TX empty ready
(defparameter *keypad-sel* 0)
(defparameter *nmi-ctrl* 0)
(defparameter *dma-src* 0)
(defparameter *dma-dst* 0)
(defparameter *dma-len* 0)
(defparameter *dma-ctrl* 0)
(defparameter *sdma-src* 0)
(defparameter *sdma-len* 0)
(defparameter *sdma-ctrl* 0)
(defparameter *sdma-acc* 0)
(defparameter *pad-y* 0)                ; bits 0..3 = Y1..Y4 (active-high in keypad readback)
(defparameter *pad-x* 0)                ; bits 0..3 = X1..X4
(defparameter *pad-btn* 0)              ; bit 1=Start, 2=A, 3=B

(defun bus-reset ()
  (setq *sys-ctrl1* (logior #x01 (ash (machine-model-value wswan :color) 1))
        *tmr-ctrl* 0 *hbl-pre* 0 *vbl-pre* 0 *hbl-cnt* 0 *vbl-cnt* 0
        *int-base* 0 *int-enable* 0 *int-status* 0
        *ser-data* 0 *ser-status* #x04 *keypad-sel* 0 *nmi-ctrl* 0
        *dma-src* 0 *dma-dst* 0 *dma-len* 0 *dma-ctrl* 0
        *sdma-src* 0 *sdma-len* 0 *sdma-ctrl* 0 *sdma-acc* 0
        *pad-y* 0 *pad-x* 0 *pad-btn* 0)
  nil)

(defun wswan-raise-irq (bit)
  "Raise WonderSwan IRQ BIT (0..7): 0=TX,1=Key,2=Cart,3=RX,4=LineCmp,5=VBlTmr,6=VBlank,7=HBlTmr."
  (declare (type u8 bit))
  (setq *int-status* (logior *int-status* (wrap 8 (ash 1 (logand bit 7)))))
  nil)

(defun wswan-pending-irq-vec ()
  "Return highest-priority pending enabled IRQ vector (0..255), or #xFFFF if none."
  (let ((pend (logand *int-status* *int-enable*)))
    (declare (type u8 pend))
    (if (= pend 0)
        #xFFFF
        (let ((vec #xFFFF))
          (declare (type u16 vec))
          (dotimes (i 8)
            (when (logbitp (- 7 i) pend)
              (setq vec (logior (logand *int-base* #xF8) (- 7 i)))
              (return)))
          vec))))

(defun wswan-pad-set (mask)
  "Map abstract host pad MASK to WonderSwan X1-X4/Y1-Y4/Start/A/B matrix."
  (declare (type u16 mask))
  (let ((x 0) (y 0) (b 0))
    (declare (type u8 x y b))
    ;; X1=Up(4), X2=Right(7), X3=Down(5), X4=Left(6)
    (when (logbitp 4 mask) (setq x (logior x #x01)))
    (when (logbitp 7 mask) (setq x (logior x #x02)))
    (when (logbitp 5 mask) (setq x (logior x #x04)))
    (when (logbitp 6 mask) (setq x (logior x #x08)))
    ;; Y1..Y4 from shoulder/face aux if pressed
    (when (logbitp 2 mask) (setq y (logior y #x01)))
    (when (logbitp 3 mask) (setq y (logior y #x02)))
    ;; Start(8), A(0), B(1)
    (when (logbitp 8 mask) (setq b (logior b #x02)))
    (when (logbitp 0 mask) (setq b (logior b #x04)))
    (when (logbitp 1 mask) (setq b (logior b #x08)))
    (when (and (or (/= x *pad-x*) (/= y *pad-y*) (/= b *pad-btn*))
               (or (/= x 0) (/= y 0) (/= b 0)))
      (wswan-raise-irq 1))
    (setq *pad-x* x *pad-y* y *pad-btn* b))
  nil)

;;; ---- 20-Bit Physical Memory Map (00000h-FFFFFh) ------------------------------------------------

(defun wswan-phys-read8 (pa)
  (declare (type u32 pa))
  (let* ((a (logand pa #xFFFFF))
         (seg (ash a -16))
         (off (logand a #xFFFF)))
    (declare (type u32 a seg off))
    (cond
      ((= seg 0)
       (if (< off (machine-model-value wswan :ram-size))
           (mem-read 8 (+ +iram+ off))
           #x90))
      ((= seg 1) (cart-sram-read8 off))
      ((= seg 2) (cart-rom-read8 *bank-rom0* off))
      ((= seg 3) (cart-rom-read8 *bank-rom1* off))
      (t
       ;; Segments 4..F map top 12 * 64 KiB of the 1 MiB bank selected by BANK_ROM2
       (let ((b64 (+ (ash *bank-rom2* 4) seg)))
         (declare (type u32 b64))
         (cart-rom-read8 b64 off))))))

(defun wswan-phys-write8 (pa v)
  (declare (type u32 pa) (type u8 v))
  (let* ((a (logand pa #xFFFFF))
         (seg (ash a -16))
         (off (logand a #xFFFF)))
    (declare (type u32 a seg off))
    (cond
      ((= seg 0)
       (when (< off (machine-model-value wswan :ram-size))
         (mem-write 8 (+ +iram+ off) v)))
      ((= seg 1) (cart-sram-write8 off v))
      (t nil)))
  nil)

(defun wswan-phys-read (pa size)
  (declare (type u64 pa) (type u32 size))
  (let ((v 0) (base (wrap 32 pa)))
    (declare (type u32 v base))
    (dotimes (k size v)
      (setq v (logior v (ash (wswan-phys-read8 (+ base k)) (* k 8)))))))

(defun wswan-phys-write (pa size v)
  (declare (type u64 pa) (type u32 size v))
  (let ((base (wrap 32 pa)))
    (declare (type u32 base))
    (dotimes (k size)
      (wswan-phys-write8 (+ base k) (wrap 8 (ash v (- (* k 8)))))))
  nil)

;;; ---- WSC GDMA & Sound DMA (Ports 40h-53h) ------------------------------------------------------

(defun wswan-gdma-run ()
  "Execute WonderSwan Color General DMA transfer from 20-bit *DMA-SRC* to IRAM *DMA-DST* [MAME]."
  (when (machine-model-has wswan :dma)
    (let ((step (if (logbitp 6 *dma-ctrl*) -2 2))
          (src (logand *dma-src* #xFFFFE))
          (dst (logand *dma-dst* #xFFFE))
          (len (logand *dma-len* #xFFFE)))
      (declare (type s32 step) (type u32 src dst len))
      (loop while (> len 0) do
        (mem-write 8 (+ +iram+ dst) (wswan-phys-read8 src))
        (mem-write 8 (+ +iram+ (logand (+ dst 1) #xFFFF)) (wswan-phys-read8 (+ src 1)))
        (setq src (logand (+ src step) #xFFFFF)
              dst (logand (+ dst step) #xFFFF)
              len (- len 2)))
      (setq *dma-src* src *dma-dst* dst *dma-len* 0
            *dma-ctrl* (logandc2 *dma-ctrl* #x80))))
  nil)

(defun wswan-sdma-advance (clocks)
  "Advance WonderSwan Color Sound DMA feeding channel 2 voice register (port 89h) [MAME]."
  (declare (type u32 clocks))
  (when (and (machine-model-has wswan :dma) (logbitp 7 *sdma-ctrl*) (> *sdma-len* 0))
    ;; Rate select bits 1:0 -> 4000 / 6000 / 12000 / 24000 Hz (clocks per byte: 768 / 512 / 256 / 128)
    (let ((div (case (logand *sdma-ctrl* 3) (0 768) (1 512) (2 256) (t 128)))
          (step (if (logbitp 6 *sdma-ctrl*) -1 1)))
      (declare (type u32 div) (type s32 step))
      (setq *sdma-acc* (+ *sdma-acc* clocks))
      (loop while (and (>= *sdma-acc* div) (> *sdma-len* 0)) do
        (setq *sdma-acc* (- *sdma-acc* div))
        (unless (logbitp 4 *sdma-ctrl*)
          (setf (aref *snd-vol* 1) (wswan-phys-read8 *sdma-src*))
          (setq *sdma-src* (logand (+ *sdma-src* step) #xFFFFF)
                *sdma-len* (- *sdma-len* 1))
          (when (= *sdma-len* 0)
            (setq *sdma-ctrl* (logandc2 *sdma-ctrl* #x80)))))))
  nil)

;;; ---- I/O Ports (00h-FFh) [MAME wswan.cpp] ------------------------------------------------------

(defun wswan-port-read8 (port)
  (declare (type u8 port))
  (cond
    ((and (>= port #x1C) (<= port #x1F)) (aref *mono-pool* (- port #x1C)))
    ((and (>= port #x20) (<= port #x3F)) (aref *mono-pal* (- port #x20)))
    (t
     (case port
       (#x00 *disp-ctrl*) (#x01 *bg-color*) (#x02 *scanline*) (#x03 *line-cmp*)
       (#x04 *spr-base*)  (#x05 *spr-first*) (#x06 *spr-count*) (#x07 *map-base*)
       (#x08 *scr2-wx0*)  (#x09 *scr2-wy0*)  (#x0A *scr2-wx1*)  (#x0B *scr2-wy1*)
       (#x0C *spr-wx0*)   (#x0D *spr-wy0*)   (#x0E *spr-wx1*)   (#x0F *spr-wy1*)
       (#x10 *scr1-x*)    (#x11 *scr1-y*)    (#x12 *scr2-x*)    (#x13 *scr2-y*)
       (#x14 *lcd-ctrl*)  (#x15 *lcd-icons*) (#x16 *lcd-vtotal*) (#x17 *lcd-vsync*)
       ;; GDMA / SDMA
       (#x40 (wrap 8 *dma-src*)) (#x41 (wrap 8 (ash *dma-src* -8))) (#x42 (wrap 8 (ash *dma-src* -16)))
       (#x44 (wrap 8 *dma-dst*)) (#x45 (wrap 8 (ash *dma-dst* -8)))
       (#x46 (wrap 8 *dma-len*)) (#x47 (wrap 8 (ash *dma-len* -8))) (#x48 *dma-ctrl*)
       (#x4A (wrap 8 *sdma-src*)) (#x4B (wrap 8 (ash *sdma-src* -8))) (#x4C (wrap 8 (ash *sdma-src* -16)))
       (#x4E (wrap 8 *sdma-len*)) (#x4F (wrap 8 (ash *sdma-len* -8))) (#x50 (wrap 8 (ash *sdma-len* -16)))
       (#x52 *sdma-ctrl*)
       ;; WSC display mode & HyperVoice
       (#x60 *disp-mode*)
       (#x64 (wrap 8 *hv-left*)) (#x65 (wrap 8 (ash *hv-left* -8)))
       (#x66 (wrap 8 *hv-right*)) (#x67 (wrap 8 (ash *hv-right* -8)))
       (#x6A *hv-ctrl*)
       ;; Sound ports 80h-94h
       (#x80 (wrap 8 (aref *snd-freq* 0))) (#x81 (wrap 8 (ash (aref *snd-freq* 0) -8)))
       (#x82 (wrap 8 (aref *snd-freq* 1))) (#x83 (wrap 8 (ash (aref *snd-freq* 1) -8)))
       (#x84 (wrap 8 (aref *snd-freq* 2))) (#x85 (wrap 8 (ash (aref *snd-freq* 2) -8)))
       (#x86 (wrap 8 (aref *snd-freq* 3))) (#x87 (wrap 8 (ash (aref *snd-freq* 3) -8)))
       (#x88 (aref *snd-vol* 0)) (#x89 (aref *snd-vol* 1)) (#x8A (aref *snd-vol* 2)) (#x8B (aref *snd-vol* 3))
       (#x8C *snd-sweep-val*) (#x8D *snd-sweep-time*) (#x8E *snd-noise-ctrl*) (#x8F *snd-wave-base*)
       (#x90 *snd-ctrl*) (#x91 *snd-output*)
       (#x92 (wrap 8 *snd-lfsr*)) (#x93 (wrap 8 (ash *snd-lfsr* -8))) (#x94 *snd-voice-vol*)
       ;; System, Timers, IRQs, Keypad, Internal EEPROM
       (#xA0 *sys-ctrl1*) (#xA2 *tmr-ctrl*)
       (#xA4 (wrap 8 *hbl-pre*)) (#xA5 (wrap 8 (ash *hbl-pre* -8)))
       (#xA6 (wrap 8 *vbl-pre*)) (#xA7 (wrap 8 (ash *vbl-pre* -8)))
       (#xA8 (wrap 8 *hbl-cnt*)) (#xA9 (wrap 8 (ash *hbl-cnt* -8)))
       (#xAA (wrap 8 *vbl-cnt*)) (#xAB (wrap 8 (ash *vbl-cnt* -8)))
       (#xB0 *int-base*) (#xB1 *ser-data*) (#xB2 *int-enable*) (#xB3 *ser-status*) (#xB4 *int-status*)
       (#xB5 (let ((out (logand *keypad-sel* #xF0)))
               (declare (type u8 out))
               (when (logbitp 4 *keypad-sel*) (setq out (logior out *pad-y*)))
               (when (logbitp 5 *keypad-sel*) (setq out (logior out *pad-x*)))
               (when (logbitp 6 *keypad-sel*) (setq out (logior out *pad-btn*)))
               out))
       (#xB7 *nmi-ctrl*)
       (#xBA (wrap 8 *ieep-data*)) (#xBB (wrap 8 (ash *ieep-data* -8)))
       (#xBC (wrap 8 *ieep-addr*)) (#xBD (wrap 8 (ash *ieep-addr* -8)))
       (#xBE (logior *ieep-cmd* #x03))
       ;; Cartridge mapper, EEPROM, RTC
       (#xC0 (wrap 8 *bank-rom2*)) (#xC1 (wrap 8 *bank-ram*))
       (#xC2 (wrap 8 *bank-rom0*)) (#xC3 (wrap 8 *bank-rom1*))
       (#xC4 (wrap 8 *ceep-data*)) (#xC5 (wrap 8 (ash *ceep-data* -8)))
       (#xC6 (wrap 8 *ceep-addr*)) (#xC7 (wrap 8 (ash *ceep-addr* -8)))
       (#xC8 (logior *ceep-cmd* #x03))
       (#xCA (rtc-ctrl-read)) (#xCB (rtc-data-read))
       (#xCF (wrap 8 (ash *bank-rom2* -8)))
       (otherwise #x90)))))

(defun wswan-port-write8 (port v)
  (declare (type u8 port v))
  (cond
    ((and (>= port #x1C) (<= port #x1F)) (setf (aref *mono-pool* (- port #x1C)) v))
    ((and (>= port #x20) (<= port #x3F)) (setf (aref *mono-pal* (- port #x20)) v))
    (t
     (case port
       (#x00 (setq *disp-ctrl* v)) (#x01 (setq *bg-color* v)) (#x03 (setq *line-cmp* v))
       (#x04 (setq *spr-base* v))  (#x05 (setq *spr-first* v)) (#x06 (setq *spr-count* v)) (#x07 (setq *map-base* v))
       (#x08 (setq *scr2-wx0* v))  (#x09 (setq *scr2-wy0* v))  (#x0A (setq *scr2-wx1* v))  (#x0B (setq *scr2-wy1* v))
       (#x0C (setq *spr-wx0* v))   (#x0D (setq *spr-wy0* v))   (#x0E (setq *spr-wx1* v))   (#x0F (setq *spr-wy1* v))
       (#x10 (setq *scr1-x* v))    (#x11 (setq *scr1-y* v))    (#x12 (setq *scr2-x* v))    (#x13 (setq *scr2-y* v))
       (#x14 (setq *lcd-ctrl* v))  (#x15 (setq *lcd-icons* v)) (#x16 (setq *lcd-vtotal* v)) (#x17 (setq *lcd-vsync* v))
       ;; GDMA / SDMA
       (#x40 (setq *dma-src* (dpb v (byte 8 0) *dma-src*)))
       (#x41 (setq *dma-src* (dpb v (byte 8 8) *dma-src*)))
       (#x42 (setq *dma-src* (dpb (logand v #x0F) (byte 4 16) *dma-src*)))
       (#x44 (setq *dma-dst* (dpb v (byte 8 0) *dma-dst*)))
       (#x45 (setq *dma-dst* (dpb v (byte 8 8) *dma-dst*)))
       (#x46 (setq *dma-len* (dpb v (byte 8 0) *dma-len*)))
       (#x47 (setq *dma-len* (dpb v (byte 8 8) *dma-len*)))
       (#x48 (setq *dma-ctrl* v) (when (logbitp 7 v) (wswan-gdma-run)))
       (#x4A (setq *sdma-src* (dpb v (byte 8 0) *sdma-src*)))
       (#x4B (setq *sdma-src* (dpb v (byte 8 8) *sdma-src*)))
       (#x4C (setq *sdma-src* (dpb (logand v #x0F) (byte 4 16) *sdma-src*)))
       (#x4E (setq *sdma-len* (dpb v (byte 8 0) *sdma-len*)))
       (#x4F (setq *sdma-len* (dpb v (byte 8 8) *sdma-len*)))
       (#x50 (setq *sdma-len* (dpb (logand v #x0F) (byte 4 16) *sdma-len*)))
       (#x52 (setq *sdma-ctrl* v))
       ;; WSC display mode & HyperVoice
       (#x60 (when (= (machine-model-value wswan :color) 1) (setq *disp-mode* v)))
       (#x64 (setq *hv-left* (dpb v (byte 8 0) *hv-left*)))
       (#x65 (setq *hv-left* (dpb v (byte 8 8) *hv-left*)))
       (#x66 (setq *hv-right* (dpb v (byte 8 0) *hv-right*)))
       (#x67 (setq *hv-right* (dpb v (byte 8 8) *hv-right*)))
       (#x6A (setq *hv-ctrl* v))
       ;; Sound ports
       (#x80 (setf (aref *snd-freq* 0) (dpb v (byte 8 0) (aref *snd-freq* 0))))
       (#x81 (setf (aref *snd-freq* 0) (dpb (logand v 7) (byte 3 8) (aref *snd-freq* 0))))
       (#x82 (setf (aref *snd-freq* 1) (dpb v (byte 8 0) (aref *snd-freq* 1))))
       (#x83 (setf (aref *snd-freq* 1) (dpb (logand v 7) (byte 3 8) (aref *snd-freq* 1))))
       (#x84 (setf (aref *snd-freq* 2) (dpb v (byte 8 0) (aref *snd-freq* 2))))
       (#x85 (setf (aref *snd-freq* 2) (dpb (logand v 7) (byte 3 8) (aref *snd-freq* 2))))
       (#x86 (setf (aref *snd-freq* 3) (dpb v (byte 8 0) (aref *snd-freq* 3))))
       (#x87 (setf (aref *snd-freq* 3) (dpb (logand v 7) (byte 3 8) (aref *snd-freq* 3))))
       (#x88 (setf (aref *snd-vol* 0) v)) (#x89 (setf (aref *snd-vol* 1) v))
       (#x8A (setf (aref *snd-vol* 2) v)) (#x8B (setf (aref *snd-vol* 3) v))
       (#x8C (setq *snd-sweep-val* v)) (#x8D (setq *snd-sweep-time* v))
       (#x8E (setq *snd-noise-ctrl* v) (when (logbitp 3 v) (setq *snd-lfsr* 0)))
       (#x8F (setq *snd-wave-base* v)) (#x90 (setq *snd-ctrl* v))
       (#x91 (setq *snd-output* v)) (#x94 (setq *snd-voice-vol* v))
       ;; System, Timers, IRQs, Keypad, Internal EEPROM
       (#xA0 (setq *sys-ctrl1* (logior (logand v #xFD) (ash (machine-model-value wswan :color) 1))))
       (#xA2 (setq *tmr-ctrl* v))
       (#xA4 (setq *hbl-pre* (dpb v (byte 8 0) *hbl-pre*) *hbl-cnt* *hbl-pre*))
       (#xA5 (setq *hbl-pre* (dpb v (byte 8 8) *hbl-pre*) *hbl-cnt* *hbl-pre*))
       (#xA6 (setq *vbl-pre* (dpb v (byte 8 0) *vbl-pre*) *vbl-cnt* *vbl-pre*))
       (#xA7 (setq *vbl-pre* (dpb v (byte 8 8) *vbl-pre*) *vbl-cnt* *vbl-pre*))
       (#xB0 (setq *int-base* v)) (#xB1 (setq *ser-data* v))
       (#xB2 (setq *int-enable* v)) (#xB3 (setq *ser-status* (logior (logand v #xE0) #x04)))
       (#xB5 (setq *keypad-sel* (logand v #xF0)))
       (#xB6 (setq *int-status* (logandc2 *int-status* v)))
       (#xB7 (setq *nmi-ctrl* v))
       (#xBA (setq *ieep-data* (dpb v (byte 8 0) *ieep-data*)))
       (#xBB (setq *ieep-data* (dpb v (byte 8 8) *ieep-data*)))
       (#xBC (setq *ieep-addr* (dpb v (byte 8 0) *ieep-addr*)))
       (#xBD (setq *ieep-addr* (dpb v (byte 8 8) *ieep-addr*)))
       (#xBE (ieeprom-cmd-write v))
       ;; Cartridge mapper, EEPROM, RTC
       (#xC0 (setq *bank-rom2* (dpb v (byte 8 0) *bank-rom2*)))
       (#xC1 (setq *bank-ram* v))
       (#xC2 (setq *bank-rom0* v))
       (#xC3 (setq *bank-rom1* v))
       (#xC4 (setq *ceep-data* (dpb v (byte 8 0) *ceep-data*)))
       (#xC5 (setq *ceep-data* (dpb v (byte 8 8) *ceep-data*)))
       (#xC6 (setq *ceep-addr* (dpb v (byte 8 0) *ceep-addr*)))
       (#xC7 (setq *ceep-addr* (dpb v (byte 8 8) *ceep-addr*)))
       (#xC8 (ceeprom-cmd-write v))
       (#xCA (rtc-ctrl-write v)) (#xCB (rtc-data-write v))
       (#xCF (setq *bank-rom2* (dpb v (byte 8 8) *bank-rom2*)))
       (otherwise nil))))
  nil)

(defun wswan-port-read (port bytes)
  (declare (type u16 port) (type u32 bytes))
  (let ((v 0))
    (declare (type u32 v))
    (dotimes (k bytes v)
      (setq v (logior v (ash (wswan-port-read8 (wrap 8 (+ port k))) (* k 8)))))))

(defun wswan-port-write (port bytes v)
  (declare (type u16 port) (type u32 bytes v))
  (dotimes (k bytes)
    (wswan-port-write8 (wrap 8 (+ port k)) (wrap 8 (ash v (- (* k 8))))))
  nil)

;;; ---- IA-32 Real-Mode CPU Hooks (ISA.I386) ------------------------------------------------------

(in-package :isa.i386)

(defun i386-bus-read8 (a) (declare (type u32 a)) (sys.wswan:wswan-phys-read a 1))
(defun i386-bus-read16 (a) (declare (type u32 a)) (sys.wswan:wswan-phys-read a 2))
(defun i386-bus-read32 (a) (declare (type u32 a)) (sys.wswan:wswan-phys-read a 4))
(defun i386-bus-read64 (a)
  (declare (type u32 a))
  (logior (sys.wswan:wswan-phys-read a 4) (ash (sys.wswan:wswan-phys-read (wrap 32 (+ a 4)) 4) 32)))
(defun i386-bus-write8 (a v) (declare (type u32 a) (type u8 v)) (sys.wswan:wswan-phys-write a 1 v))
(defun i386-bus-write16 (a v) (declare (type u32 a) (type u16 v)) (sys.wswan:wswan-phys-write a 2 v))
(defun i386-bus-write32 (a v) (declare (type u32 a) (type u32 v)) (sys.wswan:wswan-phys-write a 4 v))
(defun i386-bus-write64 (a v)
  (declare (type u32 a) (type u64 v))
  (sys.wswan:wswan-phys-write a 4 (wrap 32 v))
  (sys.wswan:wswan-phys-write (wrap 32 (+ a 4)) 4 (bit-field v 32 32)))

(defun i386-lread (cpu w a)
  (declare (type i386 cpu) (type u8 w) (type u64 a) (ignorable cpu))
  (sys.wswan:wswan-phys-read a (ash w -3)))
(defun i386-lwrite (cpu w a v)
  (declare (type i386 cpu) (type u8 w) (type u64 a) (type u32 v) (ignorable cpu))
  (sys.wswan:wswan-phys-write a (ash w -3) v)
  nil)

(defun i386-phys-read32 (pa) (declare (type u64 pa)) (sys.wswan:wswan-phys-read pa 4))
(defun i386-phys-read64 (pa)
  (declare (type u64 pa))
  (logior (sys.wswan:wswan-phys-read pa 4) (ash (sys.wswan:wswan-phys-read (+ pa 4) 4) 32)))
(defun i386-phys-write32 (pa v) (declare (type u64 pa) (type u32 v)) (sys.wswan:wswan-phys-write pa 4 v) nil)

(defun i386-port-in (cpu w port)
  (declare (type i386 cpu) (type u8 w) (type u32 port) (ignorable cpu))
  (sys.wswan:wswan-port-read (wrap 16 port) (ash w -3)))
(defun i386-port-out (cpu w port v)
  (declare (type i386 cpu) (type u8 w) (type u32 port v) (ignorable cpu))
  (sys.wswan:wswan-port-write (wrap 16 port) (ash w -3) v)
  nil)

(defun x86-tsc (cpu) (declare (type i386 cpu) (ignorable cpu)) sys.wswan:*cycles*)
(defun i386-code-version (cpu lin) (declare (type i386 cpu) (type u64 lin) (ignorable cpu lin)) 0)
