;;;; mem.lisp - Sega Master System memory map, Sega mapper, joypads and Z80 bus hooks.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.sms)

(declaim (type u8 *bank0* *bank1* *bank2* *ram-ctrl* *mapper-kind* *mem-ctrl* *io-ctrl*
               *pad-dc* *pad-dd* *fm-addr* *fm-ctrl* *gg-start* *gg-stereo*)
         (type (simple-array u8 (64)) *fm-regs*)
         (type (simple-array u8 (6)) *gg-io*))
(defparameter *bank0* 0)
(defparameter *bank1* 1)
(defparameter *bank2* 2)
(defparameter *ram-ctrl* 0)
(defparameter *mapper-kind* 0)          ; 0 Sega, 1 Codemasters, 2 Korean [MAME sega8/rom.cpp]
(defparameter *mem-ctrl* #xA4)          ; port 3Eh: memory control
(defparameter *io-ctrl* #xFF)           ; port 3Fh: I/O port control (TH/TR direction + levels)
(defparameter *pad-dc* #xFF)
(defparameter *pad-dd* #xFF)
(defparameter *fm-addr* 0)              ; YM2413 address latch (port F0h)
(defparameter *fm-ctrl* 0)              ; port F2h: bit 0 FM enable, bit 1 PSG disable
(defparameter *fm-regs* (make-array 64 :element-type 'u8 :initial-element 0))
(defparameter *gg-start* #x80)          ; Game Gear port 00h bit 7 (active-low Start)
(defparameter *gg-stereo* #xFF)         ; Game Gear port 06h stereo PSG panning mask
(defparameter *gg-io* (make-array 6 :element-type 'u8 :initial-element 0))

(defun sms-mem-power-on ()
  (setq *bank0* 0 *bank1* 1 *bank2* 2 *ram-ctrl* 0 *mem-ctrl* #xA4 *io-ctrl* #xFF
        *pad-dc* #xFF *pad-dd* #xFF *fm-addr* 0 *fm-ctrl* 0 *gg-start* #x80 *gg-stereo* #xFF)
  (dotimes (i 64) (setf (aref *fm-regs* i) 0))
  (dotimes (i 6) (setf (aref *gg-io* i) 0))
  nil)

(defun sms-io-ctrl-write (v)
  "port 3Fh: TH/TR pin directions and levels; TH low->high latches VDP H-counter [MAME sms.cpp]"
  (declare (type u8 v))
  (let* ((old-th-a (if (logbitp 1 *io-ctrl*) 1 (ldb (byte 1 5) *io-ctrl*)))
         (old-th-b (if (logbitp 3 *io-ctrl*) 1 (ldb (byte 1 7) *io-ctrl*)))
         (new-th-a (if (logbitp 1 v) 1 (ldb (byte 1 5) v)))
         (new-th-b (if (logbitp 3 v) 1 (ldb (byte 1 7) v))))
    (declare (type u8 old-th-a old-th-b new-th-a new-th-b))
    (setq *io-ctrl* v)
    (when (or (and (= old-th-a 0) (= new-th-a 1))
              (and (= old-th-b 0) (= new-th-b 1)))
      (vdp-latch-hcounter)))
  nil)

(defun sms-read-dc ()
  "port DCh: P1/P2 inputs + Port A TR output loopback on export consoles [MESEN; MAME sms.cpp]"
  (let ((dc *pad-dc*))
    (declare (type u8 dc))
    (when (and (machine-model-has sms :export) (not (logbitp 0 *io-ctrl*)))
      (setq dc (logior (logand dc #xDF) (ash (ldb (byte 1 4) *io-ctrl*) 5))))
    dc))

(defun sms-read-dd ()
  "port DDh: P2 inputs + TR/TH output loopback on export consoles (SMS1/SMS2/GG) [MESEN; MAME sms.cpp]"
  (let ((dd *pad-dd*))
    (declare (type u8 dd))
    (when (machine-model-has sms :export)
      (unless (logbitp 2 *io-ctrl*)
        (setq dd (logior (logand dd #xF7) (ash (ldb (byte 1 6) *io-ctrl*) 3))))
      (unless (logbitp 1 *io-ctrl*)
        (setq dd (logior (logand dd #xBF) (ash (ldb (byte 1 5) *io-ctrl*) 6))))
      (unless (logbitp 3 *io-ctrl*)
        (setq dd (logior (logand dd #x7F) (ash (ldb (byte 1 7) *io-ctrl*) 7)))))
    dd))

(defun sms-gg-read (port)
  "Game Gear system I/O ports 00h-06h [MAME src/mame/sega/sms.cpp]:
   00h: bit 7 Start (active-low), bit 6 Export (1)/Japan (0), bit 5 NTSC (0)/PAL (1);
   01h-05h: EXT parallel/serial link; 06h: write-only stereo panning (reads FFh)"
  (declare (type u8 port))
  (cond ((= port 0) (logior *gg-start* (if (= (machine-model-value sms :export) 1) #x40 0)))
        ((< port 6) (aref *gg-io* port))
        (t #xFF)))

(defun sms-gg-write (port v)
  (declare (type u8 port v))
  (cond ((and (>= port 1) (< port 6)) (setf (aref *gg-io* port) v))
        ((= port 6) (setq *gg-stereo* v))
        (t nil))
  nil)

(defun sms-cart-write (a v)
  "Codemasters (0000h/4000h/8000h) and Korean (A000h) cartridge mapper writes [MAME sega8/rom.cpp]"
  (declare (type u16 a) (type u8 v))
  (cond ((= *mapper-kind* 1)
         (cond ((= a #x0000) (setq *bank0* v) (isa.z80::z80-rec-invalidate))
               ((= a #x4000)
                (setq *bank1* (logand v #x7F)
                      *ram-ctrl* (if (logbitp 7 v) #x08 0))
                (isa.z80::z80-rec-invalidate))
               ((= a #x8000) (setq *bank2* v) (isa.z80::z80-rec-invalidate))
               (t nil)))
        ((and (= *mapper-kind* 2) (= a #xA000))
         (setq *bank2* v)
         (isa.z80::z80-rec-invalidate))
        (t nil))
  nil)

(defun sms-pad-set (player mask)
  "map generic host pad MASK (0=A, 1=B, 4=Up, 5=Down, 6=Left, 7=Right) to active-low DCh/DDh"
  (declare (type u8 player) (type u16 mask))
  (if (= (logand player 1) 0)
      (let ((dc (logior (logand *pad-dc* #xC0) #x3F)))
        (declare (type u8 dc))
        (when (logbitp 4 mask) (setq dc (logand dc #xFE))) ; P1 Up
        (when (logbitp 5 mask) (setq dc (logand dc #xFD))) ; P1 Down
        (when (logbitp 6 mask) (setq dc (logand dc #xFB))) ; P1 Left
        (when (logbitp 7 mask) (setq dc (logand dc #xF7))) ; P1 Right
        (when (logbitp 0 mask) (setq dc (logand dc #xEF))) ; P1 B1
        (when (logbitp 1 mask) (setq dc (logand dc #xDF))) ; P1 B2
        (setq *pad-dc* dc)
        (when (machine-model-has sms :game-gear)
          (setq *gg-start* (if (logbitp 3 mask) 0 #x80)))) ; Game Gear Start button (port 00h bit 7)
      (let ((dc (logior (logand *pad-dc* #x3F) #xC0))
            (dd #xFF))
        (declare (type u8 dc dd))
        (when (logbitp 4 mask) (setq dc (logand dc #xBF))) ; P2 Up
        (when (logbitp 5 mask) (setq dc (logand dc #x7F))) ; P2 Down
        (when (logbitp 6 mask) (setq dd (logand dd #xFE))) ; P2 Left
        (when (logbitp 7 mask) (setq dd (logand dd #xFD))) ; P2 Right
        (when (logbitp 0 mask) (setq dd (logand dd #xFB))) ; P2 B1
        (when (logbitp 1 mask) (setq dd (logand dd #xF7))) ; P2 B2
        (setq *pad-dc* dc *pad-dd* dd)))
  nil)

(defun sms-update-irq ()
  (setf (z80-irq *cpu*) (vdp-irq-p))
  nil)

;;; ---- the bus (Z80, src/isa/z80/bus.lisp) -------------------------------------------------------

(defun sms-bank (bank)
  "where the 16 KiB page BANK begins in the cartridge, with Sega FFFCh bits 1:0 bank shift [MESEN]"
  (declare (type u8 bank))
  (let ((shift (if (= *mapper-kind* 0)
                   (case (logand *ram-ctrl* 3) (0 0) (1 24) (2 16) (t 8))
                   0)))
    (declare (type u8 shift))
    (ash (mod (+ (the u32 bank) shift) (max 1 (ash (+ *cart-size* #x3FFF) -14))) 14)))

;; the first KiB is page 0 on the Sega mapper (Codemasters maps all 16 KiB of slot 0); Sega mapper registers
;; listen to FFFCh-FFFFh, while Codemasters (0000h/4000h/8000h) and Korean (A000h) catch cartridge writes.
(defbusmap sms (:bits 16 :sizes (8) :open #xFF :peek ((8 isa.z80::z80-rec-peek8)) :rom-p isa.z80::z80-rec-code-p
                :for ((isa.z80::z80-bus)))
  (first    #x0000 #x0400 :rom +cart+ :limit *cart-size* :when (/= *mapper-kind* 1) :also t)
  (slot0-cm #x0000 #x4000 :rom +cart+ :from (sms-bank *bank0*) :limit *cart-size* :when (= *mapper-kind* 1) :also t)
  (slot0    #x0400 #x3C00 :rom +cart+ :from (+ (sms-bank *bank0*) #x400) :limit *cart-size* :when (/= *mapper-kind* 1))
  (slot1    #x4000 #x4000 :rom +cart+ :from (sms-bank *bank1*) :limit *cart-size* :also t)
  (cm-sram  #xA000 #x2000 :ram +sram+ :when (and (= *mapper-kind* 1) (logbitp 3 *ram-ctrl*)))
  (sram     #x8000 #x4000 :ram +sram+ :from (* (ldb (byte 1 2) *ram-ctrl*) #x4000)
            :when (and (= *mapper-kind* 0) (logbitp 3 *ram-ctrl*)))
  (slot2    #x8000 #x4000 :rom +cart+ :from (sms-bank *bank2*) :limit *cart-size* :also t)
  (cart-wr  #x0000 #xC000 :access :wo :write (sms-cart-write a v))
  (ram      #xC000 #x4000 :ram +ram+ :mirror #x2000 :also t)
  (ram-ctrl #xFFFC 1 :value *ram-ctrl* :when (= *mapper-kind* 0) :after-write (isa.z80::z80-rec-invalidate))
  (bank0    #xFFFD 1 :value *bank0* :when (= *mapper-kind* 0) :after-write (isa.z80::z80-rec-invalidate))
  (bank1    #xFFFE 1 :value *bank1* :when (= *mapper-kind* 0) :after-write (isa.z80::z80-rec-invalidate))
  (bank2    #xFFFF 1 :value *bank2* :when (= *mapper-kind* 0) :after-write (isa.z80::z80-rec-invalidate)))

(defun sms-psg-write (v)
  (declare (type u8 v))
  (unless (and (machine-model-has sms :fm-unit) (logbitp 1 *fm-ctrl*))
    (sn-write v))
  nil)

;; the board decodes A7, A6 and A0 (plus GG ports 00h-06h and Mark III YM2413 ports F0h-F2h)
(defbusmap isa.z80::z80-io (:bits 8 :sizes (8) :open #xFF)
  (gg-io     #x00 #x07 :when (machine-model-has sms :game-gear)
             :read (sms-gg-read a) :write (sms-gg-write a v))
  (mem-ctrl  (:decode #xC1 #x00) :access :wo :write (setq *mem-ctrl* v))
  (io-ctrl   (:decode #xC1 #x01) :access :wo :write (sms-io-ctrl-write v))
  (psg       (:decode #xC0 #x40) :write (sms-psg-write v))
  (v-counter (:decode #xC1 #x40) :read (vdp-vcounter))
  (h-counter (:decode #xC1 #x41) :read (vdp-hcounter))
  (vdp-data  (:decode #xC1 #x80) :read (vdp-read-data) :write (vdp-write-data v))
  (vdp-ctrl  (:decode #xC1 #x81) :read (vdp-read-status) :write (vdp-write-ctrl v) :after (sms-update-irq))
  (fm-addr   #xF0 1 :access :wo :when (machine-model-has sms :fm-unit) :write (setq *fm-addr* (logand v #x3F)))
  (fm-data   #xF1 1 :access :wo :when (machine-model-has sms :fm-unit)
             :write (setf (aref *fm-regs* *fm-addr*) v))
  (fm-ctrl   #xF2 1 :when (machine-model-has sms :fm-unit)
             :read (logand *fm-ctrl* 7) :write (setq *fm-ctrl* (logand v 7)))
  (pad-dc    (:decode #xC1 #xC0) :read (sms-read-dc) :access :ro)
  (pad-dd    (:decode #xC1 #xC1) :read (sms-read-dd) :access :ro))
