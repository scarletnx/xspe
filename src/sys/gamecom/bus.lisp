;;;; bus.lisp - Tiger Game.com SFRs, timers, dual cart banking, touchscreen/pad & SM8500 bus.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Tiger Game.com memory map [MAME src/mame/tiger/gamecom.cpp]:
;;;;   0000h-007Fh : SM8521 SFRs (IE0/IE1/IR0/IR1, P0-P3, SYS, SP, PS0/PS1, MMU0-4, T0/T1, LCD, DMA, Sound)
;;;;   0080h-03FFh : Internal RAM (896 B + 128 B register/SFR page = 1 KiB)
;;;;   1000h-1FFFh : 4 KiB Internal System ROM
;;;;   2000h-3FFFh : 8 KiB Cartridge Bank 0 (MMU0, slot0/slot1)
;;;;   4000h-5FFFh : 8 KiB Cartridge Bank 1 (MMU1)
;;;;   6000h-7FFFh : 8 KiB Cartridge Bank 2 (MMU2)
;;;;   8000h-9FFFh : 8 KiB Cartridge Bank 3 (MMU3)
;;;;   A000h-DFFFh : 16 KiB VRAM bank 0/1 window (or Cartridge Bank 4 when MMU4 bit 7 = 0)
;;;;   E000h-FFFFh : 8 KiB External Work RAM

(in-package :sys.gamecom)

;;; ---- Ports, Timers, MMU, Keypad & Touchscreen State --------------------------------------------

(declaim (type (simple-array u8 (4)) *port-data* *port-ctrl*)
         (type (simple-array u8 (5)) *mmu-bank*)
         (type u8 *ckc* *t0c* *t0d* *t1c* *t1d* *t0-cnt* *t1-cnt*
               *pad-buttons* *pad-dpad* *touch-x* *touch-y* *touch-down*)
         (type u16 *t0-prescale* *t1-prescale*))

(defparameter *port-data* (make-array 4 :element-type 'u8 :initial-element #xFF))
(defparameter *port-ctrl* (make-array 4 :element-type 'u8 :initial-element 0))
(defparameter *mmu-bank* (make-array 5 :element-type 'u8 :initial-contents '(0 1 2 3 #x80)))
(defparameter *ckc* 0)
(defparameter *t0c* 0)
(defparameter *t0d* 0)
(defparameter *t1c* 0)
(defparameter *t1d* 0)
(defparameter *t0-cnt* 0)
(defparameter *t1-cnt* 0)
(defparameter *t0-prescale* 0)
(defparameter *t1-prescale* 0)
(defparameter *pad-dpad* #xFF)          ; active-low: bit 0=Up, 1=Down, 2=Left, 3=Right
(defparameter *pad-buttons* #xFF)       ; active-low: bit 0=A, 1=B, 2=C, 3=D, 4=Pause, 5=Menu, 6=Sound
(defparameter *touch-x* 0)              ; 0..12 touchscreen column
(defparameter *touch-y* 0)              ; 0..9 touchscreen row
(defparameter *touch-down* 0)

(defun bus-reset ()
  (dotimes (i 4)
    (setf (aref *port-data* i) #xFF
          (aref *port-ctrl* i) 0))
  (setf (aref *mmu-bank* 0) 0
        (aref *mmu-bank* 1) 1
        (aref *mmu-bank* 2) 2
        (aref *mmu-bank* 3) 3
        (aref *mmu-bank* 4) #x80)
  (setq *ckc* 0 *t0c* 0 *t0d* 0 *t1c* 0 *t1d* 0
        *t0-cnt* 0 *t1-cnt* 0 *t0-prescale* 0 *t1-prescale* 0
        *pad-dpad* #xFF *pad-buttons* #xFF
        *touch-x* 0 *touch-y* 0 *touch-down* 0
        *active-slot* 0)
  nil)

(defun gamecom-pad-set (mask)
  "Map abstract host pad MASK (0=A,1=B,2=C/X,3=D/Y,4=Up,5=Down,6=Left,7=Right,8=Start/Pause,9=Menu)."
  (declare (type u16 mask))
  (let ((dp #xFF) (bt #xFF))
    (declare (type u8 dp bt))
    (when (logbitp 4 mask) (setq dp (logand dp #xFE)))
    (when (logbitp 5 mask) (setq dp (logand dp #xFD)))
    (when (logbitp 6 mask) (setq dp (logand dp #xFB)))
    (when (logbitp 7 mask) (setq dp (logand dp #xF7)))
    (when (logbitp 0 mask) (setq bt (logand bt #xFE)))
    (when (logbitp 1 mask) (setq bt (logand bt #xFD)))
    (when (logbitp 2 mask) (setq bt (logand bt #xFB)))
    (when (logbitp 3 mask) (setq bt (logand bt #xF7)))
    (when (logbitp 8 mask) (setq bt (logand bt #xEF)))
    (when (logbitp 9 mask) (setq bt (logand bt #xDF)))
    (setq *pad-dpad* dp *pad-buttons* bt))
  nil)

(defun gamecom-touch-set (col row pressed)
  "Set 13x10 resistive touchscreen grid position (COL 0..12, ROW 0..9, PRESSED 0/1)."
  (declare (type u8 col row pressed))
  (setq *touch-x* (min 12 col)
        *touch-y* (min 9 row)
        *touch-down* (logand pressed 1))
  (when (= *touch-down* 1)
    (sm8500-raise-irq *cpu* 4))
  nil)

(defun timers-advance (clocks)
  "Advance SM8521 Timer 0 (IRQ 2) and Timer 1 (IRQ 3) by CLOCKS cycles [MAME gamecom.cpp]."
  (declare (type u32 clocks))
  ;; Timer 0
  (when (logbitp 7 *t0c*)
    (let ((div (ash 1 (+ 1 (logand *t0c* 7)))))
      (declare (type u16 div))
      (setq *t0-prescale* (wrap 16 (+ *t0-prescale* clocks)))
      (loop while (>= *t0-prescale* div) do
        (setq *t0-prescale* (- *t0-prescale* div))
        (if (= *t0-cnt* 0)
            (progn
              (setq *t0-cnt* *t0d*)
              (sm8500-raise-irq *cpu* 2))
            (setq *t0-cnt* (- *t0-cnt* 1))))))
  ;; Timer 1
  (when (logbitp 7 *t1c*)
    (let ((div (ash 1 (+ 1 (logand *t1c* 7)))))
      (declare (type u16 div))
      (setq *t1-prescale* (wrap 16 (+ *t1-prescale* clocks)))
      (loop while (>= *t1-prescale* div) do
        (setq *t1-prescale* (- *t1-prescale* div))
        (if (= *t1-cnt* 0)
            (progn
              (setq *t1-cnt* *t1d*)
              (sm8500-raise-irq *cpu* 3))
            (setq *t1-cnt* (- *t1-cnt* 1))))))
  nil)

;;; ---- SFR Dispatch (0000h-007Fh) [MAME gamecom.cpp] *(exact SFR offsets unverified)* ------------

(defun sfr-read8 (off)
  (declare (type u8 off))
  (case off
    (#x00 (sm8500-ie0 *cpu*))
    (#x01 (sm8500-ie1 *cpu*))
    (#x02 (sm8500-ir0 *cpu*))
    (#x03 (sm8500-ir1 *cpu*))
    (#x04 (logand *pad-dpad* (aref *port-data* 0)))
    (#x05 (logand *pad-buttons* (aref *port-data* 1)))
    (#x06 (if (= *touch-down* 1)
              (logior #x80 (ash *touch-y* 4) (logand *touch-x* #x0F))
              (aref *port-data* 2)))
    (#x07 (aref *port-data* 3))
    (#x08 (sm8500-sys *cpu*))
    (#x0A *ckc*)
    (#x0B (wrap 8 (ash (sm8500-sp *cpu*) -8)))
    (#x0C (wrap 8 (sm8500-sp *cpu*)))
    (#x0D (sm8500-ps0 *cpu*))
    (#x0E (sm8500-ps1 *cpu*))
    (#x0F (aref *port-ctrl* 0))
    (#x10 (aref *port-ctrl* 1))
    (#x11 (aref *port-ctrl* 2))
    (#x12 (aref *port-ctrl* 3))
    (#x14 (aref *mmu-bank* 0))
    (#x15 (aref *mmu-bank* 1))
    (#x16 (aref *mmu-bank* 2))
    (#x17 (aref *mmu-bank* 3))
    (#x18 (aref *mmu-bank* 4))
    (#x1B *t0c*)
    (#x1C *t0-cnt*)
    (#x1D *t1c*)
    (#x1E *t1-cnt*)
    ;; LCD registers (LCC/LCH/LCV/LCX/LCY/LCP)
    (#x30 *lcc*) (#x31 *lch*) (#x32 *lcv*) (#x33 *lcx*) (#x34 *lcy*) (#x35 *lcp*)
    ;; DMA blitter registers
    (#x40 *dm0*) (#x41 *dm1*) (#x42 *dm2*) (#x43 *dmpl*)
    (#x44 *dmx1*) (#x45 *dmy1*) (#x46 *dmx2*) (#x47 *dmy2*)
    (#x48 *dmdx*) (#x49 *dmdy*) (#x4A *dmbk*)
    ;; Sound registers
    (#x50 *snd-ctrl*)
    (#x51 (wrap 8 (aref *psg-period* 0)))
    (#x52 (wrap 8 (ash (aref *psg-period* 0) -8)))
    (#x53 (aref *psg-vol* 0))
    (#x54 (wrap 8 (aref *psg-period* 1)))
    (#x55 (wrap 8 (ash (aref *psg-period* 1) -8)))
    (#x56 (aref *psg-vol* 1))
    (#x57 *snd-dac*)
    (#x58 *snd-noise-ctrl*)
    (#x59 *noise-vol*)
    (otherwise (mem-read 8 (+ +iram+ off)))))

(defun sfr-write8 (off v)
  (declare (type u8 off v))
  (case off
    (#x00 (setf (sm8500-ie0 *cpu*) v))
    (#x01 (setf (sm8500-ie1 *cpu*) v))
    (#x02 (setf (sm8500-ir0 *cpu*) (logand (sm8500-ir0 *cpu*) v)))
    (#x03 (setf (sm8500-ir1 *cpu*) (logand (sm8500-ir1 *cpu*) v)))
    (#x04 (setf (aref *port-data* 0) v))
    (#x05 (setf (aref *port-data* 1) v))
    (#x06 (setf (aref *port-data* 2) v)
          ;; Port 2 bit 0 selects Cartridge Slot 0 vs Slot 1 [MAME gamecom.cpp]
          (setq *active-slot* (logand v 1)))
    (#x07 (setf (aref *port-data* 3) v))
    (#x08 (setf (sm8500-sys *cpu*) v))
    (#x0A (setq *ckc* v))
    (#x0B (setf (sm8500-sp *cpu*) (logior (ash v 8) (logand (sm8500-sp *cpu*) #xFF))))
    (#x0C (setf (sm8500-sp *cpu*) (logior (logand (sm8500-sp *cpu*) #xFF00) v)))
    (#x0D (setf (sm8500-ps0 *cpu*) v))
    (#x0E (setf (sm8500-ps1 *cpu*) v))
    (#x0F (setf (aref *port-ctrl* 0) v))
    (#x10 (setf (aref *port-ctrl* 1) v))
    (#x11 (setf (aref *port-ctrl* 2) v))
    (#x12 (setf (aref *port-ctrl* 3) v))
    (#x14 (setf (aref *mmu-bank* 0) v))
    (#x15 (setf (aref *mmu-bank* 1) v))
    (#x16 (setf (aref *mmu-bank* 2) v))
    (#x17 (setf (aref *mmu-bank* 3) v))
    (#x18 (setf (aref *mmu-bank* 4) v))
    (#x1B (setq *t0c* v))
    (#x1C (setq *t0d* v *t0-cnt* v))
    (#x1D (setq *t1c* v))
    (#x1E (setq *t1d* v *t1-cnt* v))
    ;; LCD registers
    (#x30 (setq *lcc* v)) (#x31 (setq *lch* v)) (#x32 (setq *lcv* v))
    (#x33 (setq *lcx* v)) (#x34 (setq *lcy* v)) (#x35 (setq *lcp* v))
    ;; DMA blitter registers
    (#x40 (setq *dm0* v) (when (logbitp 7 v) (dma-execute)))
    (#x41 (setq *dm1* v)) (#x42 (setq *dm2* v)) (#x43 (setq *dmpl* v))
    (#x44 (setq *dmx1* v)) (#x45 (setq *dmy1* v)) (#x46 (setq *dmx2* v)) (#x47 (setq *dmy2* v))
    (#x48 (setq *dmdx* v)) (#x49 (setq *dmdy* v)) (#x4A (setq *dmbk* v))
    ;; Sound registers
    (#x50 (setq *snd-ctrl* v))
    (#x51 (setf (aref *psg-period* 0) (logior (logand (aref *psg-period* 0) #xFF00) v)))
    (#x52 (setf (aref *psg-period* 0) (logior (logand (aref *psg-period* 0) #x00FF) (ash (logand v #x0F) 8))))
    (#x53 (setf (aref *psg-vol* 0) v))
    (#x54 (setf (aref *psg-period* 1) (logior (logand (aref *psg-period* 1) #xFF00) v)))
    (#x55 (setf (aref *psg-period* 1) (logior (logand (aref *psg-period* 1) #x00FF) (ash (logand v #x0F) 8))))
    (#x56 (setf (aref *psg-vol* 1) v))
    (#x57 (setq *snd-dac* v))
    (#x58 (setq *snd-noise-ctrl* v *noise-period* (max 1 (ash (+ (logand v #x3F) 1) 1))))
    (#x59 (setq *noise-vol* v))
    (otherwise (mem-write 8 (+ +iram+ off) v)))
  nil)

;;; ---- Cartridge Slot Banking Helper -------------------------------------------------------------

(defun cart-read8 (bank off)
  "Read byte at offset OFF in 8 KiB bank BANK of active cartridge slot (slot0/slot1)."
  (declare (type u8 bank) (type u32 off))
  (let* ((base (if (= *active-slot* 0) +slot0+ +slot1+))
         (sz (if (= *active-slot* 0) *slot0-size* *slot1-size*)))
    (declare (type u32 base sz))
    (if (= sz 0)
        #xFF
        (mem-read 8 (+ base (mod (+ (ash bank 13) off) sz))))))

(defun vram-window-read8 (off)
  (declare (type u32 off))
  (let ((m4 (aref *mmu-bank* 4)))
    (declare (type u8 m4))
    (if (logbitp 7 m4)
        (mem-read 8 (+ (vram-base (logand m4 1)) (logand off #x3FFF)))
        (cart-read8 (logand m4 #x7F) off))))

(defun vram-window-write8 (off v)
  (declare (type u32 off) (type u8 v))
  (let ((m4 (aref *mmu-bank* 4)))
    (declare (type u8 m4))
    (when (logbitp 7 m4)
      (mem-write 8 (+ (vram-base (logand m4 1)) (logand off #x3FFF)) v)))
  nil)

;;; ---- SM8500 16-Bit Bus Map (DEFBUSMAP) ---------------------------------------------------------

(defbusmap gamecom (:bits 16 :sizes (8) :open #xFF :peek ((8 gamecom-peek8))
                    :for ((isa.sm8500::sm8500-bus)))
  (sfr   #x0000 #x0080 :read (sfr-read8 off) :write (sfr-write8 off v))
  (iram  #x0080 #x0380 :ram (+ +iram+ #x80))
  (irom  #x1000 #x1000 :rom +irom+)
  (bank0 #x2000 #x2000 :read (cart-read8 (aref *mmu-bank* 0) off) :write :ignored :quiet t)
  (bank1 #x4000 #x2000 :read (cart-read8 (aref *mmu-bank* 1) off) :write :ignored :quiet t)
  (bank2 #x6000 #x2000 :read (cart-read8 (aref *mmu-bank* 2) off) :write :ignored :quiet t)
  (bank3 #x8000 #x2000 :read (cart-read8 (aref *mmu-bank* 3) off) :write :ignored :quiet t)
  (vram  #xA000 #x4000 :read (vram-window-read8 off) :write (vram-window-write8 off v) :quiet t)
  (wram  #xE000 #x2000 :ram +wram+))
