;;;; bus.lisp - PC Engine 21-bit physical memory map, HuC6280 hardware I/O page (bank FFh) and m6502 bus hooks.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; 21-bit physical address space (MPR bank = bits 20..13, offset = bits 12..0):
;;;;   000000h..0FFFFFh  HuCard ROM (banks 00h..7Fh, up to 1 MiB, mirrored for smaller ROMs)
;;;;   1EE000h..1EFFFFh  Backup RAM (bank F7h, 8 KiB)
;;;;   1F0000h..1F7FFFh  Work RAM (banks F8h..FBh, 8 KiB mirrored)
;;;;   1FE000h..1FFFFFh  Hardware I/O Page (bank FFh):
;;;;     +0000h..+03FFh  HuC6270 VDC (ports 0, 2, 3)
;;;;     +0400h..+07FFh  HuC6260 VCE (ports 0..5)
;;;;     +0800h..+0BFFh  HuC6280 PSG (wavetable registers)
;;;;     +0C00h..+0FFFh  HuC6280 Timer (0=counter/reload, 1=enable)
;;;;     +1000h..+13FFh  Joypad I/O port (active-low mux)
;;;;     +1400h..+17FFh  Interrupt controller (2=IRQ disable, 3=IRQ status / timer ack)

(in-package :sys.pce)

(declaim (type u8 *irq-disable* *irq-status* *timer-counter* *timer-reload* *timer-enable*
               *joy-sel* *joy-pad* *io-latch* *hucard-bank*
               *psg-ch* *psg-main-bal* *psg-lfo-freq* *psg-lfo-ctrl*)
         (type u32 *timer-prescale*)
         (type u64 *pce-unmapped*)
         (type (simple-array (unsigned-byte 8) (16)) *psg-regs*)
         (type (simple-array (unsigned-byte 16) (6)) *psg-freq*)
         (type (simple-array (unsigned-byte 8) (6)) *psg-ctrl* *psg-bal* *psg-widx* *psg-dda* *psg-noise*)
         (type (simple-array (unsigned-byte 8) (192)) *psg-wave*)
         (type (simple-array (unsigned-byte 8) (8)) *vpc-regs*))

(defparameter *irq-disable* 0)          ; bit0=IRQ2, bit1=IRQ1(VDC), bit2=TIMER (1=disabled)
(defparameter *irq-status* 0)           ; bit2=TIMER pending
(defparameter *timer-counter* 0)
(defparameter *timer-reload* 0)
(defparameter *timer-enable* 0)
(defparameter *timer-prescale* 0)
(defparameter *joy-sel* 0)
(defparameter *joy-pad* #xFF)           ; active-low: low nibble=dpad, high nibble=I/II/SEL/RUN
(defparameter *io-latch* 0)
(defparameter *hucard-bank* 0)             ; 2.5 MiB HuCard bank (0..3) [MAME pce_rom.cpp]
(defparameter *pce-unmapped* 0)
(defparameter *psg-regs* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *psg-ch* 0)
(defparameter *psg-main-bal* 0)
(defparameter *psg-lfo-freq* 0)
(defparameter *psg-lfo-ctrl* 0)
(defparameter *psg-freq* (make-array 6 :element-type '(unsigned-byte 16) :initial-element 0))
(defparameter *psg-ctrl* (make-array 6 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *psg-bal* (make-array 6 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *psg-widx* (make-array 6 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *psg-dda* (make-array 6 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *psg-noise* (make-array 6 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *psg-wave* (make-array 192 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *vpc-regs* (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0))

(defun bus-reset ()
  (setq *irq-disable* 0 *irq-status* 0 *timer-counter* 0 *timer-reload* 0 *timer-enable* 0
        *timer-prescale* 0 *joy-sel* 0 *joy-pad* #xFF *io-latch* 0 *hucard-bank* 0 *pce-unmapped* 0
        *psg-ch* 0 *psg-main-bal* 0 *psg-lfo-freq* 0 *psg-lfo-ctrl* 0)
  (dotimes (i 16) (setf (aref *psg-regs* i) 0))
  (dotimes (i 6)
    (setf (aref *psg-freq* i) 0 (aref *psg-ctrl* i) 0 (aref *psg-bal* i) 0
          (aref *psg-widx* i) 0 (aref *psg-dda* i) 0 (aref *psg-noise* i) 0))
  (dotimes (i 192) (setf (aref *psg-wave* i) 0))
  (dotimes (i 8) (setf (aref *vpc-regs* i) 0))
  (setf (aref *vpc-regs* 0) #x11 (aref *vpc-regs* 1) #x11)
  nil)

(defun pce-update-irq ()
  "Reflect enabled IRQ sources (bit1=VDC IRQ1, bit2=Timer) onto HuC6280 m6502-irq."
  (let* ((raw (logior (if (/= *vdc-irq-line* 0) 2 0)
                      (logand *irq-status* 5)))
         (active (logandc2 raw *irq-disable*)))
    (declare (type u8 raw active))
    (setf (m6502-irq *cpu*) active))
  nil)

(defun pce-tick-cycles (n)
  "Advance PCE master timing by N CPU cycles (timer prescaler + scanline/VDC/VBlank)."
  (declare (type u32 n))
  (setq *cycles* (+ *cycles* n))
  ;; HuC6280 timer counts down every 1024 CPU cycles when enabled
  (when (/= *timer-enable* 0)
    (setq *timer-prescale* (+ *timer-prescale* n))
    (loop while (>= *timer-prescale* 1024) do
      (setq *timer-prescale* (- *timer-prescale* 1024))
      (if (= *timer-counter* 0)
          (progn
            (setq *timer-counter* *timer-reload*
                  *irq-status* (logior *irq-status* 4))
            (pce-update-irq))
          (setq *timer-counter* (- *timer-counter* 1)))))
  ;; Scanline timing (455 CPU cycles/line, 262 lines/frame)
  (setq *line-cyc* (+ *line-cyc* n))
  (loop while (>= *line-cyc* +line-cycles+) do
    (setq *line-cyc* (- *line-cyc* +line-cycles+))
    (when (< *scanline* +screen-h+)
      (when (= *scanline* 0) (vdc-byr-reload))
      (when (= (+ *scanline* 64) (logand (aref *vdc-regs* #x06) #x3FF))
        (vdc-raise #x04 #x04))          ; RCR scanline compare IRQ
      (vdc-render-line *scanline*)
      (vdc-byr-step))
    (setq *scanline* (+ *scanline* 1))
    (cond ((= *scanline* +screen-h+)
           (when (= (+ +screen-h+ 64) (logand (aref *vdc-regs* #x06) #x3FF))
             (vdc-raise #x04 #x04))     ; RCR compare at active-display end (line 240 -> RCR 304) [MESEN]
           (when (or (/= (logand (aref *vdc-regs* #x0F) #x10) 0) (= *vdc-satb-pend* 1))
             (vdc-run-satb-dma))        ; auto/pending VRAM->SATB DMA on VBlank
           (vdc-raise #x20 #x08)        ; VBlank IRQ
           (setq *frames* (+ *frames* 1) *frame-done* 1)
           (pce-frame))
          ((>= *scanline* (vce-frame-lines))
           (setq *scanline* 0))))
  nil)

;;; ---- the hardware page's registers that are more than a place -----------------------------------

(defun pce-psg-write (reg v)
  "HuC6280 6-channel wavetable/DDA/noise/LFO PSG register write [MAME src/devices/sound/c6280.cpp]"
  (declare (type u32 reg) (type u8 v))
  (let ((r (logand reg #xF))
        (ch *psg-ch*))
    (declare (type u8 r ch))
    (setq *io-latch* v)
    (setf (aref *psg-regs* r) v)
    (case r
      (0 (setq *psg-ch* (logand v 7)))
      (1 (setq *psg-main-bal* v))
      (2 (when (< ch 6)
           (setf (aref *psg-freq* ch) (logior (logand (aref *psg-freq* ch) #xF00) v))))
      (3 (when (< ch 6)
           (setf (aref *psg-freq* ch) (logior (logand (aref *psg-freq* ch) #x0FF) (ash (logand v #x0F) 8)))))
      (4 (when (< ch 6)
           (setf (aref *psg-ctrl* ch) v)
           ;; writing bits 7:6 = 01b resets waveform index to 0 [MAME c6280.cpp]
           (when (= (logand v #xC0) #x40)
             (setf (aref *psg-widx* ch) 0))))
      (5 (when (< ch 6) (setf (aref *psg-bal* ch) v)))
      (6 (when (< ch 6)
           (let ((s (logand v #x1F))
                 (ctrl (aref *psg-ctrl* ch)))
             (declare (type u8 s ctrl))
             (cond ((= (logand ctrl #xC0) #xC0)
                    (setf (aref *psg-dda* ch) s))
                   ((= (logand ctrl #xC0) #x00)
                    (let ((idx (aref *psg-widx* ch)))
                      (declare (type u8 idx))
                      (setf (aref *psg-wave* (+ (* ch 32) idx)) s
                            (aref *psg-widx* ch) (logand (+ idx 1) #x1F))))
                   (t nil)))))
      (7 (when (or (= ch 4) (= ch 5)) (setf (aref *psg-noise* ch) v)))
      (8 (setq *psg-lfo-freq* v))
      (9 (setq *psg-lfo-ctrl* v))
      (t nil)))
  nil)

(defun pce-timer-reload-write (v)
  (declare (type u8 v))
  (setq *io-latch* v *timer-reload* (logand v #x7F))
  nil)

(defun pce-timer-enable-write (v)
  (declare (type u8 v))
  (setq *io-latch* v)
  (let ((en (logand v 1)))
    (declare (type u8 en))
    (when (and (= *timer-enable* 0) (= en 1))
      (setq *timer-counter* *timer-reload* *timer-prescale* 0))
    (setq *timer-enable* en))
  nil)

(defun pce-joypad-read ()
  (let ((nib (if (/= (logand *joy-sel* 1) 0)
                 (logand *joy-pad* #xF)
                 (ash *joy-pad* -4))))
    (declare (type u8 nib))
    (logior #x30 (machine-model-value pce :region-bit) nib)))

(defun pce-joypad-write (v)
  (declare (type u8 v))
  (setq *io-latch* v *joy-sel* (logand v 3))
  nil)

(defun pce-irq-mask-write (v)
  (declare (type u8 v))
  (setq *io-latch* v *irq-disable* (logand v 7))
  (pce-update-irq))

(defun pce-irq-status-read ()
  (logior (logand *io-latch* #xF8)
          (if (/= *vdc-irq-line* 0) 2 0)
          (logand *irq-status* 5)))

(defun pce-irq-ack (v)
  (declare (type u8 v))
  (setq *io-latch* v *irq-status* (logand *irq-status* #xFB))
  (pce-update-irq))

(defun pce-unmapped-read ()
  (setq *pce-unmapped* (+ *pce-unmapped* 1))
  #xFF)

(defun pce-unmapped-write ()
  (setq *pce-unmapped* (+ *pce-unmapped* 1))
  nil)

;;; ---- the map: PCE-READ8, -WRITE8, -PEEK8, and the HuC6280's cycles over it -----------------------

;; a 384 KiB HuCard is split: its first 256 KiB at 0, its last 128 KiB from 40000h up. A >1 MiB banked HuCard
;; keeps 000000h..07FFFFh fixed and switches 080000h..0FFFFFh across four 512 KiB banks via writes to 001FF0h..001FF3h.
;; Each access of the CPU is a cycle, the devices moved after it.
(defbusmap pce (:bits 21 :sizes (8) :peek (8)
                :default (:read (pce-unmapped-read) :write (pce-unmapped-write) :peek #xFF)
                :for ((isa.m6502::m6502-bus :sizes (8) :after (pce-tick-cycles 1))))
  (hucard-bank     #x001FF0 #x000004 :access :wo :when (> *rom-size* #x100000)
                :write (setq *hucard-bank* (logand a 3)))
  (hucard-lo       #x000000 #x080000 :rom +rom-base+ :when (> *rom-size* #x100000) :share 100000)
  (hucard-hi       #x080000 #x080000 :rom +rom-base+ :from (+ #x80000 (* (the u32 *hucard-bank*) #x80000))
                :limit *rom-size* :when (> *rom-size* #x100000) :share 100000)
  (rom384-lo    #x000000 #x040000 :rom +rom-base+ :when (= *rom-size* #x60000) :share 100000)
  (rom384-hi    #x040000 #x0C0000 :rom +rom-base+ :from #x40000 :mirror #x20000 :when (= *rom-size* #x60000)
                :share 100000)
  (rom          #x000000 #x100000 :rom +rom-base+ :wraps *rom-size* :when (> *rom-size* 0) :share 600000)
  (no-rom       #x000000 #x100000 :rom +rom-base+ :mirror 1 :share 1)
  (rom-write    #x000000 #x100000 :write :ignored :access :wo :share 1)
  (bram         #x1EE000 #x002000 :ram +bram-base+ :share 1000)
  (ram-32k      #x1F0000 #x008000 :ram +ram-base+ :when (= (machine-model-value pce :ram-mirror) #x8000) :share 250000)
  (ram          #x1F0000 #x008000 :ram +ram-base+ :mirror #x2000 :when (= (machine-model-value pce :ram-mirror) #x2000)
                :share 250000)
  ;; the hardware page, bank FFh (SuperGrafx VPC at +0008h..+000Fh)
  (vpc          (:decode #x1FFC18 #x1FE008) :when (machine-model-has pce :vpc)
                :read (aref *vpc-regs* (logand a 7)) :write (setf (aref *vpc-regs* (logand a 7)) v))
  (vdc          #x1FE000 #x000400 :read (vdc-read8 off) :write (vdc-write8 off v))
  (vce          #x1FE400 #x000400 :read (vce-read8 (logand a #x1FFF)) :write (vce-write8 (logand a #x1FFF) v))
  ;; the sound chip is write only: a read gives the I/O latch
  (psg          #x1FE800 #x000400 :value *io-latch* :write (pce-psg-write off v) :peek #xFF)
  (timer        #x1FEC00 #x000400 :read (logior (logand *io-latch* #x80) (logand *timer-counter* #x7F)))
  (timer-reload (:decode #x1FFC01 #x1FEC00) :write (pce-timer-reload-write v))
  (timer-enable (:decode #x1FFC01 #x1FEC01) :write (pce-timer-enable-write v))
  (joypad       #x1FF000 #x000400 :read (pce-joypad-read) :write (pce-joypad-write v))
  (irq-mask     (:decode #x1FFC03 #x1FF402) :read (logior (logand *io-latch* #xF8) (logand *irq-disable* 7))
                :write (pce-irq-mask-write v))
  (irq-status   (:decode #x1FFC03 #x1FF403) :read (pce-irq-status-read) :write (pce-irq-ack v))
  (irq          #x1FF400 #x000400 :value *io-latch* :peek #xFF)
  (no-io        #x1FF800 #x000800 :read #xFF :write :ignored))

;;; ---- XSPE_M6502_BUS hooks (cycle-by-cycle) -------------------------------------------------

(defun m6502-bus-peek8 (pa)
  (declare (type u32 pa))
  (pce-peek8 pa))

(defun m6502-bus-idle ()
  (pce-tick-cycles 1)
  nil)
