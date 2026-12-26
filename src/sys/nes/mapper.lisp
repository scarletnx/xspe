;;;; mapper.lisp - the cartridge's mapper: its PRG and CHR banks, its PRG RAM, its nametable wiring, its IRQs and audio.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [NESDEV] "NROM", "MMC1", "UxROM", "CNROM", "MMC3", "MMC6", "MMC5", "AxROM",
;;;; "VRC2 and VRC4", "VRC6", "VRC7", "Sunsoft FME-7", "Mirroring"; [MESEN].
;;;; The CPU sees PRG ROM through four 8 KiB windows at $8000, $A000, $C000 and
;;;; $E000 and PRG RAM (or banked ROM on FME-7) at $6000; the PPU sees CHR
;;;; through eight 1 KiB windows at $0000-$1FFF.
;;;;
;;;; - NROM (0): 16 KiB of PRG mirrored or 32 KiB; 8 KiB of CHR.
;;;; - MMC1 (1): 5-bit shift register with consecutive-cycle write filter; PRG
;;;;   modes 0-3, CHR 8K/4K, SUROM 512 KiB PRG, SOROM/SXROM 16/32 KiB PRG RAM.
;;;; - UxROM (2): 16 KiB switchable PRG at $8000, last 16 KiB fixed at $C000.
;;;; - CNROM (3): 8 KiB switchable CHR bank.
;;;; - MMC3 (4): 8K PRG + 2K/1K CHR banking, A12 rising-edge scanline IRQ (Rev B
;;;;   normal and Rev A alternate via NES 2.0 submapper 4), MMC6 internal 1 KiB
;;;;   PRG RAM via NES 2.0 submapper 1.
;;;; - MMC5 (5): PRG modes 0-3 (ROM/RAM), CHR modes 0-3 (separate A/B banks),
;;;;   1 KiB ExRAM (modes 0-3, ExGrafix per-tile attributes & 4K CHR bank),
;;;;   per-quadrant nametables + fill mode, vertical split, 8x8 multiplier,
;;;;   scanline IRQ counter, 2 pulse channels + PCM DAC.
;;;; - AxROM (7): 32 KiB PRG bank + single-screen nametable select.
;;;; - VRC2/VRC4 (21, 22, 23, 25): 8K PRG banking (with VRC4 swap mode), 8x1K
;;;;   CHR banking (VRC2a >> 1), mirroring, VRC4 cycle/scanline IRQ.
;;;; - VRC6 (24, 26): 16K+8K PRG banking, CHR modes 0-3, mirroring, VRC IRQ,
;;;;   2 pulse + 1 sawtooth expansion audio channels.
;;;; - FME-7 / Sunsoft 5B (69): command/parameter banking ($6000 RAM/ROM, 3x8K
;;;;   PRG, 8x1K CHR), mirroring, 16-bit CPU-cycle IRQ, 3-channel 5B audio.
;;;; - VRC7 (85): 3x8K PRG banking, 8x1K CHR banking, mirroring, VRC IRQ
;;;;   (YM2413 FM audio is noted once if written and not yet described).

(in-package :sys.nes)

(declaim (type (simple-array u32 (4)) *prg-map*)
         (type (simple-array u32 (8)) *chr-map* *mmc3-r* *mmc5-chr-bg-map*)
         (type u8 *mmc1-shift* *mmc1-control* *mmc1-chr0* *mmc1-chr1* *mmc1-prg*
               *mmc3-select* *mmc3-ram* *mmc3-rev-a*
               *irq-latch* *irq-count* *irq-reload* *irq-on* *a12*)
         (type u64 *mmc1-last* *a12-low-at*))
(defparameter *prg-map* (make-array 4 :element-type 'u32 :initial-element 0))
(defparameter *chr-map* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *mmc1-shift* #x10)
(defparameter *mmc1-control* #x0C)
(defparameter *mmc1-chr0* 0)
(defparameter *mmc1-chr1* 0)
(defparameter *mmc1-prg* 0)
(defparameter *mmc1-last* 0)
(defparameter *mmc3-r* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *mmc3-select* 0)
(defparameter *mmc3-ram* #x80)
(defparameter *mmc3-rev-a* 0)           ; 1: NEC MMC3 Rev A alt IRQ behaviour (NES 2.0 submapper 4)
(defparameter *irq-latch* 0)
(defparameter *irq-count* 0)
(defparameter *irq-reload* 0)
(defparameter *irq-on* 0)
(defparameter *a12* 0)
(defparameter *a12-low-at* 0)

;; MMC5 (mapper 5) state [NESDEV "MMC5"; MESEN]
(declaim (type (simple-array u8 (1024)) *mmc5-exram*)
         (type (simple-array u8 (4)) *mmc5-prg* *mmc5-prg-is-ram*)
         (type (simple-array u16 (8)) *mmc5-chr-a*)
         (type (simple-array u16 (4)) *mmc5-chr-b*)
         (type u8 *mmc5-prg-mode* *mmc5-chr-mode* *mmc5-ram-prot1* *mmc5-ram-prot2*
               *mmc5-exram-mode* *mmc5-nt-map* *mmc5-fill-tile* *mmc5-fill-attr*
               *mmc5-prg-ram-bank* *mmc5-chr-hi* *mmc5-last-chr*
               *mmc5-split-ctrl* *mmc5-split-scroll* *mmc5-split-bank*
               *mmc5-irq-cmp* *mmc5-irq-en* *mmc5-irq-pend* *mmc5-in-frame*
               *mmc5-mul-a* *mmc5-mul-b* *mmc5-spr-fetch* *mmc5-bg-fetch*
               *mmc5-ex-tile* *mmc5-split-in* *mmc5-split-y* *mmc5-bg-col* *mmc5-split-col*
               *mmc5-aud-en* *mmc5-pcm-ctrl* *mmc5-pcm-dac*)
         (type u16 *mmc5-scanline* *mmc5-fc-div*)
         (type (simple-array u8 (2)) *mmc5-p-ctrl* *mmc5-p-len* *mmc5-p-env-start*
               *mmc5-p-env-div* *mmc5-p-env-decay* *mmc5-p-step*)
         (type (simple-array u16 (2)) *mmc5-p-period* *mmc5-p-timer*)
         (type (simple-array u8 (32)) *mmc5-len-tbl*))
(defparameter *mmc5-exram* (make-array 1024 :element-type 'u8 :initial-element 0))
(defparameter *mmc5-prg* (make-array 4 :element-type 'u8 :initial-element 0))
(defparameter *mmc5-prg-is-ram* (make-array 4 :element-type 'u8 :initial-element 0))
(defparameter *mmc5-chr-a* (make-array 8 :element-type 'u16 :initial-element 0))
(defparameter *mmc5-chr-b* (make-array 4 :element-type 'u16 :initial-element 0))
(defparameter *mmc5-chr-bg-map* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *mmc5-prg-mode* 3)
(defparameter *mmc5-chr-mode* 0)
(defparameter *mmc5-ram-prot1* 0)
(defparameter *mmc5-ram-prot2* 0)
(defparameter *mmc5-exram-mode* 0)
(defparameter *mmc5-nt-map* 0)
(defparameter *mmc5-fill-tile* 0)
(defparameter *mmc5-fill-attr* 0)
(defparameter *mmc5-prg-ram-bank* 0)
(defparameter *mmc5-chr-hi* 0)
(defparameter *mmc5-last-chr* 0)
(defparameter *mmc5-split-ctrl* 0)
(defparameter *mmc5-split-scroll* 0)
(defparameter *mmc5-split-bank* 0)
(defparameter *mmc5-irq-cmp* 0)
(defparameter *mmc5-irq-en* 0)
(defparameter *mmc5-irq-pend* 0)
(defparameter *mmc5-in-frame* 0)
(defparameter *mmc5-scanline* 0)
(defparameter *mmc5-mul-a* #xFF)
(defparameter *mmc5-mul-b* #xFF)
(defparameter *mmc5-spr-fetch* 0)
(defparameter *mmc5-bg-fetch* 0)
(defparameter *mmc5-ex-tile* 0)
(defparameter *mmc5-split-in* 0)
(defparameter *mmc5-split-y* 0)
(defparameter *mmc5-bg-col* 0)
(defparameter *mmc5-split-col* 0)
(defparameter *mmc5-aud-en* 0)
(defparameter *mmc5-pcm-ctrl* 0)
(defparameter *mmc5-pcm-dac* 0)
(defparameter *mmc5-fc-div* 0)
(defparameter *mmc5-p-ctrl* (make-array 2 :element-type 'u8 :initial-element 0))
(defparameter *mmc5-p-len* (make-array 2 :element-type 'u8 :initial-element 0))
(defparameter *mmc5-p-env-start* (make-array 2 :element-type 'u8 :initial-element 0))
(defparameter *mmc5-p-env-div* (make-array 2 :element-type 'u8 :initial-element 0))
(defparameter *mmc5-p-env-decay* (make-array 2 :element-type 'u8 :initial-element 0))
(defparameter *mmc5-p-step* (make-array 2 :element-type 'u8 :initial-element 0))
(defparameter *mmc5-p-period* (make-array 2 :element-type 'u16 :initial-element 0))
(defparameter *mmc5-p-timer* (make-array 2 :element-type 'u16 :initial-element 0))
(defparameter *mmc5-len-tbl*
  (make-array 32 :element-type 'u8 :initial-contents
              '(10 254 20 2 40 4 80 6 160 8 60 10 14 12 26 14
                12 16 24 18 48 20 96 22 192 24 72 26 16 28 32 30)))

;; Shared VRC IRQ & banking state (VRC2/4/6/7 and FME-7 CHR reuse) [NESDEV; MESEN]
(declaim (type u8 *vrc-irq-latch* *vrc-irq-count* *vrc-irq-en* *vrc-irq-en-after* *vrc-irq-mode*
               *vrc-prg0* *vrc-prg1* *vrc-prg2* *vrc-prg-mode* *vrc-wram-en*
               *vrc6-ppu-mode* *vrc6-aud-ctrl* *vrc6-saw-rate* *vrc6-saw-en*
               *vrc6-saw-acc* *vrc6-saw-step* *vrc7-audio-warned*)
         (type s16 *vrc-irq-pre*)
         (type u16 *vrc6-saw-period* *vrc6-saw-timer*)
         (type (simple-array u16 (8)) *vrc-chr*)
         (type (simple-array u8 (2)) *vrc6-p-ctrl* *vrc6-p-en* *vrc6-p-step*)
         (type (simple-array u16 (2)) *vrc6-p-period* *vrc6-p-timer*))
(defparameter *vrc-irq-latch* 0)
(defparameter *vrc-irq-count* 0)
(defparameter *vrc-irq-en* 0)
(defparameter *vrc-irq-en-after* 0)
(defparameter *vrc-irq-mode* 0)
(defparameter *vrc-irq-pre* 341)
(defparameter *vrc-prg0* 0)
(defparameter *vrc-prg1* 0)
(defparameter *vrc-prg2* 0)
(defparameter *vrc-prg-mode* 0)
(defparameter *vrc-wram-en* 0)
(defparameter *vrc-chr* (make-array 8 :element-type 'u16 :initial-element 0))
(defparameter *vrc6-ppu-mode* 0)
(defparameter *vrc6-aud-ctrl* 0)
(defparameter *vrc6-p-ctrl* (make-array 2 :element-type 'u8 :initial-element 0))
(defparameter *vrc6-p-en* (make-array 2 :element-type 'u8 :initial-element 0))
(defparameter *vrc6-p-step* (make-array 2 :element-type 'u8 :initial-element 15))
(defparameter *vrc6-p-period* (make-array 2 :element-type 'u16 :initial-element 0))
(defparameter *vrc6-p-timer* (make-array 2 :element-type 'u16 :initial-element 0))
(defparameter *vrc6-saw-rate* 0)
(defparameter *vrc6-saw-en* 0)
(defparameter *vrc6-saw-acc* 0)
(defparameter *vrc6-saw-step* 0)
(defparameter *vrc6-saw-period* 0)
(defparameter *vrc6-saw-timer* 0)
(defparameter *vrc7-audio-warned* 0)

;; Sunsoft FME-7 / 5B (mapper 69) state [NESDEV "Sunsoft FME-7", "Sunsoft 5B audio"; MESEN]
(declaim (type u8 *fme7-cmd* *fme7-prg0* *fme7-irq-ctrl* *s5b-reg* *s5b-div*)
         (type u16 *fme7-irq-count*)
         (type (simple-array u8 (16)) *s5b-regs* *s5b-vol-tbl*)
         (type (simple-array u16 (3)) *s5b-timer*)
         (type (simple-array u8 (3)) *s5b-out*))
(defparameter *fme7-cmd* 0)
(defparameter *fme7-prg0* 0)
(defparameter *fme7-irq-ctrl* 0)
(defparameter *fme7-irq-count* 0)
(defparameter *s5b-reg* 0)
(defparameter *s5b-div* 0)
(defparameter *s5b-regs* (make-array 16 :element-type 'u8 :initial-element 0))
(defparameter *s5b-timer* (make-array 3 :element-type 'u16 :initial-element 0))
(defparameter *s5b-out* (make-array 3 :element-type 'u8 :initial-element 0))
;; 1.5 dB/step logarithmic DAC table for Sunsoft 5B (0..181) [NESDEV "Sunsoft 5B audio"; MESEN]
(defparameter *s5b-vol-tbl*
  (make-array 16 :element-type 'u8 :initial-contents
              '(0 1 2 3 4 6 8 11 16 23 32 45 64 90 128 181)))

;;; ---- window helpers -----------------------------------------------------------------------------------

(defun prg-window (w bank)
  "PRG window W (8 KiB at $8000 + W x $2000) onto 8 KiB bank BANK, wrapped to the ROM's size"
  (declare (type u8 w) (type u32 bank))
  (setf (aref *prg-map* w) (mod (* bank 8192) *prg-size*))
  nil)

(defun chr-window (w bank)
  "CHR window W (1 KiB at W x $400) onto 1 KiB bank BANK, wrapped to the CHR's size"
  (declare (type u8 w) (type u32 bank))
  (setf (aref *chr-map* w) (mod (* bank 1024) *chr-size*))
  nil)

(defun mmc5-chr-bg-window (w bank)
  "MMC5 background CHR window W (1 KiB) onto 1 KiB bank BANK"
  (declare (type u8 w) (type u32 bank))
  (setf (aref *mmc5-chr-bg-map* w) (mod (* bank 1024) *chr-size*))
  nil)

;;; ---- shared VRC IRQ engine (VRC4, VRC6, VRC7) [NESDEV "VRC IRQ"; MESEN] -------------------------------

(defun vrc-irq-control (v)
  (declare (type u8 v))
  (setq *vrc-irq-en-after* (logand v 1)
        *vrc-irq-en* (logand (ash v -1) 1)
        *vrc-irq-mode* (logand (ash v -2) 1))
  (irq-set +irq-mapper+ 0)
  (when (= *vrc-irq-en* 1)
    (setq *vrc-irq-count* *vrc-irq-latch* *vrc-irq-pre* 341))
  nil)

(defun vrc-irq-ack ()
  (irq-set +irq-mapper+ 0)
  (setq *vrc-irq-en* *vrc-irq-en-after*)
  nil)

(defun vrc-irq-clock ()
  (if (= *vrc-irq-count* #xFF)
      (progn (setq *vrc-irq-count* *vrc-irq-latch*) (irq-set +irq-mapper+ 1))
      (setq *vrc-irq-count* (+ *vrc-irq-count* 1)))
  nil)

(defun vrc-irq-step ()
  (when (= *vrc-irq-en* 1)
    (if (= *vrc-irq-mode* 1)
        (vrc-irq-clock)
        (progn
          (setq *vrc-irq-pre* (- *vrc-irq-pre* 3))
          (when (<= *vrc-irq-pre* 0)
            (setq *vrc-irq-pre* (+ *vrc-irq-pre* 341))
            (vrc-irq-clock)))))
  nil)

;;; ---- bank layout updates per mapper -------------------------------------------------------------------

(defun mmc5-set-prg-slot (w reg mask is-rom)
  "map MMC5 8K window W from bank REG (masked by MASK): ROM when IS-ROM=1, else PRG-RAM"
  (declare (type u8 w reg mask is-rom))
  (if (= is-rom 1)
      (progn (setf (aref *mmc5-prg-is-ram* w) 0)
             (prg-window w (logand reg mask)))
      (progn (setf (aref *mmc5-prg-is-ram* w) 1)
             (setf (aref *prg-map* w)
                   (if (> *prg-ram-size* 0) (mod (* (logand reg 7) 8192) *prg-ram-size*) 0))))
  nil)

(defun mmc5-banks ()
  "MMC5 PRG and CHR windows from $5100/$5101 and $5114-$512B [NESDEV \"MMC5\"; MESEN]"
  (let ((r4 (aref *mmc5-prg* 0)) (r5 (aref *mmc5-prg* 1))
        (r6 (aref *mmc5-prg* 2)) (r7 (aref *mmc5-prg* 3)))
    (declare (type u8 r4 r5 r6 r7))
    (case *mmc5-prg-mode*
      (0 (let ((b (logand r7 #x7C)))
           (declare (type u8 b))
           (dotimes (w 4) (mmc5-set-prg-slot w (+ b w) #x7F 1))))
      (1 (let ((b0 (logand r5 #x7E)) (rom0 (if (logbitp 7 r5) 1 0)) (b1 (logand r7 #x7E)))
           (declare (type u8 b0 rom0 b1))
           (mmc5-set-prg-slot 0 b0 #x7F rom0)
           (mmc5-set-prg-slot 1 (+ b0 1) #x7F rom0)
           (mmc5-set-prg-slot 2 b1 #x7F 1)
           (mmc5-set-prg-slot 3 (+ b1 1) #x7F 1)))
      (2 (let ((b0 (logand r5 #x7E)) (rom0 (if (logbitp 7 r5) 1 0)))
           (declare (type u8 b0 rom0))
           (mmc5-set-prg-slot 0 b0 #x7F rom0)
           (mmc5-set-prg-slot 1 (+ b0 1) #x7F rom0)
           (mmc5-set-prg-slot 2 r6 #x7F (if (logbitp 7 r6) 1 0))
           (mmc5-set-prg-slot 3 r7 #x7F 1)))
      (t (mmc5-set-prg-slot 0 r4 #x7F (if (logbitp 7 r4) 1 0))
         (mmc5-set-prg-slot 1 r5 #x7F (if (logbitp 7 r5) 1 0))
         (mmc5-set-prg-slot 2 r6 #x7F (if (logbitp 7 r6) 1 0))
         (mmc5-set-prg-slot 3 r7 #x7F 1))))
  ;; CHR Set A (sprites / 8x8 BG) and Set B (8x16 BG)
  (case *mmc5-chr-mode*
    (0 (let ((a7 (* (aref *mmc5-chr-a* 7) 8)) (b3 (* (aref *mmc5-chr-b* 3) 8)))
         (declare (type u32 a7 b3))
         (dotimes (w 8) (chr-window w (+ a7 w)) (mmc5-chr-bg-window w (+ b3 w)))))
    (1 (let ((a3 (* (aref *mmc5-chr-a* 3) 4)) (a7 (* (aref *mmc5-chr-a* 7) 4))
             (b3 (* (aref *mmc5-chr-b* 3) 4)))
         (declare (type u32 a3 a7 b3))
         (dotimes (w 4)
           (chr-window w (+ a3 w)) (chr-window (+ w 4) (+ a7 w))
           (mmc5-chr-bg-window w (+ b3 w)) (mmc5-chr-bg-window (+ w 4) (+ b3 w)))))
    (2 (let ((a1 (* (aref *mmc5-chr-a* 1) 2)) (a3 (* (aref *mmc5-chr-a* 3) 2))
             (a5 (* (aref *mmc5-chr-a* 5) 2)) (a7 (* (aref *mmc5-chr-a* 7) 2))
             (b1 (* (aref *mmc5-chr-b* 1) 2)) (b3 (* (aref *mmc5-chr-b* 3) 2)))
         (declare (type u32 a1 a3 a5 a7 b1 b3))
         (chr-window 0 a1) (chr-window 1 (+ a1 1)) (chr-window 2 a3) (chr-window 3 (+ a3 1))
         (chr-window 4 a5) (chr-window 5 (+ a5 1)) (chr-window 6 a7) (chr-window 7 (+ a7 1))
         (mmc5-chr-bg-window 0 b1) (mmc5-chr-bg-window 1 (+ b1 1))
         (mmc5-chr-bg-window 2 b3) (mmc5-chr-bg-window 3 (+ b3 1))
         (mmc5-chr-bg-window 4 b1) (mmc5-chr-bg-window 5 (+ b1 1))
         (mmc5-chr-bg-window 6 b3) (mmc5-chr-bg-window 7 (+ b3 1))))
    (t (dotimes (w 8) (chr-window w (aref *mmc5-chr-a* w)))
       (dotimes (w 4)
         (mmc5-chr-bg-window w (aref *mmc5-chr-b* w))
         (mmc5-chr-bg-window (+ w 4) (aref *mmc5-chr-b* w)))))
  nil)

(defun vrc24-banks (last8)
  (declare (type u32 last8))
  (if (= *vrc-prg-mode* 1)
      (progn (prg-window 0 (- last8 1)) (prg-window 2 *vrc-prg0*))
      (progn (prg-window 0 *vrc-prg0*) (prg-window 2 (- last8 1))))
  (prg-window 1 *vrc-prg1*)
  (prg-window 3 last8)
  (dotimes (w 8)
    (let ((b (aref *vrc-chr* w)))
      (declare (type u32 b))
      ;; VRC2a (mapper 22) ignores bit 0 of the CHR bank number [NESDEV "VRC2 and VRC4"; MESEN]
      (chr-window w (if (= *mapper* 22) (ash b -1) b))))
  nil)

(defun vrc6-banks (last8)
  (declare (type u32 last8))
  (prg-window 0 (* *vrc-prg0* 2))
  (prg-window 1 (+ (* *vrc-prg0* 2) 1))
  (prg-window 2 *vrc-prg1*)
  (prg-window 3 last8)
  (let ((mode (logand *vrc6-ppu-mode* 3)) (bit5 (if (logbitp 5 *vrc6-ppu-mode*) 1 0)))
    (declare (type u8 mode bit5))
    (case mode
      (0 (dotimes (w 8) (chr-window w (aref *vrc-chr* w))))
      (1 (dotimes (k 4)
           (let ((b (if (= bit5 1) (logand (aref *vrc-chr* k) #xFE) (* (aref *vrc-chr* k) 2))))
             (declare (type u32 b))
             (chr-window (* k 2) b)
             (chr-window (+ (* k 2) 1) (+ b 1)))))
      (t (dotimes (w 4) (chr-window w (aref *vrc-chr* w)))
         (dotimes (k 2)
           (let ((b (if (= bit5 1) (logand (aref *vrc-chr* (+ 4 k)) #xFE) (* (aref *vrc-chr* (+ 4 k)) 2))))
             (declare (type u32 b))
             (chr-window (+ 4 (* k 2)) b)
             (chr-window (+ 5 (* k 2)) (+ b 1)))))))
  nil)

(defun fme7-banks (last8)
  (declare (type u32 last8))
  (prg-window 0 *vrc-prg0*)
  (prg-window 1 *vrc-prg1*)
  (prg-window 2 *vrc-prg2*)
  (prg-window 3 last8)
  (dotimes (w 8) (chr-window w (aref *vrc-chr* w)))
  nil)

(defun mapper-banks ()
  "the windows from the mapper's registers"
  (let ((last8 (- (floor *prg-size* 8192) 1)))
    (declare (type u32 last8))
    (case *mapper*
      (1 (let* ((mode (logand (ash *mmc1-control* -2) 3))
                (big (if (> *prg-size* 262144) (* (logand *mmc1-chr0* #x10) 2) 0))   ; 256 KiB half, in 8 KiB banks
                (p (logand *mmc1-prg* 15)) (top (+ big 30)))
           (declare (type u32 mode big p top))
           (case mode
             ((0 1) (dotimes (w 4) (prg-window w (+ big (* (logand p 14) 2) w))))
             (2 (prg-window 0 big) (prg-window 1 (+ big 1))
                (prg-window 2 (+ big (* p 2))) (prg-window 3 (+ big (* p 2) 1)))
             (t (prg-window 0 (+ big (* p 2))) (prg-window 1 (+ big (* p 2) 1))
                (prg-window 2 (min top (- last8 1))) (prg-window 3 (min (+ top 1) last8))))
           (if (logbitp 4 *mmc1-control*)
               (dotimes (w 4) (chr-window w (+ (* *mmc1-chr0* 4) w)) (chr-window (+ w 4) (+ (* *mmc1-chr1* 4) w)))
               (dotimes (w 8) (chr-window w (+ (* (logand *mmc1-chr0* #x1E) 4) w))))
           (setq *mirror* (case (logand *mmc1-control* 3) (0 3) (1 4) (2 1) (t 0)))))
      (4 (let ((swap (logbitp 6 *mmc3-select*)) (inv (if (logbitp 7 *mmc3-select*) 4 0)))
           (prg-window (if swap 2 0) (aref *mmc3-r* 6))
           (prg-window 1 (aref *mmc3-r* 7))
           (prg-window (if swap 0 2) (- last8 1))
           (prg-window 3 last8)
           (chr-window (logxor 0 inv) (logand (aref *mmc3-r* 0) #xFE))
           (chr-window (logxor 1 inv) (logior (aref *mmc3-r* 0) 1))
           (chr-window (logxor 2 inv) (logand (aref *mmc3-r* 1) #xFE))
           (chr-window (logxor 3 inv) (logior (aref *mmc3-r* 1) 1))
           (dotimes (k 4) (chr-window (logxor (+ 4 k) inv) (aref *mmc3-r* (+ 2 k))))))
      (5 (mmc5-banks))
      ((21 22 23 25) (vrc24-banks last8))
      ((24 26) (vrc6-banks last8))
      ((69 85) (fme7-banks last8))
      (t nil)))
  nil)

(defun mapper-power-on ()
  "the mapper's registers at power on, and the windows they give"
  (setq *mmc1-shift* #x10 *mmc1-control* #x0C *mmc1-chr0* 0 *mmc1-chr1* 0 *mmc1-prg* 0 *mmc1-last* 0
        *mmc3-select* 0 *mmc3-ram* #x80 *mmc3-rev-a* (if (and (= *mapper* 4) (= *submapper* 4)) 1 0)
        *irq-latch* 0 *irq-count* 0 *irq-reload* 0 *irq-on* 0
        *a12* 0 *a12-low-at* 0
        *mmc5-prg-mode* 3 *mmc5-chr-mode* 0 *mmc5-ram-prot1* 0 *mmc5-ram-prot2* 0
        *mmc5-exram-mode* 0 *mmc5-nt-map* 0 *mmc5-fill-tile* 0 *mmc5-fill-attr* 0
        *mmc5-prg-ram-bank* 0 *mmc5-chr-hi* 0 *mmc5-last-chr* 0
        *mmc5-split-ctrl* 0 *mmc5-split-scroll* 0 *mmc5-split-bank* 0
        *mmc5-irq-cmp* 0 *mmc5-irq-en* 0 *mmc5-irq-pend* 0 *mmc5-in-frame* 0 *mmc5-scanline* 0
        *mmc5-mul-a* #xFF *mmc5-mul-b* #xFF *mmc5-spr-fetch* 0 *mmc5-bg-fetch* 0
        *mmc5-ex-tile* 0 *mmc5-split-in* 0 *mmc5-split-y* 0 *mmc5-bg-col* 0 *mmc5-split-col* 0
        *mmc5-aud-en* 0 *mmc5-pcm-ctrl* 0 *mmc5-pcm-dac* 0 *mmc5-fc-div* 0
        *vrc-irq-latch* 0 *vrc-irq-count* 0 *vrc-irq-en* 0 *vrc-irq-en-after* 0
        *vrc-irq-mode* 0 *vrc-irq-pre* 341
        *vrc-prg0* 0 *vrc-prg1* 0 *vrc-prg2* 0 *vrc-prg-mode* 0 *vrc-wram-en* 0
        *vrc6-ppu-mode* 0 *vrc6-aud-ctrl* 0 *vrc6-saw-rate* 0 *vrc6-saw-en* 0
        *vrc6-saw-acc* 0 *vrc6-saw-step* 0 *vrc6-saw-period* 0 *vrc6-saw-timer* 0
        *vrc7-audio-warned* 0
        *fme7-cmd* 0 *fme7-prg0* 0 *fme7-irq-ctrl* 0 *fme7-irq-count* 0
        *s5b-reg* 0 *s5b-div* 0)
  (dotimes (k 8)
    (setf (aref *mmc3-r* k) 0 (aref *mmc5-chr-a* k) k (aref *vrc-chr* k) k))
  (dotimes (k 4)
    (setf (aref *mmc5-prg* k) (if (= k 3) #xFF 0)
          (aref *mmc5-prg-is-ram* k) 0
          (aref *mmc5-chr-b* k) k))
  (dotimes (k 1024) (setf (aref *mmc5-exram* k) 0))
  (dotimes (k 2)
    (setf (aref *mmc5-p-ctrl* k) 0 (aref *mmc5-p-len* k) 0 (aref *mmc5-p-env-start* k) 0
          (aref *mmc5-p-env-div* k) 0 (aref *mmc5-p-env-decay* k) 0 (aref *mmc5-p-step* k) 0
          (aref *mmc5-p-period* k) 0 (aref *mmc5-p-timer* k) 0
          (aref *vrc6-p-ctrl* k) 0 (aref *vrc6-p-en* k) 0 (aref *vrc6-p-step* k) 15
          (aref *vrc6-p-period* k) 0 (aref *vrc6-p-timer* k) 0))
  (dotimes (k 16) (setf (aref *s5b-regs* k) 0))
  (setf (aref *s5b-regs* 7) #x3F)
  (dotimes (k 3) (setf (aref *s5b-timer* k) 0 (aref *s5b-out* k) 0))
  ;; NROM, UxROM, CNROM: the first banks, the last 16 KiB at $C000; AxROM: bank 0 (32 KiB) + one-screen lower
  (let ((last8 (- (floor *prg-size* 8192) 1)))
    (declare (type u32 last8))
    (if (= *mapper* 7)
        (progn (dotimes (w 4) (prg-window w w))
               (setq *mirror* 3))
        (progn (prg-window 0 0) (prg-window 1 1) (prg-window 2 (- last8 1)) (prg-window 3 last8))))
  (dotimes (w 8) (chr-window w w) (mmc5-chr-bg-window w w))
  (mapper-banks)
  nil)

;;; ---- MMC1 & MMC3 devices ------------------------------------------------------------------------------

;; MMC1's registers, by address bits 13-14: what the fifth write of the shift register fills
(defdevice mmc1 :size 4 :width 8)
(defdevreg mmc1 control #x0 :place *mmc1-control*)
(defdevreg mmc1 chr0    #x1 :place *mmc1-chr0*)
(defdevreg mmc1 chr1    #x2 :place *mmc1-chr1*)
(defdevreg mmc1 prg     #x3 :place *mmc1-prg*)
(define-device-access mmc1 :read mmc1-reg-read :write mmc1-reg-write)

;; MMC3's registers: two at each 8 KiB from $8000, the even and the odd addresses (offset: bits 13-14, then bit 0)
(defdevice mmc3 :size 8 :width 8)
(defdevreg mmc3 bank-select #x0 :place *mmc3-select* :write ((mapper-banks)))
(defdevreg mmc3 bank-data   #x1 :place (aref *mmc3-r* (logand *mmc3-select* 7)) :write ((mapper-banks)))
(defdevreg mmc3 mirroring   #x2 :access :wo :keep 0
  :write ((unless (= *mirror* 2) (setq *mirror* (if (logbitp 0 v) 0 1)))))
(defdevreg mmc3 prg-ram     #x3 :access :wo :keep 0
  :write ((when (or (/= *submapper* 1) (logbitp 5 *mmc3-select*)) (setq *mmc3-ram* v))))
(defdevreg mmc3 irq-latch   #x4 :access :wo :place *irq-latch*)
(defdevreg mmc3 irq-reload  #x5 :access :wo :keep 0 :write ((setq *irq-count* 0 *irq-reload* 1)))
(defdevreg mmc3 irq-disable #x6 :access :wo :keep 0 :write ((setq *irq-on* 0) (irq-set +irq-mapper+ 0)))
(defdevreg mmc3 irq-enable  #x7 :access :wo :keep 0 :write ((setq *irq-on* 1)))
(define-device-access mmc3 :read mmc3-reg-read :write mmc3-reg-write)

;;; ---- MMC5 registers & expansion audio [NESDEV "MMC5", "MMC5 audio"; MESEN] ----------------------------

(defun mmc5-reg-write (a v)
  "MMC5 register & ExRAM writes ($5000-$5FFF)"
  (declare (type u16 a) (type u8 v))
  (cond
    ;; Pulse 1 ($5000-$5003) and Pulse 2 ($5004-$5007)
    ((and (>= a #x5000) (<= a #x5007))
     (let ((ch (if (>= a #x5004) 1 0)) (r (logand a 3)))
       (declare (type u8 ch r))
       (case r
         (0 (setf (aref *mmc5-p-ctrl* ch) v))
         (2 (setf (aref *mmc5-p-period* ch) (logior (logand (aref *mmc5-p-period* ch) #x700) v)))
         (3 (setf (aref *mmc5-p-period* ch) (logior (logand (aref *mmc5-p-period* ch) #xFF) (ash (logand v 7) 8))
                  (aref *mmc5-p-env-start* ch) 1
                  (aref *mmc5-p-step* ch) 0)
            (when (logbitp ch *mmc5-aud-en*)
              (setf (aref *mmc5-p-len* ch) (aref *mmc5-len-tbl* (ash v -3)))))
         (t nil))))
    ((= a #x5010) (setq *mmc5-pcm-ctrl* v))
    ((= a #x5011) (when (and (= (logand *mmc5-pcm-ctrl* 1) 0) (/= v 0)) (setq *mmc5-pcm-dac* v)))
    ((= a #x5015)
     (setq *mmc5-aud-en* (logand v 3))
     (unless (logbitp 0 v) (setf (aref *mmc5-p-len* 0) 0))
     (unless (logbitp 1 v) (setf (aref *mmc5-p-len* 1) 0)))
    ((= a #x5100) (setq *mmc5-prg-mode* (logand v 3)) (mmc5-banks))
    ((= a #x5101) (setq *mmc5-chr-mode* (logand v 3)) (mmc5-banks))
    ((= a #x5102) (setq *mmc5-ram-prot1* (logand v 3)))
    ((= a #x5103) (setq *mmc5-ram-prot2* (logand v 3)))
    ((= a #x5104) (setq *mmc5-exram-mode* (logand v 3)))
    ((= a #x5105) (setq *mmc5-nt-map* v))
    ((= a #x5106) (setq *mmc5-fill-tile* v))
    ((= a #x5107) (setq *mmc5-fill-attr* (* (logand v 3) #x55)))
    ((= a #x5113) (setq *mmc5-prg-ram-bank* (logand v 7)))
    ((and (>= a #x5114) (<= a #x5117))
     (setf (aref *mmc5-prg* (- a #x5114)) v)
     (mmc5-banks))
    ((and (>= a #x5120) (<= a #x5127))
     (setf (aref *mmc5-chr-a* (- a #x5120)) (logior (ash *mmc5-chr-hi* 8) v))
     (setq *mmc5-last-chr* 0)
     (mmc5-banks))
    ((and (>= a #x5128) (<= a #x512B))
     (setf (aref *mmc5-chr-b* (- a #x5128)) (logior (ash *mmc5-chr-hi* 8) v))
     (setq *mmc5-last-chr* 1)
     (mmc5-banks))
    ((= a #x5130) (setq *mmc5-chr-hi* (logand v 3)))
    ((= a #x5200) (setq *mmc5-split-ctrl* v))
    ((= a #x5201) (setq *mmc5-split-scroll* v))
    ((= a #x5202) (setq *mmc5-split-bank* v))
    ((= a #x5203) (setq *mmc5-irq-cmp* v))
    ((= a #x5204)
     (setq *mmc5-irq-en* (if (logbitp 7 v) 1 0))
     (irq-set +irq-mapper+ (if (and (= *mmc5-irq-en* 1) (= *mmc5-irq-pend* 1)) 1 0)))
    ((= a #x5205) (setq *mmc5-mul-a* v))
    ((= a #x5206) (setq *mmc5-mul-b* v))
    ((and (>= a #x5C00) (<= a #x5FFF))
     (cond ((= *mmc5-exram-mode* 2) (setf (aref *mmc5-exram* (logand a #x3FF)) v))
           ((< *mmc5-exram-mode* 2)
            ;; In modes 0-1, ExRAM writes only take effect while rendering; outside rendering 0 is written [MESEN]
            (setf (aref *mmc5-exram* (logand a #x3FF)) (if (= *mmc5-in-frame* 1) v 0)))
           (t nil)))
    (t nil))
  nil)

(defun mmc5-reg-read (a open)
  "MMC5 register & ExRAM reads ($5000-$5FFF)"
  (declare (type u16 a) (type u8 open))
  (cond
    ((= a #x5015)
     (logior (if (> (aref *mmc5-p-len* 0) 0) 1 0)
             (if (> (aref *mmc5-p-len* 1) 0) 2 0)))
    ((= a #x5204)
     (let ((v (logior (ash *mmc5-irq-pend* 7) (ash *mmc5-in-frame* 6))))
       (declare (type u8 v))
       (setq *mmc5-irq-pend* 0)
       (irq-set +irq-mapper+ 0)
       v))
    ((= a #x5205) (logand (* *mmc5-mul-a* *mmc5-mul-b*) #xFF))
    ((= a #x5206) (ash (* *mmc5-mul-a* *mmc5-mul-b*) -8))
    ((and (>= a #x5C00) (<= a #x5FFF))
     (if (>= *mmc5-exram-mode* 2) (aref *mmc5-exram* (logand a #x3FF)) open))
    (t open)))

(defun mmc5-audio-step ()
  "one CPU cycle of MMC5's 2 pulse channels and 240 Hz frame clock [NESDEV \"MMC5 audio\"; MESEN]"
  ;; Pulse timers tick on APU cycles (every 2 CPU cycles)
  (when (= (logand *cycles* 1) 0)
    (dotimes (ch 2)
      (if (= (aref *mmc5-p-timer* ch) 0)
          (progn
            (setf (aref *mmc5-p-timer* ch) (aref *mmc5-p-period* ch))
            (setf (aref *mmc5-p-step* ch) (logand (+ (aref *mmc5-p-step* ch) 1) 7)))
          (setf (aref *mmc5-p-timer* ch) (- (aref *mmc5-p-timer* ch) 1)))))
  ;; 240 Hz frame clock (~7457 CPU cycles): clocks both envelopes and length counters (at 120 Hz: length + env)
  (setq *mmc5-fc-div* (+ *mmc5-fc-div* 1))
  (when (>= *mmc5-fc-div* 7457)
    (setq *mmc5-fc-div* 0)
    (dotimes (ch 2)
      (let* ((ctrl (aref *mmc5-p-ctrl* ch)) (halt (if (logbitp 5 ctrl) 1 0)) (param (logand ctrl 15)))
        (declare (type u8 ctrl halt param))
        (if (= (aref *mmc5-p-env-start* ch) 1)
            (setf (aref *mmc5-p-env-start* ch) 0
                  (aref *mmc5-p-env-decay* ch) 15
                  (aref *mmc5-p-env-div* ch) param)
            (if (= (aref *mmc5-p-env-div* ch) 0)
                (progn
                  (setf (aref *mmc5-p-env-div* ch) param)
                  (if (> (aref *mmc5-p-env-decay* ch) 0)
                      (setf (aref *mmc5-p-env-decay* ch) (- (aref *mmc5-p-env-decay* ch) 1))
                      (when (= halt 1) (setf (aref *mmc5-p-env-decay* ch) 15))))
                (setf (aref *mmc5-p-env-div* ch) (- (aref *mmc5-p-env-div* ch) 1))))
        (when (and (= halt 0) (> (aref *mmc5-p-len* ch) 0))
          (setf (aref *mmc5-p-len* ch) (- (aref *mmc5-p-len* ch) 1))))))
  nil)

(declaim (ftype (function () single-float) mmc5-audio-level))
(defun mmc5-audio-level ()
  (let ((sum 0))
    (declare (type u16 sum))
    (dotimes (ch 2)
      (let* ((ctrl (aref *mmc5-p-ctrl* ch)) (duty (ash ctrl -6))
             (mask (case duty (0 #x40) (1 #x60) (2 #x78) (t #x9F))))
        (declare (type u8 ctrl duty mask))
        (when (and (> (aref *mmc5-p-len* ch) 0)
                   (logbitp (- 7 (aref *mmc5-p-step* ch)) mask))
          (setq sum (+ sum (if (logbitp 4 ctrl) (logand ctrl 15) (aref *mmc5-p-env-decay* ch)))))))
    (let ((p (if (= sum 0) 0.0 (/ 95.88 (+ (/ 8128.0 (float sum 1.0)) 100.0))))
          (pcm (* (float *mmc5-pcm-dac* 1.0) 0.001)))
      (declare (type single-float p pcm))
      (+ p pcm))))

;;; ---- Konami VRC2/4 (mappers 21, 22, 23, 25) [NESDEV "VRC2 and VRC4"; MESEN] ---------------------------

(defun vrc24-reg (a)
  "normalise VRC2/4 register address A into $x000..$x003 according to mapper/submapper pin wiring"
  (declare (type u16 a))
  (let ((a0 0) (a1 0))
    (declare (type u8 a0 a1))
    (case *mapper*
      (21 (cond ((= *submapper* 1) (setq a0 (bit-at a 1) a1 (bit-at a 2)))
                ((= *submapper* 2) (setq a0 (bit-at a 6) a1 (bit-at a 7)))
                (t (setq a0 (if (or (logbitp 1 a) (logbitp 6 a)) 1 0)
                         a1 (if (or (logbitp 2 a) (logbitp 7 a)) 1 0)))))
      (22 (setq a0 (bit-at a 1) a1 (bit-at a 0)))
      (23 (cond ((= *submapper* 2) (setq a0 (bit-at a 2) a1 (bit-at a 3)))
                ((or (= *submapper* 1) (= *submapper* 3)) (setq a0 (bit-at a 0) a1 (bit-at a 1)))
                (t (setq a0 (if (or (logbitp 0 a) (logbitp 2 a)) 1 0)
                         a1 (if (or (logbitp 1 a) (logbitp 3 a)) 1 0)))))
      (t  (cond ((= *submapper* 1) (setq a0 (bit-at a 1) a1 (bit-at a 0)))
                ((= *submapper* 2) (setq a0 (bit-at a 3) a1 (bit-at a 2)))
                (t (setq a0 (if (or (logbitp 1 a) (logbitp 3 a)) 1 0)
                         a1 (if (or (logbitp 0 a) (logbitp 2 a)) 1 0))))))
    (logior (logand a #xF000) (ash a1 1) a0)))

(defun vrc24-write (a v)
  (declare (type u16 a) (type u8 v))
  (let* ((r (vrc24-reg a)) (hi (logand r #xF000)) (lo (logand r 3)))
    (declare (type u16 r hi) (type u8 lo))
    (cond
      ((= hi #x8000) (setq *vrc-prg0* (logand v #x1F)) (mapper-banks))
      ((= hi #xA000) (setq *vrc-prg1* (logand v #x1F)) (mapper-banks))
      ((= hi #x9000)
       (if (or (= *mapper* 22) (< lo 2))
           (setq *mirror*
                 (if (= *mapper* 22)
                     (if (logbitp 0 v) 0 1)
                     (case (logand v 3) (0 1) (1 0) (2 3) (t 4))))
           (progn (setq *vrc-wram-en* (logand v 1) *vrc-prg-mode* (logand (ash v -1) 1))
                  (mapper-banks))))
      ((and (>= hi #xB000) (<= hi #xE000))
       (let ((idx (+ (* (- (ash hi -12) 11) 2) (ash lo -1))))
         (declare (type u8 idx))
         (if (= (logand lo 1) 0)
             (setf (aref *vrc-chr* idx) (logior (logand (aref *vrc-chr* idx) #xFF0) (logand v #x0F)))
             (setf (aref *vrc-chr* idx) (logior (logand (aref *vrc-chr* idx) #x00F) (ash (logand v #x1F) 4))))
         (mapper-banks)))
      ((and (= hi #xF000) (/= *mapper* 22))
       (case lo
         (0 (setq *vrc-irq-latch* (logior (logand *vrc-irq-latch* #xF0) (logand v #x0F))))
         (1 (setq *vrc-irq-latch* (logior (logand *vrc-irq-latch* #x0F) (ash (logand v #x0F) 4))))
         (2 (vrc-irq-control v))
         (t (vrc-irq-ack))))
      (t nil)))
  nil)

;;; ---- Konami VRC6 (mappers 24, 26) & audio [NESDEV "VRC6", "VRC6 audio"; MESEN] ------------------------

(defun vrc6-reg (a)
  (declare (type u16 a))
  (if (= *mapper* 26)
      (logior (logand a #xF000) (if (logbitp 0 a) 2 0) (if (logbitp 1 a) 1 0))
      (logior (logand a #xF000) (logand a 3))))

(defun vrc6-write (a v)
  (declare (type u16 a) (type u8 v))
  (let* ((r (vrc6-reg a)) (hi (logand r #xF000)) (lo (logand r 3)))
    (declare (type u16 r hi) (type u8 lo))
    (cond
      ((= hi #x8000) (setq *vrc-prg0* (logand v #x0F)) (mapper-banks))
      ((= hi #x9000)
       (case lo
         (0 (setf (aref *vrc6-p-ctrl* 0) v))
         (1 (setf (aref *vrc6-p-period* 0) (logior (logand (aref *vrc6-p-period* 0) #xF00) v)))
         (2 (setf (aref *vrc6-p-period* 0) (logior (logand (aref *vrc6-p-period* 0) #xFF) (ash (logand v #x0F) 8))
                  (aref *vrc6-p-en* 0) (if (logbitp 7 v) 1 0))
            (when (= (aref *vrc6-p-en* 0) 0) (setf (aref *vrc6-p-step* 0) 15)))
         (t (setq *vrc6-aud-ctrl* v))))
      ((= hi #xA000)
       (case lo
         (0 (setf (aref *vrc6-p-ctrl* 1) v))
         (1 (setf (aref *vrc6-p-period* 1) (logior (logand (aref *vrc6-p-period* 1) #xF00) v)))
         (2 (setf (aref *vrc6-p-period* 1) (logior (logand (aref *vrc6-p-period* 1) #xFF) (ash (logand v #x0F) 8))
                  (aref *vrc6-p-en* 1) (if (logbitp 7 v) 1 0))
            (when (= (aref *vrc6-p-en* 1) 0) (setf (aref *vrc6-p-step* 1) 15)))
         (t nil)))
      ((= hi #xB000)
       (case lo
         (0 (setq *vrc6-saw-rate* (logand v #x3F)))
         (1 (setq *vrc6-saw-period* (logior (logand *vrc6-saw-period* #xF00) v)))
         (2 (setq *vrc6-saw-period* (logior (logand *vrc6-saw-period* #xFF) (ash (logand v #x0F) 8))
                  *vrc6-saw-en* (if (logbitp 7 v) 1 0))
            (when (= *vrc6-saw-en* 0) (setq *vrc6-saw-acc* 0 *vrc6-saw-step* 0)))
         (t (setq *vrc6-ppu-mode* v
                  *vrc-wram-en* (if (logbitp 7 v) 1 0)
                  *mirror* (case (logand (ash v -2) 3) (0 1) (1 0) (2 3) (t 4)))
            (mapper-banks))))
      ((= hi #xC000) (setq *vrc-prg1* (logand v #x1F)) (mapper-banks))
      ((= hi #xD000) (setf (aref *vrc-chr* lo) v) (mapper-banks))
      ((= hi #xE000) (setf (aref *vrc-chr* (+ 4 lo)) v) (mapper-banks))
      ((= hi #xF000)
       (case lo
         (0 (setq *vrc-irq-latch* v))
         (1 (vrc-irq-control v))
         (2 (vrc-irq-ack))
         (t nil)))
      (t nil)))
  nil)

(defun vrc6-shift-period (p)
  (declare (type u16 p))
  (cond ((logbitp 2 *vrc6-aud-ctrl*) (ash p -8))
        ((logbitp 1 *vrc6-aud-ctrl*) (ash p -4))
        (t p)))

(defun vrc6-audio-step ()
  "one CPU cycle of VRC6's two pulse channels and sawtooth channel [NESDEV \"VRC6 audio\"; MESEN]"
  (when (= (logand *vrc6-aud-ctrl* 1) 0)
    (dotimes (ch 2)
      (when (= (aref *vrc6-p-en* ch) 1)
        (if (= (aref *vrc6-p-timer* ch) 0)
            (progn
              (setf (aref *vrc6-p-timer* ch) (vrc6-shift-period (aref *vrc6-p-period* ch)))
              (setf (aref *vrc6-p-step* ch)
                    (if (= (aref *vrc6-p-step* ch) 0) 15 (- (aref *vrc6-p-step* ch) 1))))
            (setf (aref *vrc6-p-timer* ch) (- (aref *vrc6-p-timer* ch) 1)))))
    (when (= *vrc6-saw-en* 1)
      (if (= *vrc6-saw-timer* 0)
          (progn
            (setq *vrc6-saw-timer* (vrc6-shift-period *vrc6-saw-period*)
                  *vrc6-saw-step* (+ *vrc6-saw-step* 1))
            (cond ((>= *vrc6-saw-step* 14) (setq *vrc6-saw-step* 0 *vrc6-saw-acc* 0))
                  ((= (logand *vrc6-saw-step* 1) 0)
                   (setq *vrc6-saw-acc* (logand (+ *vrc6-saw-acc* *vrc6-saw-rate*) #xFF)))
                  (t nil)))
          (setq *vrc6-saw-timer* (- *vrc6-saw-timer* 1)))))
  nil)

(declaim (ftype (function () single-float) vrc6-audio-level))
(defun vrc6-audio-level ()
  (let ((sum 0))
    (declare (type u16 sum))
    (dotimes (ch 2)
      (when (= (aref *vrc6-p-en* ch) 1)
        (let* ((ctrl (aref *vrc6-p-ctrl* ch)) (duty (logand (ash ctrl -4) 7)))
          (declare (type u8 ctrl duty))
          (when (or (logbitp 7 ctrl) (<= (aref *vrc6-p-step* ch) duty))
            (setq sum (+ sum (logand ctrl 15)))))))
    (when (= *vrc6-saw-en* 1) (setq sum (+ sum (ash *vrc6-saw-acc* -3))))
    (* (float sum 1.0) 0.0075)))

;;; ---- Sunsoft FME-7 / 5B (mapper 69) [NESDEV "Sunsoft FME-7", "Sunsoft 5B audio"; MESEN] ---------------

(defun fme7-write (a v)
  (declare (type u16 a) (type u8 v))
  (cond
    ((< a #xA000) (setq *fme7-cmd* (logand v #x0F)))
    ((< a #xC000)
     (cond ((< *fme7-cmd* 8) (setf (aref *vrc-chr* *fme7-cmd*) v) (mapper-banks))
           ((= *fme7-cmd* 8) (setq *fme7-prg0* v))
           ((= *fme7-cmd* 9) (setq *vrc-prg0* (logand v #x3F)) (mapper-banks))
           ((= *fme7-cmd* 10) (setq *vrc-prg1* (logand v #x3F)) (mapper-banks))
           ((= *fme7-cmd* 11) (setq *vrc-prg2* (logand v #x3F)) (mapper-banks))
           ((= *fme7-cmd* 12) (setq *mirror* (case (logand v 3) (0 1) (1 0) (2 3) (t 4))))
           ((= *fme7-cmd* 13) (setq *fme7-irq-ctrl* v) (irq-set +irq-mapper+ 0))
           ((= *fme7-cmd* 14) (setq *fme7-irq-count* (logior (logand *fme7-irq-count* #xFF00) v)))
           (t (setq *fme7-irq-count* (logior (logand *fme7-irq-count* #x00FF) (ash v 8))))))
    ((< a #xE000) (setq *s5b-reg* (logand v #x0F)))
    (t (setf (aref *s5b-regs* *s5b-reg*) v)))
  nil)

(defun fme7-audio-step ()
  "one CPU cycle of Sunsoft 5B's 3 AY-3-8910-compatible square tone channels (clocked at CPU/16) [MESEN]"
  (setq *s5b-div* (+ *s5b-div* 1))
  (when (>= *s5b-div* 16)
    (setq *s5b-div* 0)
    (dotimes (ch 3)
      (let* ((lo (aref *s5b-regs* (* ch 2)))
             (hi (logand (aref *s5b-regs* (+ (* ch 2) 1)) #x0F))
             (per (max 1 (logior lo (ash hi 8)))))
        (declare (type u8 lo hi) (type u16 per))
        (if (<= (aref *s5b-timer* ch) 1)
            (progn (setf (aref *s5b-timer* ch) per)
                   (setf (aref *s5b-out* ch) (logxor (aref *s5b-out* ch) 1)))
            (setf (aref *s5b-timer* ch) (- (aref *s5b-timer* ch) 1))))))
  nil)

(declaim (ftype (function () single-float) fme7-audio-level))
(defun fme7-audio-level ()
  (let ((sum 0) (mix (aref *s5b-regs* 7)))
    (declare (type u16 sum) (type u8 mix))
    (dotimes (ch 3)
      (when (or (logbitp ch mix) (= (aref *s5b-out* ch) 1))
        (setq sum (+ sum (aref *s5b-vol-tbl* (logand (aref *s5b-regs* (+ 8 ch)) 15))))))
    (* (float sum 1.0) 0.0012)))

;;; ---- Konami VRC7 (mapper 85) [NESDEV "VRC7"; MESEN] ---------------------------------------------------

(defun vrc7-write (a v)
  (declare (type u16 a) (type u8 v))
  (let* ((hi (logand a #xF000))
         (sel (cond ((= *submapper* 1) (bit-at a 3))
                    ((= *submapper* 2) (bit-at a 4))
                    (t (if (or (logbitp 3 a) (logbitp 4 a)) 1 0)))))
    (declare (type u16 hi) (type u8 sel))
    (cond
      ((= hi #x8000)
       (if (= sel 0) (setq *vrc-prg0* (logand v #x3F)) (setq *vrc-prg1* (logand v #x3F)))
       (mapper-banks))
      ((= hi #x9000)
       (if (= sel 0)
           (progn (setq *vrc-prg2* (logand v #x3F)) (mapper-banks))
           (when (= *vrc7-audio-warned* 0)
             (setq *vrc7-audio-warned* 1)
             (say 0 "mapper 85 (VRC7): YM2413 FM expansion audio is not described yet"))))
      ((and (>= hi #xA000) (<= hi #xD000))
       (setf (aref *vrc-chr* (+ (* (- (ash hi -12) 10) 2) sel)) v)
       (mapper-banks))
      ((= hi #xE000)
       (if (= sel 0)
           (setq *mirror* (case (logand v 3) (0 1) (1 0) (2 3) (t 4))
                 *vrc-wram-en* (if (logbitp 7 v) 1 0))
           (setq *vrc-irq-latch* v)))
      ((= hi #xF000)
       (if (= sel 0) (vrc-irq-control v) (vrc-irq-ack)))
      (t nil)))
  nil)

;;; ---- CPU cartridge interface --------------------------------------------------------------------------

(defun mapper-write (a v)
  "the CPU's write of V at A ($8000-$FFFF): the mapper's registers"
  (declare (type u16 a) (type u8 v))
  (case *mapper*
    (1 (unless (and (> *mmc1-last* 0) (= *cycles* (+ *mmc1-last* 1)))
         (if (logbitp 7 v)
             (setq *mmc1-shift* #x10 *mmc1-control* (logior *mmc1-control* #x0C))
             (let ((full (logand *mmc1-shift* 1)) (s (logior (ash *mmc1-shift* -1) (ash (logand v 1) 4))))
               (declare (type u8 full s))
               (if (= full 1)
                   (progn
                     (mmc1-reg-write (logand (ash a -13) 3) s)
                     (setq *mmc1-shift* #x10))
                   (setq *mmc1-shift* s))))
         (mapper-banks))
       (setq *mmc1-last* *cycles*))
    (2 (prg-window 0 (* v 2)) (prg-window 1 (+ (* v 2) 1)))
    (3 (dotimes (w 8) (chr-window w (+ (* v 8) w))))
    (4 (mmc3-reg-write (logior (logand (ash a -12) 6) (logand a 1)) v))
    (7 (let ((b (* (logand v #x0F) 4)))
         (declare (type u32 b))
         (dotimes (w 4) (prg-window w (+ b w)))
         (setq *mirror* (if (logbitp 4 v) 4 3))))
    ((21 22 23 25) (vrc24-write a v))
    ((24 26) (vrc6-write a v))
    (69 (fme7-write a v))
    (85 (vrc7-write a v))
    (t nil))
  nil)

(defun prg-ram-on-p (write)
  "PRG RAM answers this access (WRITE 1 a write): MMC1's bit 4, MMC3's $A001, MMC5's $5102/$5103, VRC/FME-7"
  (declare (type u8 write))
  (and (> *prg-ram-size* 0)
       (case *mapper*
         (1 (not (logbitp 4 *mmc1-prg*)))
         (4 (if (= *submapper* 1)
                ;; MMC6: $8000 bit 5 enables RAM; $A001 bits 7/6 upper half, 5/4 lower half [NESDEV "MMC6"; MESEN]
                (and (logbitp 5 *mmc3-select*) (/= (logand *mmc3-ram* #xA0) 0))
                (and (logbitp 7 *mmc3-ram*) (or (= write 0) (not (logbitp 6 *mmc3-ram*))))))
         (5 (or (= write 0) (and (= *mmc5-ram-prot1* 2) (= *mmc5-ram-prot2* 1))))
         ((24 26 85) (= *vrc-wram-en* 1))
         (69 (and (logbitp 6 *fme7-prg0*) (logbitp 7 *fme7-prg0*)))
         (t t))))

(defun mmc6-half-on-p (a write)
  "MMC6 (mapper 4, submapper 1): $7000-$7FFF half-bank read/write enable by A9 [NESDEV \"MMC6\"; MESEN]"
  (declare (type u16 a) (type u8 write))
  (if (logbitp 9 a)
      (if (= write 1) (and (logbitp 7 *mmc3-ram*) (logbitp 6 *mmc3-ram*)) (logbitp 7 *mmc3-ram*))
      (if (= write 1) (and (logbitp 5 *mmc3-ram*) (logbitp 4 *mmc3-ram*)) (logbitp 5 *mmc3-ram*))))

(defun prg-ram-offset (a)
  "offset into +PRG-RAM+ for CPU address A ($6000-$7FFF), handling SOROM/SXROM/MMC5/MMC6/FME-7 banking [MESEN]"
  (declare (type u16 a))
  (let ((off (logand a #x1FFF)))
    (declare (type u32 off))
    (case *mapper*
      (1 (let ((bank (cond ((>= *prg-ram-size* 32768) (logand (ash *mmc1-chr0* -2) 3))
                           ((>= *prg-ram-size* 16384) (logand (ash *mmc1-chr0* -3) 1))
                           (t 0))))
           (declare (type u32 bank))
           (mod (+ (* bank 8192) off) *prg-ram-size*)))
      (4 (if (= *submapper* 1) (logand a #x3FF) (mod off *prg-ram-size*)))
      (5 (mod (+ (* (logand *mmc5-prg-ram-bank* 7) 8192) off) *prg-ram-size*))
      (69 (mod (+ (* (logand *fme7-prg0* #x3F) 8192) off) *prg-ram-size*))
      (t (mod off *prg-ram-size*)))))

(defun cart-read (a open)
  "the CPU's read at A ($4020-$FFFF): the cartridge's byte, or OPEN, the data bus, where it drives nothing"
  (declare (type u16 a) (type u8 open))
  (cond
    ((>= a #x8000)
     (let ((w (ash (- a #x8000) -13)))
       (declare (type u8 w))
       (if (and (= *mapper* 5) (= (aref *mmc5-prg-is-ram* w) 1))
           (if (> *prg-ram-size* 0) (mem-read 8 (+ +prg-ram+ (aref *prg-map* w) (logand a #x1FFF))) open)
           (mem-read 8 (+ +prg-rom+ (aref *prg-map* w) (logand a #x1FFF))))))
    ((>= a #x6000)
     (cond
       ;; FME-7 maps PRG-ROM into $6000-$7FFF when command 8 bit 6 is 0 [NESDEV "Sunsoft FME-7"; MESEN]
       ((and (= *mapper* 69) (not (logbitp 6 *fme7-prg0*)))
        (mem-read 8 (+ +prg-rom+ (mod (* (logand *fme7-prg0* #x3F) 8192) *prg-size*) (logand a #x1FFF))))
       ;; MMC6 maps 1 KiB internal RAM at $7000-$7FFF only; disabled half reads 0 while other half is enabled
       ((and (= *mapper* 4) (= *submapper* 1))
        (if (and (>= a #x7000) (prg-ram-on-p 0))
            (if (mmc6-half-on-p a 0) (mem-read 8 (+ +prg-ram+ (logand a #x3FF))) 0)
            open))
       ((prg-ram-on-p 0) (mem-read 8 (+ +prg-ram+ (prg-ram-offset a))))
       (t open)))
    ((and (= *mapper* 5) (>= a #x5000)) (mmc5-reg-read a open))
    (t open)))

(defun cart-write (a v)
  "the CPU's write of V at A ($4020-$FFFF): PRG RAM's, or the mapper's registers"
  (declare (type u16 a) (type u8 v))
  (cond
    ((>= a #x8000)
     (if (and (= *mapper* 5) (= (aref *mmc5-prg-is-ram* (ash (- a #x8000) -13)) 1))
         (when (prg-ram-on-p 1)
           (mem-write 8 (+ +prg-ram+ (aref *prg-map* (ash (- a #x8000) -13)) (logand a #x1FFF)) v)
           (setq *cart-dirty* 1))
         (mapper-write a v)))
    ((>= a #x6000)
     (if (and (= *mapper* 4) (= *submapper* 1))
         (when (and (>= a #x7000) (prg-ram-on-p 1) (mmc6-half-on-p a 1))
           (mem-write 8 (+ +prg-ram+ (logand a #x3FF)) v)
           (setq *cart-dirty* 1))
         (when (prg-ram-on-p 1)
           (mem-write 8 (+ +prg-ram+ (prg-ram-offset a)) v)
           (setq *cart-dirty* 1))))
    ((and (= *mapper* 5) (>= a #x5000)) (mmc5-reg-write a v))
    (t nil))
  nil)

;;; ---- PPU pattern table & nametable wiring -------------------------------------------------------------

(defun chr-address (base a)
  "Mirror the entire byte address when a 1 KiB window extends past CHR."
  (declare (type u32 base) (type u16 a))
  (let ((off (+ base (logand a #x3FF))))
    (declare (type u32 off))
    (+ +chr+ (if (< off *chr-size*) off (mod off *chr-size*)))))

(defun chr-read (a)
  "the pattern tables' byte at the PPU's A ($0000-$1FFF)"
  (declare (type u16 a))
  (if (= *mapper* 5)
      (cond
        ((= *mmc5-bg-fetch* 1)
         (cond
           ((= *mmc5-split-in* 1)
            (let ((row-addr (logior (logand a #xFF8) (logand *mmc5-split-y* 7))))
              (declare (type u16 row-addr))
              (mem-read 8 (+ +chr+ (mod (+ (* *mmc5-split-bank* 4096) row-addr) *chr-size*)))))
           ((= *mmc5-exram-mode* 1)
            (let ((bank (logior (ash *mmc5-chr-hi* 6) (logand *mmc5-ex-tile* #x3F))))
              (declare (type u32 bank))
              (mem-read 8 (+ +chr+ (mod (+ (* bank 4096) (logand a #xFFF)) *chr-size*)))))
           ((logbitp 5 *ppu-ctrl*)
            (mem-read 8 (chr-address (aref *mmc5-chr-bg-map* (ash a -10)) a)))
           (t (mem-read 8 (chr-address (aref *chr-map* (ash a -10)) a)))))
        ((= *mmc5-spr-fetch* 1)
         (mem-read 8 (chr-address (aref *chr-map* (ash a -10)) a)))
        ((and (= *mmc5-last-chr* 1) (logbitp 5 *ppu-ctrl*))
         (mem-read 8 (chr-address (aref *mmc5-chr-bg-map* (ash a -10)) a)))
        (t (mem-read 8 (chr-address (aref *chr-map* (ash a -10)) a))))
      (mem-read 8 (chr-address (aref *chr-map* (ash a -10)) a))))

(defun chr-write (a v)
  (declare (type u16 a) (type u8 v))
  (when (= *chr-ram* 1) (mem-write 8 (chr-address (aref *chr-map* (ash a -10)) a) v))
  nil)

(defun nametable-offset (a)
  "the console's nametable RAM's offset for the PPU's A ($2000-$3EFF), by the cartridge's wiring"
  (declare (type u16 a))
  (let ((n (logand a #x0FFF)))
    (declare (type u16 n))
    (case *mirror*
      (0 (logior (logand n #x3FF) (if (logbitp 11 n) #x400 0)))      ; horizontal: A11
      (1 (logand n #x7FF))                                            ; vertical: A10
      (3 (logand n #x3FF))                                            ; one screen, the first
      (4 (logior (logand n #x3FF) #x400))                             ; one screen, the second
      (t n))))

(defun mmc5-split-check ()
  "whether the current BG tile column lies inside the MMC5 vertical split region ($5200) [NESDEV \"MMC5\"; MESEN]"
  (if (and (= *mmc5-bg-fetch* 1) (logbitp 7 *mmc5-split-ctrl*) (<= *mmc5-exram-mode* 1))
      (let ((col *mmc5-bg-col*) (thresh (logand *mmc5-split-ctrl* #x1F)))
        (declare (type u8 col thresh))
        (if (logbitp 6 *mmc5-split-ctrl*)
            (if (>= col thresh) 1 0)
            (if (< col thresh) 1 0)))
      0))

(defun mmc5-nt-src (a)
  (declare (type u16 a))
  (case (logand (ash a -10) 3)
    (0 (logand *mmc5-nt-map* 3))
    (1 (logand (ash *mmc5-nt-map* -2) 3))
    (2 (logand (ash *mmc5-nt-map* -4) 3))
    (t (logand (ash *mmc5-nt-map* -6) 3))))

(defun mapper-nt-read (a)
  "nametable read at PPU A ($2000-$3FFF): CIRAM through the cartridge's wiring, or MMC5 $5105/ExGrafix/split"
  (declare (type u16 a))
  (if (/= *mapper* 5)
      (mem-read 8 (+ +ciram+ (nametable-offset a)))
      (let* ((off (logand a #x3FF)) (attr-p (>= off #x3C0)))
        (declare (type u16 off))
        (if (and (= *mmc5-bg-fetch* 1) (not attr-p))
            (let ((col *mmc5-bg-col*))
              (declare (type u8 col))
              (setq *mmc5-split-in* (mmc5-split-check)
                    *mmc5-split-col* (logand col 31)
                    *mmc5-bg-col* (logand (+ col 1) 63))
              (if (= *mmc5-split-in* 1)
                  (let ((sy (ash *mmc5-split-y* -3)))
                    (declare (type u16 sy))
                    (aref *mmc5-exram* (logand (+ (* sy 32) *mmc5-split-col*) #x3FF)))
                  (progn
                    (when (= *mmc5-exram-mode* 1) (setq *mmc5-ex-tile* (aref *mmc5-exram* off)))
                    (case (mmc5-nt-src a)
                      (0 (mem-read 8 (+ +ciram+ off)))
                      (1 (mem-read 8 (+ +ciram+ #x400 off)))
                      (2 (if (< *mmc5-exram-mode* 2) (aref *mmc5-exram* off) 0))
                      (t *mmc5-fill-tile*)))))
            (if (and (= *mmc5-bg-fetch* 1) attr-p (= *mmc5-split-in* 1))
                (let ((sy (ash *mmc5-split-y* -5)) (sx (ash *mmc5-split-col* -2)))
                  (declare (type u16 sy sx))
                  (aref *mmc5-exram* (logior #x3C0 (ash sy 3) sx)))
                (if (and (= *mmc5-bg-fetch* 1) attr-p (= *mmc5-exram-mode* 1))
                    ;; ExGrafix: replicate ExRAM[tile]'s top 2 bits across all 4 attribute quadrants [MESEN]
                    (* (ash *mmc5-ex-tile* -6) #x55)
                    (case (mmc5-nt-src a)
                      (0 (mem-read 8 (+ +ciram+ off)))
                      (1 (mem-read 8 (+ +ciram+ #x400 off)))
                      (2 (if (< *mmc5-exram-mode* 2) (aref *mmc5-exram* off) 0))
                      (t (if attr-p *mmc5-fill-attr* *mmc5-fill-tile*)))))))))

(defun mapper-nt-write (a v)
  "nametable write of V at PPU A ($2000-$3EFF)"
  (declare (type u16 a) (type u8 v))
  (if (/= *mapper* 5)
      (mem-write 8 (+ +ciram+ (nametable-offset a)) v)
      (let ((off (logand a #x3FF)))
        (declare (type u16 off))
        (case (mmc5-nt-src a)
          (0 (mem-write 8 (+ +ciram+ off) v))
          (1 (mem-write 8 (+ +ciram+ #x400 off) v))
          (2 (when (< *mmc5-exram-mode* 2) (setf (aref *mmc5-exram* off) v)))
          (t nil))))
  nil)

;;; ---- PPU A12 / scanline / CPU cycle / expansion audio hooks -------------------------------------------

(defun mmc3-clock ()
  "the IRQ counter's clock: the latch at 0 or after a reload, else one less; at 0 with the IRQ on, the IRQ.
   Rev B (normal, Sharp) fires on every reload of 0; Rev A (alt, NEC, NES 2.0 submapper 4) fires only when
   the counter transitioned from > 0 to 0 or was explicitly reloaded via $C001 [NESDEV \"MMC3\"; MESEN]"
  (let ((prev *irq-count*) (reloaded *irq-reload*))
    (declare (type u8 prev reloaded))
    (if (or (= *irq-count* 0) (= *irq-reload* 1))
        (setq *irq-count* *irq-latch* *irq-reload* 0)
        (setq *irq-count* (- *irq-count* 1)))
    (when (and (= *irq-count* 0) (= *irq-on* 1)
               (or (= *mmc3-rev-a* 0) (> prev 0) (= reloaded 1)))
      (irq-set +irq-mapper+ 1)))
  nil)

(defun ppu-bus (a)
  "the PPU's address bus at A: a rise of A12 after 3 CPU cycles low clocks the MMC3's IRQ counter; the time is the
   dot's own inside a dot (*PPU-NEXT*), the CPU's access's outside one"
  (declare (type u16 a))
  (let ((hi (if (logbitp 12 a) 1 0)) (now (min *master* *ppu-next*)))
    (declare (type u8 hi) (type u64 now))
    (cond ((and (= hi 1) (= *a12* 0))
           (when (and (= *mapper* 4) (>= (- now *a12-low-at*) (* 3 *cpu-div*))) (mmc3-clock))
           (setq *a12* 1))
          ((and (= hi 0) (= *a12* 1))
           (setq *a12* 0 *a12-low-at* now))
          (t nil)))
  nil)

(defun mapper-ppu-dot (line dot pre-line rendering)
  "MMC5 PPU scanline counter and BG/sprite fetch phase tracking (no-op for other mappers) [NESDEV \"MMC5\"; MESEN]"
  (declare (type u16 line dot pre-line) (type u8 rendering))
  (when (= *mapper* 5)
    (if (or (= rendering 0) (and (>= line 240) (/= line pre-line)))
        (setq *mmc5-in-frame* 0 *mmc5-bg-fetch* 0 *mmc5-spr-fetch* 0 *mmc5-split-in* 0)
        (progn
          (when (= dot 0)
            (cond
              ((= line pre-line) (setq *mmc5-in-frame* 0 *mmc5-scanline* 0))
              ((< line 240)
               (if (= *mmc5-in-frame* 0)
                   (setq *mmc5-in-frame* 1 *mmc5-scanline* 0)
                   (progn
                     (setq *mmc5-scanline* (+ *mmc5-scanline* 1))
                     (when (and (/= *mmc5-irq-cmp* 0) (= *mmc5-scanline* *mmc5-irq-cmp*))
                       (setq *mmc5-irq-pend* 1)
                       (when (= *mmc5-irq-en* 1) (irq-set +irq-mapper+ 1)))))
               (setq *mmc5-split-y* (mod (+ line *mmc5-split-scroll*) 240)
                     *mmc5-bg-col* 0))
              (t nil)))
          (when (= dot 321) (setq *mmc5-bg-col* 0))
          (setq *mmc5-spr-fetch* (if (and (>= dot 257) (<= dot 320)) 1 0)
                *mmc5-bg-fetch* (if (or (and (>= dot 1) (<= dot 256)) (and (>= dot 321) (<= dot 339))) 1 0)))))
  nil)

(defun mapper-cpu-cycle ()
  "one CPU cycle of mapper timers and expansion audio (fast-paths out for mappers 0-4, 7)"
  (when (>= *mapper* 5)
    (case *mapper*
      (5 (mmc5-audio-step))
      ((21 23 25 85) (vrc-irq-step))
      ((24 26) (vrc-irq-step) (vrc6-audio-step))
      (69 (when (logbitp 7 *fme7-irq-ctrl*)
            (let ((prev *fme7-irq-count*))
              (declare (type u16 prev))
              (setq *fme7-irq-count* (if (= prev 0) #xFFFF (- prev 1)))
              (when (and (= prev 0) (logbitp 0 *fme7-irq-ctrl*)) (irq-set +irq-mapper+ 1))))
          (fme7-audio-step))
      (t nil)))
  nil)

(declaim (ftype (function () single-float) mapper-audio))
(defun mapper-audio ()
  "expansion audio sample from the active mapper (0.0 when none)"
  (case *mapper*
    (5 (mmc5-audio-level))
    ((24 26) (vrc6-audio-level))
    (69 (fme7-audio-level))
    (t 0.0)))
