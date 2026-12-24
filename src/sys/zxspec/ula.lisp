;;;; ula.lisp - ZX Spectrum 48K ULA: what each line of the 320x240 picture sees, and 1-bit EAR beeper audio.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A pixel is src/isa/zxula/pixel.lisp's.

(in-package :sys.zxspec)

(declaim (type u8 *audio-on*)
         (type u32 *aud-buf* *aud-n*)
         (type u64 *aud-phase* *aud-periods* *audio-samples* *audio-nonzero*))

(defparameter *audio-on* 1)
(defparameter *aud-buf* 0)
(defparameter *aud-n* 0)
(defparameter *aud-phase* 0)
(defparameter *aud-periods* 0)
(defparameter *audio-samples* 0)
(defparameter *audio-nonzero* 0)

(defun ula-power-on ()
  "reset ULA border, beeper and 48 kHz resampler"
  (setq *ula-border* 7 *ula-ear* 0 *ula-mic* 0
        *aud-n* 0 *aud-phase* 0 *aud-periods* 0
        *audio-samples* 0 *audio-nonzero* 0)
  nil)

(defun ula-audio-emit (ear)
  "emit one 48 kHz stereo f32 frame from 1-bit ULA EAR speaker level (0 or 1)"
  (declare (type u8 ear))
  (setq *audio-samples* (+ *audio-samples* 1))
  (when (/= ear 0)
    (setq *audio-nonzero* (+ *audio-nonzero* 1)))
  (when (= *audio-on* 1)
    (when (= *aud-buf* 0)
      (setq *aud-buf* (stage-alloc 2048)))
    (let* ((s (if (= ear 1) 0.35 -0.35))
           (bits (f32-bits s))
           (ea (+ *aud-buf* (* 8 *aud-n*))))
      (declare (type u32 bits ea))
      (mem-write 32 ea bits)
      (mem-write 32 (+ ea 4) bits))
    (setq *aud-n* (+ *aud-n* 1))
    (when (>= *aud-n* 256)
      (host-audio-block 0 *aud-buf* 2 #x3F800000)
      (host-audio-period *aud-periods*)
      (setq *aud-periods* (+ *aud-periods* 1) *aud-n* 0)))
  nil)

(defun ula-audio-advance (tstates)
  "advance 1-bit EAR beeper resampler by TSTATES Z80 cycles (at 3.5 MHz)"
  (declare (type u32 tstates))
  (setq *aud-phase* (+ *aud-phase* (* (the u64 tstates) 48000)))
  (loop while (>= *aud-phase* +cpu-hz+) do
    (setq *aud-phase* (- *aud-phase* +cpu-hz+))
    (ula-audio-emit *ula-ear*))
  nil)

;; A line's registers are kept as it begins, and the bytes that it reads of the 16 KiB from 4000h (LIB:DEFINE-PICTURE-ROWS):
;; its 32 of the bitmap and the 32 of its row of cells. ZX-WRITE8 marks the pages that are written.
(declaim (type (simple-array u8 (64)) *vram-marks*) (type u32 *ula-py* *ula-y*))
(defvar *vram-marks* (make-array 64 :element-type 'u8 :initial-element 0))    ; a page of 256 bytes was written
(defparameter *ula-y* 0 "the line that begins: a register of its row, for who makes the lines later")
(defparameter *ula-py* 0 "the line's place in the paper: 192 or more is border")
(define-run-variables *vram-marks* *ula-py* *ula-y*)

(define-picture-rows zx-rows
  :isa isa.zxula:screen :step isa.zxula:screen-step :state (isa.zxula:make-screen)
  :size (320 240) :x isa.zxula::x :y isa.zxula::y :colour isa.zxula::rgb
  :program (4 k (isa.zxula:screen-insn k))
  :values ((isa.zxula::y *ula-y*) (isa.zxula::border *ula-border*) (isa.zxula::flash (isa.zxula:zx-flash *frames*)))
  :memories ((isa.zxula::memory 16384 i (if (< i isa.zxula:+screen-bytes+) (mem-read 8 (+ +ram+ #x4000 i)) 0)
                                 :page 256 :marks *vram-marks*
                                 :seen (p (and (< *ula-py* 192)
                                               (or (= p (logior (ash (logand *ula-py* #xC0) -3) (logand *ula-py* 7)))
                                                   (= p (+ 24 (ash *ula-py* -6)))))))))

(defun ula-render-line (scanline)
  "PAL scanline SCANLINE (0..311) begins: a line of the 320x240 picture when visible (40..279), the first of them first"
  (declare (type u16 scanline))
  (when (and (>= scanline +first-vis-line+)
             (< scanline (+ +first-vis-line+ +screen-h+)))
    (let ((y (- scanline +first-vis-line+)))
      (declare (type u32 y))
      (setq *ula-y* y
            *ula-py* (wrap 32 (- y +border-y+)))
      (zx-rows-line y)))
  nil)
