;;;; sound.lisp - Tiger Game.com 4-channel sound (2x PSG + 8-bit DAC + noise) -> 48 kHz stereo f32.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Tiger Game.com audio [MAME src/mame/tiger/gamecom_a.cpp]:
;;;;   - Channels 0 & 1: programmable square-wave PSG tone generators
;;;;   - Channel 2: 8-bit PCM DAC
;;;;   - Channel 3: 15-bit LFSR noise generator
;;;;   - Mixed to 48 kHz stereo f32 via lib:define-sound-out.

(in-package :sys.gamecom)

(declaim (type u8 *audio-on* *snd-ctrl* *snd-dac* *snd-noise-ctrl*)
         (type u64 *audio-samples* *audio-nonzero* *snd-phase-acc*)
         (type (simple-array u16 (2)) *psg-period* *psg-cnt*)
         (type (simple-array u8 (2)) *psg-vol* *psg-out*)
         (type u16 *noise-lfsr* *noise-cnt* *noise-period*)
         (type u8 *noise-vol*))

(defparameter *audio-on* 1)
(defparameter *audio-samples* 0)
(defparameter *audio-nonzero* 0)
(defparameter *snd-phase-acc* 0)
(defparameter *snd-ctrl* 0)             ; bit 0=ch0, 1=ch1, 2=DAC, 3=noise, 7=master enable
(defparameter *snd-dac* #x80)
(defparameter *snd-noise-ctrl* 0)
(defparameter *psg-period* (make-array 2 :element-type 'u16 :initial-element 256))
(defparameter *psg-cnt* (make-array 2 :element-type 'u16 :initial-element 0))
(defparameter *psg-vol* (make-array 2 :element-type 'u8 :initial-element 0))
(defparameter *psg-out* (make-array 2 :element-type 'u8 :initial-element 0))
(defparameter *noise-lfsr* #x7FFF)
(defparameter *noise-cnt* 0)
(defparameter *noise-period* 64)
(defparameter *noise-vol* 0)

(define-sound-out gamecom-sound-out (:rate 48000) (:full 16384))

(defun sound-reset ()
  (gamecom-sound-out-reset)
  (setq *audio-samples* 0 *audio-nonzero* 0 *snd-phase-acc* 0
        *snd-ctrl* 0 *snd-dac* #x80 *snd-noise-ctrl* 0
        *noise-lfsr* #x7FFF *noise-cnt* 0 *noise-period* 64 *noise-vol* 0)
  (dotimes (i 2)
    (setf (aref *psg-period* i) 256 (aref *psg-cnt* i) 0
          (aref *psg-vol* i) 0 (aref *psg-out* i) 0))
  nil)

(defun sound-step-sample ()
  "Advance PSG/noise oscillators by one 48 kHz sample period and emit stereo f32 frame."
  (let ((mix 0))
    (declare (type s32 mix))
    (when (logbitp 7 *snd-ctrl*)
      ;; 2x square PSG channels
      (dotimes (ch 2)
        (when (logbitp ch *snd-ctrl*)
          (let ((c (aref *psg-cnt* ch))
                (p (max 1 (aref *psg-period* ch))))
            (declare (type u16 c p))
            (if (= c 0)
                (setf (aref *psg-cnt* ch) p
                      (aref *psg-out* ch) (logxor (aref *psg-out* ch) 1))
                (setf (aref *psg-cnt* ch) (- c 1))))
          (let ((amp (* (the s32 (logand (aref *psg-vol* ch) #x0F)) 180)))
            (declare (type s32 amp))
            (setq mix (+ mix (if (= (aref *psg-out* ch) 1) amp (- amp)))))))
      ;; 8-bit PCM DAC
      (when (logbitp 2 *snd-ctrl*)
        (setq mix (+ mix (* (- (the s32 *snd-dac*) 128) 32))))
      ;; LFSR noise channel
      (when (logbitp 3 *snd-ctrl*)
        (if (= *noise-cnt* 0)
            (let ((bit (logand (logxor *noise-lfsr* (ash *noise-lfsr* -1)) 1)))
              (declare (type u16 bit))
              (setq *noise-cnt* (max 1 *noise-period*)
                    *noise-lfsr* (logior (ash *noise-lfsr* -1) (ash bit 14))))
            (setq *noise-cnt* (- *noise-cnt* 1)))
        (let ((amp (* (the s32 (logand *noise-vol* #x0F)) 160)))
          (declare (type s32 amp))
          (setq mix (+ mix (if (logbitp 0 *noise-lfsr*) amp (- amp)))))))
    (setq *audio-samples* (+ *audio-samples* 1))
    (when (/= mix 0) (setq *audio-nonzero* (+ *audio-nonzero* 1)))
    (when (= *audio-on* 1)
      (gamecom-sound-out mix mix)))
  nil)

(defun sound-advance (clocks)
  "Advance audio generator by CLOCKS SM8521 CPU cycles."
  (declare (type u32 clocks))
  (setq *snd-phase-acc* (+ *snd-phase-acc* (* (the u64 clocks) 48000)))
  (loop while (>= *snd-phase-acc* +cpu-hz+) do
    (setq *snd-phase-acc* (- *snd-phase-acc* +cpu-hz+))
    (sound-step-sample))
  nil)
