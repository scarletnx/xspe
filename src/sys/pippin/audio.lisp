;;;; audio.lisp - Apple Bandai Pippin 16-bit stereo AWACS/Screamer audio -> 48 kHz f32.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Described from [MAME] (src/mame/apple/pippin.cpp, awacs.cpp) *(unverified)*:
;;;;   - AWACS / Screamer-style sound control registers (Sound Control, Codec
;;;;     Control, Codec Status, Clip Count, Byte Swap, DMA base/length)
;;;;   - Sample rate divider selection: 44100, 29400, 22050, 14700, 11025 Hz
;;;;   - 16-bit signed stereo PCM stream (big-endian or little-endian via swap bit)
;;;;     with attenuation, resampled to 48 kHz stereo f32 via DEFINE-SOUND-OUT.

(in-package :sys.pippin)

(declaim (type u32 *awacs-ctrl* *awacs-codec-ctrl* *awacs-codec-stat*
               *awacs-clip* *awacs-swap* *awacs-rate* *awacs-dma-addr*
               *awacs-dma-len* *awacs-dma-pos*)
         (type u8 *awacs-vol-l* *awacs-vol-r* *awacs-mute*)
         (type u64 *awacs-frames-out*))

(defparameter *awacs-ctrl* 0)
(defparameter *awacs-codec-ctrl* 0)
(defparameter *awacs-codec-stat* #x00001000) ; Codec ready, rev 1
(defparameter *awacs-clip* 0)
(defparameter *awacs-swap* 0)
(defparameter *awacs-rate* 44100)
(defparameter *awacs-dma-addr* 0)
(defparameter *awacs-dma-len* 0)
(defparameter *awacs-dma-pos* 0)
(defparameter *awacs-vol-l* 0)          ; 0 = 0 dB (max), 15 = -22.5 dB
(defparameter *awacs-vol-r* 0)
(defparameter *awacs-mute* 0)
(defparameter *awacs-frames-out* 0)

(define-sound-out pippin-sound-out (:rate *awacs-rate*) (:full 32768))

(defun awacs-reset ()
  (setq *awacs-ctrl* 0 *awacs-codec-ctrl* 0 *awacs-codec-stat* #x00001000
        *awacs-clip* 0 *awacs-swap* 0 *awacs-rate* 44100
        *awacs-dma-addr* 0 *awacs-dma-len* 0 *awacs-dma-pos* 0
        *awacs-vol-l* 0 *awacs-vol-r* 0 *awacs-mute* 0 *awacs-frames-out* 0)
  (pippin-sound-out-reset)
  nil)

(defun awacs-update-rate ()
  (let ((sel (ldb (byte 3 8) *awacs-ctrl*)))
    (declare (type u8 sel))
    (setq *awacs-rate*
          (case sel
            (0 44100)
            (1 29400)
            (2 22050)
            (3 17640)
            (4 14700)
            (5 11025)
            (6 8820)
            (t 7350))))
  nil)

(defun awacs-read-s16 (pa)
  (declare (type u32 pa))
  (let ((u (if (< (+ pa 1) +ram-size+)
               (if (= (logand *awacs-swap* 1) 1)
                   (mem-read 16 pa :le)
                   (mem-read 16 pa :be))
               0)))
    (declare (type u16 u))
    (if (>= u 32768) (- (the s32 u) 65536) (the s32 u))))

(defun awacs-tick-line ()
  "Stream ~3 stereo PCM frames per scanline (~44.1 kHz at 15.7 kHz line rate)."
  (when (and (logbitp 0 *awacs-ctrl*) (> *awacs-dma-len* 3))
    (dotimes (k 3)
      (let* ((pa (wrap 32 (+ *awacs-dma-addr* *awacs-dma-pos*)))
             (raw-l (if (= *awacs-mute* 1) 0 (awacs-read-s16 pa)))
             (raw-r (if (= *awacs-mute* 1) 0 (awacs-read-s16 (wrap 32 (+ pa 2)))))
             (l (ash (* raw-l (- 16 *awacs-vol-l*)) -4))
             (r (ash (* raw-r (- 16 *awacs-vol-r*)) -4)))
        (declare (type u32 pa) (type s32 raw-l raw-r l r))
        (pippin-sound-out l r)
        (setq *awacs-frames-out* (wrap 64 (+ *awacs-frames-out* 1))
              *awacs-dma-pos* (+ *awacs-dma-pos* 4))
        (when (>= *awacs-dma-pos* *awacs-dma-len*)
          (setq *awacs-dma-pos* 0)
          (taos-irq-raise +irq-audio+)))))
  nil)

(defun awacs-read (off size)
  (declare (type u32 off size) (ignorable size))
  (case (logand off #x3C)
    (#x00 *awacs-ctrl*)
    (#x04 *awacs-codec-ctrl*)
    (#x08 *awacs-codec-stat*)
    (#x0C *awacs-clip*)
    (#x10 *awacs-swap*)
    (#x14 *awacs-dma-addr*)
    (#x18 *awacs-dma-len*)
    (t 0)))

(defun awacs-write (off size val)
  (declare (type u32 off size val) (ignorable size))
  (case (logand off #x3C)
    (#x00 (setq *awacs-ctrl* val) (awacs-update-rate))
    (#x04 (setq *awacs-codec-ctrl* val)
          (let ((sub (ldb (byte 3 12) val)))
            (declare (type u8 sub))
            (case sub
              (1 (setq *awacs-mute* (if (logbitp 9 val) 1 0)))
              (2 (setq *awacs-vol-l* (ldb (byte 4 6) val)
                       *awacs-vol-r* (ldb (byte 4 0) val)))
              (4 (setq *awacs-vol-l* (ldb (byte 4 6) val)
                       *awacs-vol-r* (ldb (byte 4 0) val)))
              (t nil))))
    (#x0C (setq *awacs-clip* 0))
    (#x10 (setq *awacs-swap* val))
    (#x14 (setq *awacs-dma-addr* (logand val #x00FFFFFF) *awacs-dma-pos* 0))
    (#x18 (setq *awacs-dma-len* (logand val #x000FFFFC) *awacs-dma-pos* 0))
    (t nil))
  nil)
