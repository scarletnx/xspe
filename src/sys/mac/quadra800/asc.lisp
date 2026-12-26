;;;; asc.lisp - Apple Sound Chip (ASC) and Enhanced ASC (EASC) at $50F14000.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [MAME] (asc.cpp) and [QEMU] (hw/audio/asc.c facts,
;;;; no code copied):
;;;;   $000-$3FF  Channel A FIFO (1024 bytes) / Wavetable RAM
;;;;   $400-$7FF  Channel B FIFO (1024 bytes) / Wavetable RAM
;;;;   $800       VERSION ($00 = ASC, $B0 = EASC / Sonora / Quadra 800)
;;;;   $801       MODE (0=off, 1=FIFO stereo 22.257 kHz, 2=4-voice wavetable)
;;;;   $802       CONTROL (bit 0=PWM/analog, bit 1=stereo)
;;;;   $803       FIFO_MODE (bit 7=clear FIFOs)
;;;;   $804       FIFO_IRQ_STAT (bit 0=ChA half-empty, 1=ChA full, 2=ChB half-empty, 3=ChB full; read clears)
;;;;   $805       WAVETABLE_CTRL
;;;;   $806       VOLUME (bits 7:5)
;;;;   $807       CLOCK_RATE (0=22.257 kHz, 2=22.05 kHz, 3=44.1 kHz)
;;;;   $810-$82F  4-voice wavetable phase/increment (8 bytes per voice)
;;;;   $830-$83F  EASC extensions (ChA/ChB ctrl/vol, IRQ enable)
;;;;
;;;; FIFO drain ticks at 22.257 kHz and asserts VIA2 CB1 (+via-irq-cb1+) when active.

(in-package :sys.mac)

(declaim (type (simple-array u8 (2048)) *asc-fifo*)
         (type (simple-array u8 (64)) *asc-regs*)
         (type (simple-array u16 (2)) *asc-head* *asc-cnt*)
         (type u32 *asc-accum* *asc-samples*))

(defparameter *asc-fifo* (make-array 2048 :element-type 'u8 :initial-element #x80))
(defparameter *asc-regs* (make-array 64 :element-type 'u8 :initial-element 0))
(defparameter *asc-head* (make-array 2 :element-type 'u16 :initial-element 0))
(defparameter *asc-cnt*  (make-array 2 :element-type 'u16 :initial-element 0))
(defparameter *asc-accum* 0)
(defparameter *asc-samples* 0)

(defun asc-power-on ()
  (dotimes (i 2048) (setf (aref *asc-fifo* i) #x80))
  (dotimes (i 64) (setf (aref *asc-regs* i) 0))
  (dotimes (c 2)
    (setf (aref *asc-head* c) 0
          (aref *asc-cnt* c) 0))
  ;; Version $B0 for EASC (Quadra / Classic II / LC III / PB140+), $00 for ASC
  (setf (aref *asc-regs* #x00)
        (with-machine-model (mac) (feature-case (:snd-easc #xB0) (t #x00))))
  (setq *asc-accum* 0 *asc-samples* 0)
  nil)

(defun asc-fifo-push (ch b)
  (declare (type u8 ch b))
  (let ((cnt (aref *asc-cnt* ch)))
    (declare (type u16 cnt))
    (when (< cnt 1024)
      (let ((tail (logand (+ (aref *asc-head* ch) cnt) 1023)))
        (declare (type u16 tail))
        (setf (aref *asc-fifo* (+ (* ch 1024) tail)) b
              (aref *asc-cnt* ch) (+ cnt 1))
        (when (= (+ cnt 1) 1024)
          (setf (aref *asc-regs* #x04)
                (logior (aref *asc-regs* #x04) (if (= ch 0) #x02 #x08)))))))
  nil)

(defun asc-read8 (off)
  (declare (type u32 off))
  (let ((a (logand off #xFFF)))
    (declare (type u32 a))
    (cond
      ((< a #x800) (aref *asc-fifo* a))
      ((< a #x840)
       (let* ((r (- a #x800))
              (v (aref *asc-regs* r)))
         (declare (type u32 r) (type u8 v))
         (when (= r #x04) ; reading FIFO_IRQ_STAT clears pending flags
           (setf (aref *asc-regs* #x04) 0))
         v))
      (t 0))))

(defun asc-write8 (off v)
  (declare (type u32 off) (type u8 v))
  (let ((a (logand off #xFFF)))
    (declare (type u32 a))
    (cond
      ((< a #x400)
       (if (= (aref *asc-regs* #x01) 1)
           (asc-fifo-push 0 v)
           (setf (aref *asc-fifo* a) v)))
      ((< a #x800)
       (if (= (aref *asc-regs* #x01) 1)
           (asc-fifo-push 1 v)
           (setf (aref *asc-fifo* a) v)))
      ((< a #x840)
       (let ((r (- a #x800)))
         (declare (type u32 r))
         (unless (= r #x00) ; VERSION is read-only
           (setf (aref *asc-regs* r) v))
         (when (and (= r #x03) (/= (logand v #x80) 0)) ; FIFO clear
           (setf (aref *asc-head* 0) 0 (aref *asc-cnt* 0) 0
                 (aref *asc-head* 1) 0 (aref *asc-cnt* 1) 0
                 (aref *asc-regs* #x04) #x05))))
      (t nil)))
  nil)

(defun asc-tick (cpu-cycles)
  "Drain ASC/EASC FIFOs at ~22.257 kHz when FIFO mode is enabled; raise VIA2 CB1 on half-empty."
  (declare (type u32 cpu-cycles))
  (when (= (aref *asc-regs* #x01) 1)
    (let* ((hz (with-machine-model (mac) (model-value :clock-hz)))
           (step (max 1 (floor hz 22257)))
           (acc (+ *asc-accum* cpu-cycles)))
      (declare (type u32 hz step acc))
      (loop while (>= acc step) do
        (setq acc (- acc step)
              *asc-samples* (wrap 32 (+ *asc-samples* 1)))
        (dotimes (c 2)
          (let ((cnt (aref *asc-cnt* c)))
            (declare (type u16 cnt))
            (when (> cnt 0)
              (setf (aref *asc-head* c) (logand (+ (aref *asc-head* c) 1) 1023)
                    (aref *asc-cnt* c) (- cnt 1))
              (when (<= (- cnt 1) 512)
                (setf (aref *asc-regs* #x04)
                      (logior (aref *asc-regs* #x04) (if (= c 0) #x01 #x04)))
                (via-raise-ifr 1 +via-irq-cb1+))))))
      (setq *asc-accum* acc)))
  nil)
