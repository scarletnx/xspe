;;;; vsu.lisp - Nintendo Virtual Boy VSU 6-channel wavetable + noise audio synthesizer (core:audio out).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :sys.vb)

;;; ---- State arrays ----
(declaim (type (simple-array u8 (160)) *vsu-wave*))
(defparameter *vsu-wave* (make-array 160 :element-type 'u8 :initial-element 0))

(declaim (type (simple-array u8 (32)) *vsu-mod*))
(defparameter *vsu-mod* (make-array 32 :element-type 'u8 :initial-element 0))

(declaim (type (simple-array u8 (6)) *vsu-intl*))
(defparameter *vsu-intl* (make-array 6 :element-type 'u8 :initial-element 0))

(declaim (type (simple-array u8 (6)) *vsu-lrv*))
(defparameter *vsu-lrv* (make-array 6 :element-type 'u8 :initial-element 0))

(declaim (type (simple-array u16 (6)) *vsu-freq*))
(defparameter *vsu-freq* (make-array 6 :element-type 'u16 :initial-element 0))

(declaim (type (simple-array u16 (6)) *vsu-ev0*))
(defparameter *vsu-ev0* (make-array 6 :element-type 'u16 :initial-element 0))

(declaim (type (simple-array u16 (6)) *vsu-ev1*))
(defparameter *vsu-ev1* (make-array 6 :element-type 'u16 :initial-element 0))

(declaim (type (simple-array u8 (6)) *vsu-ram*))
(defparameter *vsu-ram* (make-array 6 :element-type 'u8 :initial-element 0))

(declaim (type u8 *vsu-sweep*))
(defparameter *vsu-sweep* 0)

(declaim (type (simple-array u32 (6)) *vsu-phase*))
(defparameter *vsu-phase* (make-array 6 :element-type 'u32 :initial-element 0))

(declaim (type (simple-array u8 (6)) *vsu-env*))
(defparameter *vsu-env* (make-array 6 :element-type 'u8 :initial-element 0))

(declaim (type (simple-array u16 (6)) *vsu-env-tick*))
(defparameter *vsu-env-tick* (make-array 6 :element-type 'u16 :initial-element 0))

(declaim (type u32 *vsu-lfsr*))
(defparameter *vsu-lfsr* #x7FFF)

(declaim (type (simple-array u8 (8)) *vsu-taps*))
(defparameter *vsu-taps* (make-array 8 :element-type 'u8 :initial-contents '(14 10 13 4 8 6 9 11)))

(defvar *vsu-rs* (make-aud-rs))
(declaim (type u8 *vsu-out*))
(defparameter *vsu-out* 0)

;;; ---- Reset ----
(defun vsu-reset ()
  (dotimes (i 160) (setf (aref *vsu-wave* i) 0))
  (dotimes (i 32)  (setf (aref *vsu-mod* i) 0))
  (dotimes (i 6)
    (setf (aref *vsu-intl* i) 0)
    (setf (aref *vsu-lrv* i) 0)
    (setf (aref *vsu-freq* i) 0)
    (setf (aref *vsu-ev0* i) 0)
    (setf (aref *vsu-ev1* i) 0)
    (setf (aref *vsu-ram* i) 0)
    (setf (aref *vsu-phase* i) 0)
    (setf (aref *vsu-env* i) 0)
    (setf (aref *vsu-env-tick* i) 0))
  (setq *vsu-sweep* 0)
  (setq *vsu-lfsr* #x7FFF)
  (setq *vsu-out* 0)
  (sched-in +ev-vsu+ +vsu-sample-cycles+)
  nil)

;;; ---- The registers: bytes, all of them write-only ----
;; wave and modulation RAM take a byte at every address of a word; a channel's registers are every 40h
(defdevice vsu :size #x800 :width 8)
(defdevreg vsu wave      (#x000 :count #x280 :stride 1) :access :wo :place (aref *vsu-wave* (ash i -2)) :keep #x3F)
(defdevreg vsu mod       (#x280 :count #x180 :stride 1) :access :wo :place (aref *vsu-mod* (logand (ash i -2) #x1F)))
(defdevreg vsu intl      (#x400 :count 6 :stride #x40) :access :wo :place (aref *vsu-intl* i))
(defdevreg vsu lrv       (#x404 :count 6 :stride #x40) :access :wo :place (aref *vsu-lrv* i))
;; a frequency is 11 bits, in two bytes
(defdevreg vsu freq-low  (#x408 :count 6 :stride #x40) :access :wo :place (ldb (byte 8 0) (aref *vsu-freq* i))
  :write ((setf (aref *vsu-freq* i) (logand (aref *vsu-freq* i) #x7FF))))
(defdevreg vsu freq-high (#x40C :count 6 :stride #x40) :access :wo :place (ldb (byte 8 8) (aref *vsu-freq* i)) :keep #x07)
(defdevreg vsu ev0       (#x410 :count 6 :stride #x40) :access :wo :place (aref *vsu-ev0* i)
  :write ((setf (aref *vsu-env* i) (ash v -4))))
(defdevreg vsu ev1       (#x414 :count 6 :stride #x40) :access :wo :place (aref *vsu-ev1* i) :keep #x73)
(defdevreg vsu ram       (#x418 :count 6 :stride #x40) :access :wo :place (aref *vsu-ram* i) :keep #x0F)
;; channel 5 alone has the sweep and modulation control
(defdevreg vsu sweep     #x51C :access :wo :place *vsu-sweep*)
(defdevreg vsu stop      #x580 :access :wo
  :fields ((all 0 1 :act ((dotimes (ch 6)
                            (setf (aref *vsu-intl* ch) (logandc2 (aref *vsu-intl* ch) #x80)))))))
(define-device-access vsu :write vsu-write8)

(defun vsu-write16 (pa v)
  (declare (type u32 pa) (type u16 v))
  (vsu-write8 pa (ldb (byte 8 0) v))
  nil)

(defun vsu-write32 (pa v)
  (declare (type u32 pa) (type u32 v))
  (vsu-write8 pa (ldb (byte 8 0) v))
  nil)

;;; ---- Sample event ----
(defun vsu-sample-event ()
  (let ((suml 0) (sumr 0))
    (declare (type s32 suml sumr))
    (dotimes (ch 6)
      (let ((intl (aref *vsu-intl* ch)))
        (declare (type u8 intl))
        (when (logbitp 7 intl)
          (let* ((period (max 1 (- 2048 (aref *vsu-freq* ch))))
                 (inc    (floor (* #x10000 453) (* 4 period)))
                 (phase  (wrap 32 (+ (aref *vsu-phase* ch) inc)))
                 (idx    (logand (ash phase -16) 31))
                 (ram    (aref *vsu-ram* ch))
                 (wd     0)
                 (l-lvl  (ash (aref *vsu-lrv* ch) -4))
                 (r-lvl  (logand (aref *vsu-lrv* ch) #xF))
                 (env    (aref *vsu-env* ch)))
            (declare (type u32 period inc phase idx ram l-lvl r-lvl)
                     (type u8 env)
                     (type s32 wd))
            (setf (aref *vsu-phase* ch) phase)
            (if (= ch 5)
                (let* ((tap (aref *vsu-taps* (logand (ash (aref *vsu-ev1* 5) -4) 7)))
                       (bit (logxor (logand (ash *vsu-lfsr* -7) 1)
                                    (logand (ash *vsu-lfsr* (- tap)) 1)
                                    1)))
                  (declare (type u8 tap) (type u32 bit))
                  (setq *vsu-lfsr* (logior (logand (ash *vsu-lfsr* 1) #x7FFE) bit))
                  (setq wd (if (= (logand *vsu-lfsr* 1) 1) 31 -32)))
                (when (< ram 5)
                  (setq wd (- (aref *vsu-wave* (+ (* ram 32) idx)) 32))))
            (setq suml (+ suml (ash (* wd (the s32 l-lvl) (the s32 env)) -1)))
            (setq sumr (+ sumr (ash (* wd (the s32 r-lvl) (the s32 env)) -1)))))))
    (let ((l (aud-sat16 suml))
          (r (aud-sat16 sumr)))
      (declare (type s32 l r))
      (setq *vsu-last-l* l
            *vsu-last-r* r
            *vsu-samples* (+ *vsu-samples* 1))
      (when (= *vsu-out* 0)
        (setq *vsu-out*
              (if (and (= *audio-on* 1) (= (aout-start 44100) 1)) 1 2))
        (when (= *vsu-out* 1)
          (aud-rs-set *vsu-rs* 44100 (aout-rate) (aout-rule 0))))
      (when (= *vsu-out* 1)
        (aud-rs-feed (*vsu-rs* l r ol or)
          (aout-frame ol or))))
    (sched-in +ev-vsu+ +vsu-sample-cycles+))
  nil)
