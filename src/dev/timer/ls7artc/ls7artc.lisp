;;;; ls7artc.lisp - the LS7A bridge's real-time clock: a calendar (TOY) and a counter of 32768 Hz (RTC), 3 alarms each.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; From [QEMU] (hw/rtc/ls7a_rtc.c; [LS7A1000] ch. 13 is the chip's own description). 32-bit registers:
;;;;
;;;;   20h, 60h       the trims: read 0
;;;;   24h, 28h       TOYWRITE0, TOYWRITE1: the calendar set. 2Ch, 30h: TOYREAD0, TOYREAD1, the calendar.
;;;;                  Word 0: month 31:26, day 25:21, hour 20:16, minute 15:10, second 9:4; word 1: years since 1900
;;;;   34h, 38h, 3Ch  TOYMATCH: year mod 64 31:26, month 25:22, day 21:17, hour 16:12, minute 11:6, second 5:0
;;;;   40h            RTCCTRL: bit 13 the counter runs, 11 the calendar runs, 8 the oscillator
;;;;   64h, 68h       RTCWRITE0, RTCREAD0: the counter's low 32 bits
;;;;   6Ch, 70h, 74h  RTCMATCH
;;;;
;;;; A half that does not run reads 0, and its registers but RTCCTRL take no write. An alarm is armed by a write and when
;;;; its half starts; it fires once, when its time is reached or already past, and raises DEV-IRQ bit 0. Nothing in the
;;;; device takes the line down again but the reset (QEMU's too).
;;;;
;;;; The time is the machine's: LS7ARTC-SET-NOW gives it in ticks of 32768 Hz since 1970.

(in-package :dev.timer.ls7artc)

(defconstant +ls7artc-hz+ 32768)
(defconstant +day+ 86400)

(defstruct (ls7artc (:include dev) (:conc-name rt-))
  (now 0 :type u64)
  (toy-offset 0 :type (signed-byte 64))          ; seconds that the calendar is ahead of the machine's time
  (rtc-offset 0 :type (signed-byte 64))          ; ticks
  (ctrl 0 :type u32)
  (toymatch (make-array 3 :element-type 'u32 :initial-element 0) :type (simple-array u32 (3)))
  (rtcmatch (make-array 3 :element-type 'u32 :initial-element 0) :type (simple-array u32 (3)))
  (armed 0 :type u32))                           ; bits 2:0 the calendar's alarms, 5:3 the counter's

(defun ls7artc-now (r) "the time that it was given last" (declare (type ls7artc r)) (rt-now r))

(defun toy-on-p (r) (declare (type ls7artc r)) (= (logand (rt-ctrl r) #x900) #x900))
(defun rtc-on-p (r) (declare (type ls7artc r)) (= (logand (rt-ctrl r) #x2100) #x2100))

(defun toy-seconds (r)
  "the calendar's time, seconds since 1970"
  (declare (type ls7artc r))
  (sext 64 (+ (ash (rt-now r) -15) (rt-toy-offset r))))

(defun counter (r)
  (declare (type ls7artc r))
  (sext 64 (+ (rt-now r) (rt-rtc-offset r))))

(defun seconds-of (year month day hour minute second)
  "a calendar's time as seconds since 1970; a month of 0 or 13 to 15 and a day of 0 count on into the next year or month"
  (declare (type (signed-byte 64) year month day hour minute second))
  (let* ((y (+ year (floor (- month 1) 12))) (m (+ (mod (- month 1) 12) 1)))
    (declare (type (signed-byte 64) y m))
    (+ (* +day+ (+ (civil-to-days y m 1 +civil-epoch-1970+) (- day 1))) (* 3600 hour) (* 60 minute) second)))

(defun toy-word (r)
  (declare (type ls7artc r))
  (let* ((s (toy-seconds r)) (ymd (days-to-civil (floor s +day+) +civil-epoch-1970+)) (d (mod s +day+)))
    (declare (type (signed-byte 64) s ymd d))
    (wrap 32 (logior (ash (civil-month ymd) 26) (ash (civil-day ymd) 21) (ash (floor d 3600) 16)
                     (ash (mod (floor d 60) 60) 10) (ash (mod d 60) 4)))))

(defun toy-year (r)
  "years since 1900"
  (declare (type ls7artc r))
  (- (civil-year (days-to-civil (floor (toy-seconds r) +day+) +civil-epoch-1970+)) 1900))

(defun toy-set (r year v)
  "the calendar set to YEAR and the fields of word 0, V"
  (declare (type ls7artc r) (type (signed-byte 64) year) (type u32 v))
  (setf (rt-toy-offset r)
        (sext 64 (- (seconds-of year (ldb (byte 6 26) v) (ldb (byte 5 21) v) (ldb (byte 5 16) v)
                                       (ldb (byte 6 10) v) (ldb (byte 6 4) v))
                           (ash (rt-now r) -15))))
  nil)

(defun toy-alarm (r k)
  "the time of the calendar's alarm K: its year is the one of the 64 that hold the calendar's now"
  (declare (type ls7artc r) (type u32 k))
  (let ((v (aref (rt-toymatch r) k)) (y (toy-year r)))
    (declare (type u32 v) (type (signed-byte 64) y))
    (seconds-of (+ 1900 (- y (logand y 63)) (ldb (byte 6 26) v)) (ldb (byte 4 22) v) (ldb (byte 5 17) v)
                (ldb (byte 5 12) v) (ldb (byte 6 6) v) (ldb (byte 6 0) v))))

(defun alarm-left (r a)
  "the ticks until alarm A (0 to 2 the calendar's, 3 to 5 the counter's); 0 when it is reached"
  (declare (type ls7artc r) (type u32 a))
  (let ((d (if (< a 3)
               (- (* +ls7artc-hz+ (- (toy-alarm r a) (toy-seconds r))) (logand (rt-now r) (- +ls7artc-hz+ 1)))
               (- (aref (rt-rtcmatch r) (- a 3)) (counter r)))))
    (declare (type (signed-byte 64) d))
    (if (<= d 0) 0 d)))

(defun check-alarms (r)
  (declare (type ls7artc r))
  (dotimes (a 6)
    (when (and (logbitp a (rt-armed r)) (= (alarm-left r a) 0))
      (setf (rt-armed r) (logandc2 (rt-armed r) (ash 1 a))
            (dev-irq r) 1)))
  nil)

(defun ls7artc-set-now (r ticks)
  "the machine's time: TICKS of 32768 Hz since 1970"
  (declare (type ls7artc r) (type u64 ticks))
  (setf (rt-now r) ticks)
  (when (/= (rt-armed r) 0) (check-alarms r))
  nil)

(defun ls7artc-next (r)
  "the ticks until the next alarm, FFFFFFFFh for none so near"
  (declare (type ls7artc r))
  (let ((n #xFFFFFFFF))
    (declare (type u64 n))
    (dotimes (a 6)
      (when (logbitp a (rt-armed r)) (setq n (min n (alarm-left r a)))))
    n))

(defun arm (r bits)
  (declare (type ls7artc r) (type u32 bits))
  (setf (rt-armed r) (logior (rt-armed r) bits))
  (check-alarms r))

(defun control-written (r old)
  "a half that starts arms its alarms, one that stops disarms them"
  (declare (type ls7artc r) (type u32 old))
  (let ((new (rt-ctrl r)) (toy (logand old #x900)) (rtc (logand old #x2100)))
    (declare (type u32 new toy rtc))
    (cond ((and (toy-on-p r) (/= toy #x900)) (arm r #b000111))
          ((/= (logand new #x900) #x900) (setf (rt-armed r) (logand (rt-armed r) #b111000))))
    (cond ((and (rtc-on-p r) (/= rtc #x2100)) (arm r #b111000))
          ((/= (logand new #x2100) #x2100) (setf (rt-armed r) (logand (rt-armed r) #b000111)))))
  nil)

(defdevice ls7artc :size #x100 :width 32 :order :le :state (ls7artc r :declared t))
(defdevreg ls7artc toy-write0 #x24 :access :wo :keep 0 :write ((when (toy-on-p r) (toy-set r (+ 1900 (toy-year r)) v))))
(defdevreg ls7artc toy-write1 #x28 :access :wo :keep 0
  :write ((when (toy-on-p r) (toy-set r (+ 1900 (sext 32 v)) (toy-word r)))))
(defdevreg ls7artc toy-read0 #x2C :access :ro :moves t :read (if (toy-on-p r) (toy-word r) 0))
(defdevreg ls7artc toy-read1 #x30 :access :ro :moves t :read (if (toy-on-p r) (wrap 32 (toy-year r)) 0))
(defdevreg ls7artc toy-match (#x34 :count 3) :keep 0 :read (aref (rt-toymatch r) i)
  :write ((when (toy-on-p r) (setf (aref (rt-toymatch r) i) v) (arm r (ash 1 i)))))
(defdevreg ls7artc control #x40 :place (rt-ctrl r) :reset 0 :write ((control-written r old)))
(defdevreg ls7artc rtc-write #x64 :access :wo :keep 0
  :write ((when (rtc-on-p r) (setf (rt-rtc-offset r) (sext 64 (- v (rt-now r)))))))
(defdevreg ls7artc rtc-read #x68 :access :ro :moves t :read (if (rtc-on-p r) (wrap 32 (counter r)) 0))
(defdevreg ls7artc rtc-match (#x6C :count 3) :keep 0 :read (aref (rt-rtcmatch r) i)
  :write ((when (rtc-on-p r) (setf (aref (rt-rtcmatch r) i) v) (arm r (ash 8 i)))))
(define-device-access ls7artc)

(defun ls7artc-reset (r)
  "the alarms off and the control 0; the calendar and the counter keep their time"
  (declare (type ls7artc r))
  (dev-reset r)
  (ls7artc-registers-reset r)
  (setf (rt-armed r) 0)
  (dotimes (k 3) (setf (aref (rt-toymatch r) k) 0 (aref (rt-rtcmatch r) k) 0))
  nil)
