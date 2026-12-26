;;;; riot.lisp - Atari 7800 RIOT 6532 (0280h-02FFh, 1.19 MHz timer + ports + 128B RAM) and TIA audio/input bridge.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware description from [A7800-SG], [MCS6532], and [MAME] (src/mame/atari/a7800.cpp).
;;;; RIOT 6532 runs on the slow 1.19 MHz clock (master/6). Port A reads P0/P1 directions;
;;;; Port B reads Reset (bit 0), Select (bit 1), Pause (bit 3), Difficulty (bits 6-7),
;;;; and bits 2/4 select 2-button ProLine controller mode for TIA INPT0..INPT3 / INPT4..INPT5.

(in-package :sys.a7800)

(defhid-pad a7800-pad
  (up      :button :place (-30 -10) :bit 0)
  (down    :button :place (-30 10)  :bit 1)
  (left    :button :place (-40 0)   :bit 2)
  (right   :button :place (-20 0)   :bit 3)
  (fire1   :button :place (30 10)   :bit 4)
  (fire2   :button :place (40 0)    :bit 5)
  (select  :button :place (-10 -5)  :bit 6 :role :select)
  (pause   :button :place (10 -5)   :bit 7 :role :start)
  (paddle0 :axis   :axis :x :place (-15 20) :form :u8)
  (paddle1 :axis   :axis :y :place (-15 20) :form :u8))

(declaim (type (simple-array u8 (128)) *riot-ram*)
         (type (simple-array u8 (2)) *joy-dir* *joy-btn1* *joy-btn2*)
         (type (simple-array u8 (4)) *paddle-pos*)
         (type (simple-array u64 (4)) *inpt-charge*)
         (type u8 *ora* *ddra* *orb* *ddrb* *tim-count* *tim-flag* *tim-free*
                  *sw-reset* *sw-select* *sw-pause* *sw-diff0* *sw-diff1*
                  *tia-vblank* *tia-latch0* *tia-latch1*)
         (type u16 *tim-div* *tim-acc*))

(defparameter *riot-ram*   (make-array 128 :element-type 'u8 :initial-element 0))
(defparameter *joy-dir*    (make-array 2 :element-type 'u8 :initial-element 0))
(defparameter *joy-btn1*   (make-array 2 :element-type 'u8 :initial-element 0))
(defparameter *joy-btn2*   (make-array 2 :element-type 'u8 :initial-element 0))
(defparameter *paddle-pos* (make-array 4 :element-type 'u8 :initial-element 128))
(defparameter *inpt-charge* (make-array 4 :element-type 'u64 :initial-element 0))

(defparameter *ora* 0)
(defparameter *ddra* 0)
(defparameter *orb* 0)
(defparameter *ddrb* 0)
(defparameter *tim-count* 0)
(defparameter *tim-div* 1)
(defparameter *tim-acc* 0)
(defparameter *tim-flag* 0)
(defparameter *tim-free* 1)
(defparameter *sw-reset* 1)
(defparameter *sw-select* 1)
(defparameter *sw-pause* 1)
(defparameter *sw-diff0* 1)
(defparameter *sw-diff1* 1)
(defparameter *tia-vblank* 0)
(defparameter *tia-latch0* 1)
(defparameter *tia-latch1* 1)

(defun riot-reset ()
  (dotimes (i 128) (setf (aref *riot-ram* i) 0))
  (dotimes (i 2) (setf (aref *joy-dir* i) 0 (aref *joy-btn1* i) 0 (aref *joy-btn2* i) 0))
  (dotimes (i 4) (setf (aref *paddle-pos* i) 128 (aref *inpt-charge* i) 0))
  (setq *ora* 0 *ddra* 0 *orb* 0 *ddrb* 0
        *tim-count* 0 *tim-div* 1 *tim-acc* 0 *tim-flag* 0 *tim-free* 1
        *sw-reset* 1 *sw-select* 1 *sw-pause* 1 *sw-diff0* 1 *sw-diff1* 1
        *tia-vblank* 0 *tia-latch0* 1 *tia-latch1* 1)
  nil)

(defun riot-tick-119 ()
  "advance RIOT 6532 interval timer by one 1.19 MHz cycle [MCS6532]"
  (if (/= *tim-free* 0)
      (setq *tim-count* (wrap 8 (- *tim-count* 1)))
      (progn
        (setq *tim-acc* (+ *tim-acc* 1))
        (when (>= *tim-acc* *tim-div*)
          (setq *tim-acc* 0)
          (if (= *tim-count* 0)
              (setq *tim-count* #xFF *tim-flag* 1 *tim-free* 1)
              (setq *tim-count* (wrap 8 (- *tim-count* 1)))))))
  nil)

(defun riot-pa-pins ()
  (let ((j0 (aref *joy-dir* 0))
        (j1 (aref *joy-dir* 1)))
    (declare (type u8 j0 j1))
    (wrap 8 (lognot (logior (if (logbitp 0 j0) #x10 0)
                            (if (logbitp 1 j0) #x20 0)
                            (if (logbitp 2 j0) #x40 0)
                            (if (logbitp 3 j0) #x80 0)
                            (if (logbitp 0 j1) #x01 0)
                            (if (logbitp 1 j1) #x02 0)
                            (if (logbitp 2 j1) #x04 0)
                            (if (logbitp 3 j1) #x08 0))))))

(defun riot-pb-pins ()
  (logior (if (= *sw-reset* 1) #x01 0)
          (if (= *sw-select* 1) #x02 0)
          #x04
          (if (= *sw-pause* 1) #x08 0)
          #x10
          #x20
          (if (= *sw-diff0* 1) #x40 0)
          (if (= *sw-diff1* 1) #x80 0)))

(defun riot-pa-read ()
  (logior (logand *ora* *ddra*)
          (logand (riot-pa-pins) (wrap 8 (lognot *ddra*)))))

(defun riot-pb-read ()
  (logior (logand *orb* *ddrb*)
          (logand (riot-pb-pins) (wrap 8 (lognot *ddrb*)))))

(defun riot-intim-read ()
  (setq *tim-flag* 0)
  (when (= *tim-free* 1)
    (setq *tim-free* 0 *tim-acc* 0))
  *tim-count*)

(defun riot-tim-write (sel v)
  (declare (type u8 sel v))
  (setq *tim-count* v
        *tim-div* (case (logand sel 3) (0 1) (1 8) (2 64) (t 1024))
        *tim-acc* 0
        *tim-flag* 0
        *tim-free* 0)
  nil)

(defdevice riot-r :size #x20 :width 8 :rest #xFF)
(defdevreg riot-r swcha   (#x00 :count 4 :stride 8) :access :ro :read (riot-pa-read))
(defdevreg riot-r swacnt  (#x01 :count 4 :stride 8) :access :ro :place *ddra*)
(defdevreg riot-r swchb   (#x02 :count 4 :stride 8) :access :ro :read (riot-pb-read))
(defdevreg riot-r swbcnt  (#x03 :count 4 :stride 8) :access :ro :place *ddrb*)
(defdevreg riot-r intim-a (#x04 :count 4 :stride 8) :access :ro :read-acts t :read (riot-intim-read))
(defdevreg riot-r intim-b (#x06 :count 4 :stride 8) :access :ro :read-acts t :read (riot-intim-read))
(defdevreg riot-r timin-a (#x05 :count 4 :stride 8) :access :ro :read (ash *tim-flag* 7))
(defdevreg riot-r timin-b (#x07 :count 4 :stride 8) :access :ro :read (ash *tim-flag* 7))
(define-device-access riot-r :read riot-read)

(defdevice riot-w :size #x20 :width 8)
(defdevreg riot-w swcha   (#x00 :count 4 :stride 8) :access :wo :place *ora*)
(defdevreg riot-w swacnt  (#x01 :count 4 :stride 8) :access :wo :place *ddra*)
(defdevreg riot-w swchb   (#x02 :count 4 :stride 8) :access :wo :place *orb*)
(defdevreg riot-w swbcnt  (#x03 :count 4 :stride 8) :access :wo :place *ddrb*)
(defdevreg riot-w timset  (#x14 :count 4) :access :wo :keep 0 :write ((riot-tim-write i v)))
(defdevreg riot-w timirq  (#x1C :count 4) :access :wo :keep 0 :write ((riot-tim-write i v)))
(define-device-access riot-w :write riot-write)

(defun riot-peek (off)
  (declare (type u8 off))
  (let ((r (logand off #x1F)))
    (declare (type u8 r))
    (cond ((= (logand r 4) 0) (riot-read (logand r 3)))
          ((= (logand r 1) 0) *tim-count*)
          (t (ash *tim-flag* 7)))))

(defun riot-ram-read (off) (declare (type u8 off)) (aref *riot-ram* (logand off #x7F)))
(defun riot-ram-write (off v) (declare (type u8 off v)) (setf (aref *riot-ram* (logand off #x7F)) v) nil)

;;; ---- TIA audio & 2-button ProLine / paddle input ports (0000h..001Fh when locked) ---------------

(defun tia-2btn-mode-p (port)
  "1 when SWCHB/SWBCNT drives Port PORT (0 or 1) into Atari 7800 2-button ProLine mode [A7800-SG]"
  (declare (type u8 port))
  (let ((bit (if (= port 0) 2 4)))
    (declare (type u8 bit))
    (if (and (logbitp bit *ddrb*) (logbitp bit *orb*)) 1 0)))

(defun tia-read-inpt (idx)
  "TIA INPT0..INPT3 (0..3) and INPT4..INPT5 (4..5) in D7 [A7800-SG] [MAME a7800.cpp]"
  (declare (type u8 idx))
  (cond
    ((< idx 4)
     (let ((port (ash idx -1))
           (btn (logand idx 1)))
       (declare (type u8 port btn))
       (if (= (tia-2btn-mode-p port) 1)
           ;; 2-button ProLine mode: bit 7 = 1 when pressed (INPT0/2 = Right, INPT1/3 = Left)
           (if (= (if (= btn 0) (aref *joy-btn1* port) (aref *joy-btn2* port)) 1) #x80 #x00)
           ;; Paddle charge mode (dumped while VBLANK bit 7 = 1)
           (if (logbitp 7 *tia-vblank*)
               #x00
               (let ((thresh (* (the u64 (aref *paddle-pos* idx)) 1300)))
                 (declare (type u64 thresh))
                 (if (>= (wrap 64 (- *master-cycles* (aref *inpt-charge* idx))) thresh) #x80 #x00))))))
    (t
     (let* ((port (- idx 4))
            (pressed (if (or (= (aref *joy-btn1* port) 1) (= (aref *joy-btn2* port) 1)) 1 0))
            (pin (if (= pressed 1) 0 1)))
       (declare (type u8 port pressed pin))
       (if (logbitp 6 *tia-vblank*)
           (ash (if (= port 0) *tia-latch0* *tia-latch1*) 7)
           (ash pin 7))))))

(defdevice tia78-rd :size #x10 :width 8 :rest #x00)
(defdevreg tia78-rd inpt (#x08 :count 6) :access :ro :read (tia-read-inpt i))
(define-device-access tia78-rd :read tia-read-reg)

(defdevice tia78-wr :size #x20 :width 8)
(defdevreg tia78-wr vblank #x01 :place *tia-vblank*
  :write ((when (and (logbitp 7 old) (not (logbitp 7 v)))
            (dotimes (k 4) (setf (aref *inpt-charge* k) *master-cycles*)))
          (when (and (logbitp 6 old) (not (logbitp 6 v)))
            (setq *tia-latch0* 1 *tia-latch1* 1))))
(defdevreg tia78-wr wsync  #x02 :access :wo :keep 0
  :write ((setq *maria-wsync* 1) (setf (m6502-rdy *cpu*) 0)))
(defdevreg tia78-wr aud    (#x15 :count 6) :access :wo :keep 0
  :write ((tiasound-write i v)))
(define-device-access tia78-wr :write tia-write-reg)

(defun a78-poll-pads ()
  "poll host HID pads into Atari 7800 ProLine joysticks, paddles and console switches"
  (dotimes (p 2)
    (let* ((s (host-hid-sample p))
           (b (hid-pad-buttons a7800-pad s p)))
      (declare (type u64 s) (type u32 b))
      (setf (aref *joy-dir* p)  (logand b #x0F)
            (aref *joy-btn1* p) (if (logbitp 4 b) 1 0)
            (aref *joy-btn2* p) (if (logbitp 5 b) 1 0)
            (aref *paddle-pos* (* p 2))       (hid-pad-axis a7800-pad paddle0 p s)
            (aref *paddle-pos* (+ (* p 2) 1)) (hid-pad-axis a7800-pad paddle1 p s))
      (when (= p 0)
        (setq *sw-select* (if (logbitp 6 b) 0 1)
              *sw-pause*  (if (logbitp 7 b) 0 1)))))
  (when (logbitp 6 *tia-vblank*)
    (when (or (= (aref *joy-btn1* 0) 1) (= (aref *joy-btn2* 0) 1)) (setq *tia-latch0* 0))
    (when (or (= (aref *joy-btn1* 1) 1) (= (aref *joy-btn2* 1) 1)) (setq *tia-latch1* 0)))
  nil)
