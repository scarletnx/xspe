;;;; hid.lisp - hid:USER: the shared memory the application reads its buttons, circle pad and touch screen from.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; After ScarletNX's src/3ds/services/hid.c ([SCARLETNX], from Azahar's
;;;; hid.cpp, checked against 3DBrew's "HID Shared Memory") (unverified):
;;;; GetIPCHandles gives the block and five events (pad 1, pad 2, the
;;;; accelerometer, the gyroscope, the debug pad). Each section of the block
;;;; starts with the tick of its last wrap of the index and the one before,
;;;; then the index last written: the pad's from 0 (its state at #x1C, eight
;;;; entries of #x10 bytes from #x28: held, pressed, released, the circle
;;;; pad's x and y), the touch screen's from #xA8 (eight of 8 bytes from #xC8:
;;;; x, y, valid: 1 while pressed, 0 after a release, the last place kept),
;;;; the accelerometer's from #x108 and the gyroscope's from #x158 (a raw
;;;; entry of three s16 at #x18, then eight entries, the gyroscope 32, of
;;;; three s16 from #x20). The sensors sample from their first Enable to their
;;;; last Disable, each signalling its event, and are at rest: the
;;;; accelerometer reads gravity along -y, 512 a g (its raw entry -2x, -2z,
;;;; 2y), the gyroscope 0 (its raw entry x, z, -y), as Azahar's hid.cpp and
;;;; ScarletNX's hid.c write them; the gyroscope's calibration is 0, 6700 and
;;;; -6700 on each axis, Azahar's stand-in.
;;;;
;;;; The console samples the pad 234 times a second, the accelerometer 104 and
;;;; the gyroscope 101 [AZAHAR]; here each once a frame, at the vblank, which is
;;;; what a program that reads once a frame sees.
;;;;
;;;; The host's pad (src/lib/hosts.lisp: the DualShock's buttons) is the
;;;; 3DS's by position (unverified): circle A, cross B, triangle X, square Y,
;;;; L1 L, R1 R, L2 ZL, R2 ZR; the left stick is the circle pad (#x9A at its
;;;; rim, the mean of the sample and the two before it, the direction bits
;;;; past 40 of it, as Azahar's MAX_CIRCLEPAD_POS and CIRCLE_PAD_AVERAGING). The host's pointer
;;;; on the window's lower half, under the upper screen's middle 320 of 400, is
;;;; the touch screen (a pad script's touch front X Y, as the nds takes it).

(in-package :sys.ctr.hle)

(ctr-alias "hid:SPVR" "snx::ctr::hid")

(declaim (type u32 *hid-block* *hid-pad-index* *hid-touch-index* *hid-samples* *hid-accel-users* *hid-gyro-users*
               *hid-accel-index* *hid-gyro-index* *hid-touch-x* *hid-touch-y*)
         (type (simple-array u32 (6)) *hid-events*)
         (type (simple-array s32 (4)) *hid-circle*))
(defparameter *hid-block* 0)
(defparameter *hid-events* (make-array 6 :element-type 'u32 :initial-element 0))
(defparameter *hid-pad-index* 0)
(defparameter *hid-touch-index* 0)
(defparameter *hid-samples* 0)
(defparameter *hid-accel-users* 0)    ; the Enables not yet Disabled
(defparameter *hid-gyro-users* 0)
(defparameter *hid-accel-index* 0)
(defparameter *hid-gyro-index* 0)
(defparameter *hid-touch-x* 0)        ; the touch screen's last place
(defparameter *hid-touch-y* 0)
(defparameter *hid-circle* (make-array 4 :element-type 's32 :initial-element 0)) ; the circle pad's last x, y, the ones before

(defun hid-reset ()
  (setq *hid-block* 0 *hid-pad-index* 0 *hid-touch-index* 0 *hid-samples* 0 *hid-accel-users* 0 *hid-gyro-users* 0
        *hid-accel-index* 0 *hid-gyro-index* 0 *hid-touch-x* 0 *hid-touch-y* 0)
  (dotimes (i 6) (setf (aref *hid-events* i) 0))
  (dotimes (i 4) (setf (aref *hid-circle* i) 0))
  nil)

(defctr-command "snx::ctr::hid" #xA "GetIPCHandles"
  :out-handles ((memory copy) (pad1 copy) (pad2 copy) (accelerometer copy) (gyroscope copy) (debug-pad copy))
  (when (= *hid-block* 0)
    (setq *hid-block* (block-sys #x1000))
    (unless (= *hid-block* 0) (obj-ref *hid-block*))
    (dotimes (i 5) (setf (aref *hid-events* (+ i 1)) (event-new 0))))
  (setq memory (copy-handle *hid-block*) pad1 (copy-handle (aref *hid-events* 1))
        pad2 (copy-handle (aref *hid-events* 2)) accelerometer (copy-handle (aref *hid-events* 3))
        gyroscope (copy-handle (aref *hid-events* 4)) debug-pad (copy-handle (aref *hid-events* 5)))
  (if (= memory 0) +r-out-of-memory+ +ok+))

(defctr-command "snx::ctr::hid" #x11 "EnableAccelerometer"
  (setq *hid-accel-users* (+ *hid-accel-users* 1)) +ok+)
(defctr-command "snx::ctr::hid" #x12 "DisableAccelerometer"
  (when (> *hid-accel-users* 0) (setq *hid-accel-users* (- *hid-accel-users* 1))) +ok+)
(defctr-command "snx::ctr::hid" #x13 "EnableGyroscopeLow"
  (setq *hid-gyro-users* (+ *hid-gyro-users* 1)) +ok+)
(defctr-command "snx::ctr::hid" #x14 "DisableGyroscopeLow"
  (when (> *hid-gyro-users* 0) (setq *hid-gyro-users* (- *hid-gyro-users* 1))) +ok+)
;; 14.375 as a float: a degree a second for each raw unit
(defctr-command "snx::ctr::hid" #x15 "GetGyroscopeLowRawToDpsCoefficient"
  :outs ((coefficient u32))
  (setq coefficient #x41660000) +ok+)
;; each axis's zero, positive and negative as s16 (0, 6700, -6700), three of them in 18 bytes padded to 20: Azahar's
;; stand-in, "an approximate value taken from hw" [AZAHAR]
(defctr-command "snx::ctr::hid" #x16 "GetGyroscopeLowCalibrateParam"
  :outs ((param0 u32) (param1 u32) (param2 u32) (param3 u32) (param4 u32))
  (setq param0 #x1A2C0000 param1 #x0000E5D4 param2 #xE5D41A2C param3 #x1A2C0000 param4 #x0000E5D4)
  +ok+)
(defctr-command "snx::ctr::hid" #x17 "GetSoundVolume"
  :outs ((volume u32))
  (setq volume #x3F) +ok+)

;;; ---- the samples -----------------------------------------------------------------------------------

;; the 3DS's controls (buttons bits 0-11, ZL/ZR 14-15; circle pad cx/cy 0..255) solved onto *HID-CONTROLS*
(defhid-pad ctr-pad
  (a      :button :place (40 0)    :bit 0)
  (b      :button :place (30 10)   :bit 1)
  (select :button :place (-10 -5)  :bit 2 :role :select)
  (start  :button :place (10 -5)   :bit 3 :role :start)
  (right  :button :place (-20 0)   :bit 4)
  (left   :button :place (-40 0)   :bit 5)
  (up     :button :place (-30 -10) :bit 6)
  (down   :button :place (-30 10)  :bit 7)
  (r      :button :place (30 -30)  :bit 8)
  (l      :button :place (-30 -30) :bit 9)
  (x      :button :place (30 -10)  :bit 10)
  (y      :button :place (20 0)    :bit 11)
  (zl     :button :place (-30 -40) :bit 14)
  (zr     :button :place (30 -40)  :bit 15)
  (cx     :axis   :axis :x :place (-15 20) :form :u8)
  (cy     :axis   :axis :y :place (-15 20) :form :u8))

(defun stick-directions (x y)
  "the circle pad's direction bits: right 28, left 29, up 30, down 31, within 60 degrees of an axis"
  (declare (type s32 x y))
  (let ((ax (abs x)) (ay (abs y)) (bits 0))
    (declare (type u32 ax ay bits))
    (when (> (+ (* ax ax) (* ay ay)) 1600)
      (when (and (/= ax 0) (< (* ay 1000) (* ax 1732))) (setq bits (if (> x 0) (ash 1 28) (ash 1 29))))
      (when (or (= ax 0) (> (* ay 1000) (* ax 577))) (setq bits (logior bits (if (> y 0) (ash 1 30) (ash 1 31))))))
    bits))

(defun hid-advance (va section index)
  "SECTION's index is INDEX: at a wrap to 0, the ticks move on"
  (declare (type u32 va section index))
  (when (= index 0)
    (wr64 (+ va section 8) (rd64 (+ va section)))
    (wr64 (+ va section) *ticks*))
  (wr32 (+ va section #x10) index)
  nil)

(defun axis (v)
  "a stick's byte (centred at #x80) as the circle pad's -#x9A..#x9A, to the nearest"
  (declare (type u32 v))
  (let ((d (- (sext 32 (logand v #xFF)) #x80)))
    (declare (type s32 d))
    (floor (+ (* 2 (max -127 d) #x9A) 127) 254)))

(defun circle-mean (k v)
  "the mean of V and the circle pad's two samples before it on axis K (0 x, 1 y), truncated, as Azahar's; V kept"
  (declare (type u32 k) (type s32 v))
  (let ((m (truncate (+ v (aref *hid-circle* k) (aref *hid-circle* (+ k 2))) 3)))
    (declare (type s32 m))
    (setf (aref *hid-circle* (+ k 2)) (aref *hid-circle* k) (aref *hid-circle* k) v)
    m))

(defun sensor-sample (va section index count e0 e1 e2 r0 r1 r2 event)
  "a sensor's sample: the entry E0 E1 E2 at INDEX (of COUNT) of its SECTION, its raw entry R0 R1 R2, its event"
  (declare (type u32 va section index count event) (type s32 e0 e1 e2 r0 r1 r2) (ignorable count))
  (let ((e (+ va section #x20 (* index 6))))
    (declare (type u32 e))
    (wr16 e (wrap 16 e0)) (wr16 (+ e 2) (wrap 16 e1)) (wr16 (+ e 4) (wrap 16 e2))
    (wr16 (+ va section #x18) (wrap 16 r0)) (wr16 (+ va section #x1A) (wrap 16 r1))
    (wr16 (+ va section #x1C) (wrap 16 r2))
    (hid-advance va section index)
    (signal-obj (aref *hid-events* event)))
  nil)

;; the pen: the pointer on the window's lower half (the run interface's touch front, as the nds takes it),
;; the lower screen 320 pixels wide centred under the upper's 400
(defun pen-down (p)
  (declare (type u64 p))
  (let ((x (ash (* (ldb (byte 16 16) p) 400) -16)))
    (declare (type u32 x))
    (if (and (logbitp 32 p) (>= (ldb (byte 16 0) p) #x8000) (>= x 40) (< x 360)) 1 0)))

(defun hid-sample ()
  "a pad and touch sample in the block, the pad events signaled"
  (let ((va (if (= *hid-block* 0) 0 (oa *hid-block*))))
    (declare (type u32 va))
    (unless (= va 0)
      (setq *hid-samples* (+ *hid-samples* 1))
      (let* ((pad (host-hid-sample 0))
             (x (circle-mean 0 (axis (hid-pad-axis ctr-pad cx 0 pad))))
             (y (circle-mean 1 (- 0 (axis (hid-pad-axis ctr-pad cy 0 pad)))))
             (state (logior (hid-pad-buttons ctr-pad pad 0) (stick-directions x y) (if (= (pen-down (host-pointer 0)) 1) #x100000 0)))
             (i *hid-pad-index*) (e (+ va #x28 (* i #x10)))
             (old (rd32 (+ va #x28 (* (logand (+ i 7) 7) #x10)))) (changed (logxor state old)))
        (declare (type u64 pad) (type u32 state i e old changed) (type s32 x y))
        (wr32 e state)
        (wr32 (+ e 4) (logand changed state))
        (wr32 (+ e 8) (logand changed old))
        (wr16 (+ e 12) (wrap 16 x))
        (wr16 (+ e 14) (wrap 16 y))
        (wr32 (+ va #x1C) state)
        (hid-advance va 0 i)
        (setq *hid-pad-index* (logand (+ i 1) 7)))
      (let* ((p (host-pointer 0)) (i *hid-touch-index*) (e (+ va #xA8 #x20 (* i 8))) (down (= (pen-down p) 1)))
        (declare (type u64 p) (type u32 i e))
        (when down
          (setq *hid-touch-x* (- (ash (* (ldb (byte 16 16) p) 400) -16) 40)
                *hid-touch-y* (ash (* (- (ldb (byte 16 0) p) #x8000) 480) -16)))
        (wr16 e *hid-touch-x*)
        (wr16 (+ e 2) *hid-touch-y*)
        (wr32 (+ e 4) (if down 1 0))
        (hid-advance va #xA8 i)
        (setq *hid-touch-index* (logand (+ i 1) 7)))
      (signal-obj (aref *hid-events* 1))
      (signal-obj (aref *hid-events* 2))
      ;; the sensors at rest: gravity along -y, no turn
      (when (> *hid-accel-users* 0)
        (sensor-sample va #x108 *hid-accel-index* 8 0 -512 0 0 0 -1024 3)
        (setq *hid-accel-index* (logand (+ *hid-accel-index* 1) 7)))
      (when (> *hid-gyro-users* 0)
        (sensor-sample va #x158 *hid-gyro-index* 32 0 0 0 0 0 0 4)
        (setq *hid-gyro-index* (logand (+ *hid-gyro-index* 1) 31)))))
  nil)
