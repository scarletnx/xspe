;;;; stmfts.lisp - STMicroelectronics' FingerTip S (FTS4) touch controller: its commands, its events, a finger on it.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Not a slave of registers like parts.lisp's: a write transfer is a command
;;;; with its arguments, and the read after it, by a repeated START or a
;;;; transfer of its own, takes the answer ([HEKATE] bdk/input/touch.c and
;;;; touch.h, [LINUXSTMFTS]). What waits is on a stack of 32 events of 8 bytes,
;;;; and the interrupt line is low while there is one:
;;;;
;;;;   * B6h hh ll: the chip's registers from hhll on (the chip's identity from
;;;;     0004h, the events waiting twice over in 0024h); with a value after
;;;;     them, a write (80h to 0028h resets);
;;;;   * D0h hh ll: the firmware's memory (0060h where its information is);
;;;;   * 80h the identity, 85h one event, 86h every event, 87h the newest, the
;;;;     others dropped; A0h reset, A1h no events, 92h and 93h sensing off and on;
;;;;   * A3h, A4h, FCh the tuning, A7h the test of the panel and CFh 01h the
;;;;     panel's three pins: each ends in an event.
;;;;
;;;; A finger is an event 03h, 05h or 04h (down, moved, up), the finger's number
;;;; in bits 7:4: X 11:4, Y 11:4, X 3:0 over Y 3:0, then its size and angle. Four
;;;; fingers here. The time a command takes is not described: its event is there
;;;; at once. The panel (a NISSHA NFT-K12D, by its pins) and the versions are
;;;; the model's values. The flash's commands are not described, and said once.

(in-package :dev.bus.i2c)

(defconstant +fts-events+ 32)

(defstruct (stmfts (:conc-name fts-))
  (cmd (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0) :type (simple-array (unsigned-byte 8) (8)))
  (n 0 :type (unsigned-byte 32))          ; the bytes of the command so far, those past the eighth counted alone
  (from 0 :type (unsigned-byte 8))        ; what a read takes: 0 zeros, 1 the registers, 2 the firmware's memory, 3 the
                                          ; bytes of OUT, 4 OUT, and the next event into it after every 8
  (at 0 :type (unsigned-byte 32))         ; its address, or its place
  (out (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0) :type (simple-array (unsigned-byte 8) (8)))
  (events (make-array 256 :element-type '(unsigned-byte 8) :initial-element 0) :type (simple-array (unsigned-byte 8) (256)))
  (first 0 :type (unsigned-byte 32))      ; the oldest event's place
  (count 0 :type (unsigned-byte 32))
  (held 1 :type (unsigned-byte 8))        ; 1 while the reset pin holds it: it answers nothing
  (sense 0 :type (unsigned-byte 8))
  (down (make-array 4 :element-type '(unsigned-byte 8) :initial-element 0) :type (simple-array (unsigned-byte 8) (4)))
  (x (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array (unsigned-byte 32) (4)))
  (y (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array (unsigned-byte 32) (4)))
  (said 0 :type (unsigned-byte 8)))

(defun fts-event (f b0 b1 b2 b3 b4)
  "an event of the bytes B0 to B4 waits; on a full stack the oldest goes"
  (declare (type stmfts f) (type u32 b0 b1 b2 b3 b4))
  (when (= (fts-count f) +fts-events+)
    (setf (fts-first f) (logand (+ (fts-first f) 1) 31) (fts-count f) (- (fts-count f) 1)))
  (let ((a (* 8 (logand (+ (fts-first f) (fts-count f)) 31))) (e (fts-events f)))
    (declare (type u32 a))
    (setf (aref e a) b0 (aref e (+ a 1)) b1 (aref e (+ a 2)) b2 (aref e (+ a 3)) b3 (aref e (+ a 4)) b4
          (aref e (+ a 5)) 0 (aref e (+ a 6)) 1 (aref e (+ a 7)) 0
          (fts-count f) (+ (fts-count f) 1)))
  nil)

(defun fts-next (f)
  "the oldest event into OUT and off the stack; zeros, no event, when none waits"
  (declare (type stmfts f))
  (let ((some (/= (fts-count f) 0)) (a (* 8 (fts-first f))))
    (declare (type u32 a))
    (dotimes (k 8) (setf (aref (fts-out f) k) (if some (aref (fts-events f) (+ a k)) 0)))
    (when some (setf (fts-first f) (logand (+ (fts-first f) 1) 31) (fts-count f) (- (fts-count f) 1))))
  nil)

(defun fts-reset (f)
  "a reset: it senses nothing, and says that it is ready"
  (declare (type stmfts f))
  (setf (fts-n f) 0 (fts-from f) 0 (fts-first f) 0 (fts-count f) 0 (fts-sense f) 0)
  (dotimes (i 4) (setf (aref (fts-down f) i) 0))
  (fts-event f #x10 0 0 0 0)
  nil)

(defun fts-hold (f on)
  "the reset pin: ON 1 holds the chip, 0 lets it start"
  (declare (type stmfts f) (type u32 on))
  (when (/= on (fts-held f))
    (setf (fts-held f) on)
    (fts-reset f)
    (when (= on 1) (setf (fts-count f) 0)))
  nil)

(defun fts-register (f a)
  (declare (type stmfts f) (type u32 a))
  (case a
    (#x05 #x36) (#x06 #x70)               ; the chip
    (#x07 #x01) (#x08 #x00)               ; the firmware's version
    (#x09 #x10) (#x0A #x01)               ; the configuration and its version
    (#x24 (* 2 (fts-count f)))
    (t 0)))

(defun fts-memory (a)
  "the firmware's memory from D0h's address, a byte that means nothing before it: the information's address, then it"
  (declare (type u32 a))
  (case a
    (#x0062 #x80)
    (#x8002 #x10) (#x8003 #x02)           ; the firmware's number 00100200h
    (t 0)))

(defun fts-command (f)
  "the command that was written"
  (declare (type stmfts f))
  (let* ((n (fts-n f)) (c (aref (fts-cmd f) 0)) (a1 (aref (fts-cmd f) 1)) (a (logior (ash a1 8) (aref (fts-cmd f) 2))))
    (declare (type u32 n c a1 a))
    (setf (fts-n f) 0 (fts-from f) 0 (fts-at f) 0)
    (case c
      (#xB6 (cond ((= n 3) (setf (fts-from f) 1 (fts-at f) a))
                  ((and (> n 3) (= a #x28) (logbitp 7 (aref (fts-cmd f) 3))) (fts-reset f))))
      (#xD0 (when (= n 3) (setf (fts-from f) 2 (fts-at f) a)))
      (#x80 (setf (fts-from f) 1 (fts-at f) 5))
      (#x85 (fts-next f) (setf (fts-from f) 3))
      (#x86 (setf (fts-from f) 4))
      (#x87 (when (> (fts-count f) 1)
              (setf (fts-first f) (logand (+ (fts-first f) (- (fts-count f) 1)) 31) (fts-count f) 1))
       (fts-next f)
       (setf (fts-from f) 3))
      (#x91 (fts-event f #x11 0 0 0 0))
      (#x92 (setf (fts-sense f) 0)
            (dotimes (i 4) (setf (aref (fts-down f) i) 0)))
      (#x93 (setf (fts-sense f) 1))
      (#xA0 (fts-reset f))
      (#xA1 (setf (fts-count f) 0))
      (#xA2 (fts-event f #x16 0 0 0 0))
      (#xA3 (fts-event f #x16 1 0 0 0))
      (#xA4 (fts-event f #x16 2 0 0 0))
      (#xFC (fts-event f #x16 4 0 0 0))
      (#xA7 (fts-event f #x0F 5 0 0 0))
      (#xCF (when (= a1 1) (fts-event f #x20 1 1 1 1)))       ; the panel's pins 1 1 1
      ((#x84 #x90 #x94 #x95 #x97 #x9A #x9B #xB0 #xC3) nil) ; its status, sleep, hover, keys, the timer, what to look for
      (t (when (= (fts-said f) 0)
           (setf (fts-said f) 1)
           (say 0 "stmfts: the command " (hex c 2) "h is not described (said once)")))))
  nil)

(defun fts-put (f b)
  (declare (type stmfts f) (type u32 b))
  (when (< (fts-n f) 8) (setf (aref (fts-cmd f) (fts-n f)) (ldb (byte 8 0) b)))
  (setf (fts-n f) (+ (fts-n f) 1))
  nil)

(defun fts-get (f)
  "the next byte of the answer"
  (declare (type stmfts f))
  (let ((at (fts-at f)))
    (declare (type u32 at))
    (setf (fts-at f) (wrap 32 (+ at 1)))
    (case (fts-from f)
      (1 (fts-register f at))
      (2 (fts-memory at))
      (3 (if (< at 8) (aref (fts-out f) at) 0))
      (4 (when (= (logand at 7) 0) (fts-next f))
       (aref (fts-out f) (logand at 7)))
      (t 0))))

(defun fts-touch-finger (f id down x y)
  "finger ID (0..3) on the panel, DOWN 1, at X and Y in its own units, or lifted (DOWN 0)"
  (declare (type stmfts f) (type u32 id down x y))
  (when (and (= (fts-sense f) 1) (< id 4))
    (let ((was (aref (fts-down f) id)))
      (declare (type u32 was))
      (unless (or (= down was 0)
                  (and (= down was 1) (= x (aref (fts-x f) id)) (= y (aref (fts-y f) id))))
        (when (= down 1) (setf (aref (fts-x f) id) x (aref (fts-y f) id) y))
        (setf (aref (fts-down f) id) down)
        (let ((fx (aref (fts-x f) id)) (fy (aref (fts-y f) id)))
          (declare (type u32 fx fy))
          (fts-event f (logior (ash id 4) (cond ((= down 0) 4) ((= was 1) 5) (t 3)))
                     (ldb (byte 8 4) fx) (ldb (byte 8 4) fy)
                     (logior (ash (ldb (byte 4 0) fx) 4) (ldb (byte 4 0) fy)) 16)))))
  nil)

(defun fts-touch (f down x y)
  "finger 0 on the panel, DOWN 1, at X and Y in its own units, or none"
  (declare (type stmfts f) (type u32 down x y))
  (fts-touch-finger f 0 down x y))
