;;;; scc.lisp - Zilog Z85C30 ESCC dual-channel serial controller ($50F0C000 / $50F04000 / $9FFFF8).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [Z8530], [MAME] (z80scc.cpp, macquadra800.cpp, mac128.cpp)
;;;; and [QEMU] (hw/char/escc.c, hw/m68k/q800.c facts, no code copied):
;;;;   - Two independent full-duplex serial channels: Channel A (Modem) and Channel B (Printer).
;;;;   - WR0..WR15 / RR0..RR15 with register pointer, Point High command, WR2 vector,
;;;;     WR9 master interrupt control & channel/hardware reset, WR12/13 BRG time constant,
;;;;     WR14 local loopback, 8-byte RX/TX FIFOs per channel.
;;;;   - Quadra 800 primary ESCC at $50F0C000 (stride 2: +0 ChB Ctrl, +2 ChA Ctrl,
;;;;     +4 ChB Data, +6 ChA Data) and Mac II/Quadra compatibility alias at $50F04000.
;;;;   - Compact Mac (128K..Classic) read at $9FFFF8 (+0 ChB Ctrl, +2 ChA Ctrl, +4 ChB Data,
;;;;     +6 ChA Data) and write at $BFFFF9 (odd byte addresses).
;;;;   - Interrupt routed to MC68040/68k IPL 4 (*scc-irq*).

(in-package :sys.mac)

(declaim (type (simple-array u8 (32)) *scc-wr* *scc-rr*)
         (type (simple-array u8 (2)) *scc-ptr* *scc-rxh* *scc-rxc* *scc-txh* *scc-txc* *scc-txip*)
         (type (simple-array u8 (16)) *scc-rxb* *scc-txb*))

(defparameter *scc-wr*   (make-array 32 :element-type 'u8 :initial-element 0))
(defparameter *scc-rr*   (make-array 32 :element-type 'u8 :initial-element 0))
(defparameter *scc-ptr*  (make-array 2  :element-type 'u8 :initial-element 0))
(defparameter *scc-rxh*  (make-array 2  :element-type 'u8 :initial-element 0))
(defparameter *scc-rxc*  (make-array 2  :element-type 'u8 :initial-element 0))
(defparameter *scc-txh*  (make-array 2  :element-type 'u8 :initial-element 0))
(defparameter *scc-txc*  (make-array 2  :element-type 'u8 :initial-element 0))
(defparameter *scc-txip* (make-array 2  :element-type 'u8 :initial-element 0))
(defparameter *scc-rxb*  (make-array 16 :element-type 'u8 :initial-element 0))
(defparameter *scc-txb*  (make-array 16 :element-type 'u8 :initial-element 0))

(defun scc-update-irq ()
  (let ((ip 0)
        (mic (aref *scc-wr* 9)))
    (declare (type u8 ip mic))
    (dotimes (c 2)
      (let ((wr1 (aref *scc-wr* (+ (* c 16) 1)))
            (sh (if (= c 0) 3 0)))
        (declare (type u8 wr1 sh))
        (when (and (/= (logand wr1 #x18) 0) (> (aref *scc-rxc* c) 0))
          (setq ip (logior ip (ash 4 sh))))
        (when (and (/= (logand wr1 #x02) 0) (/= (aref *scc-txip* c) 0))
          (setq ip (logior ip (ash 2 sh))))))
    (setf (aref *scc-rr* 3) ip)
    (setq *scc-irq* (if (and (/= (logand mic #x08) 0) (/= ip 0)) 1 0))
    (q8-update-irq))
  nil)

(defun scc-reset-ch (c)
  (declare (type u8 c))
  (dotimes (r 16)
    (unless (or (= r 2) (= r 9))
      (setf (aref *scc-wr* (+ (* c 16) r)) 0
            (aref *scc-rr* (+ (* c 16) r)) 0)))
  ;; RR0: Tx Buffer Empty (#x04) + Tx Underrun (#x40) + CTS (#x20) + DCD (#x08)
  (setf (aref *scc-rr* (+ (* c 16) 0)) #x6C
        (aref *scc-rr* (+ (* c 16) 1)) #x01 ; All Sent
        (aref *scc-wr* (+ (* c 16) 15)) #xF8
        (aref *scc-ptr* c) 0
        (aref *scc-rxh* c) 0 (aref *scc-rxc* c) 0
        (aref *scc-txh* c) 0 (aref *scc-txc* c) 0
        (aref *scc-txip* c) 0)
  (scc-update-irq)
  nil)

(defun scc-power-on ()
  (setf (aref *scc-wr* 2) 0 (aref *scc-wr* 9) 0)
  (scc-reset-ch 0)
  (scc-reset-ch 1)
  (setq *scc-irq* 0)
  nil)

(defun scc-rx-push (c b)
  (declare (type u8 c b))
  (let ((cnt (aref *scc-rxc* c)))
    (declare (type u8 cnt))
    (when (< cnt 8)
      (let ((tail (logand (+ (aref *scc-rxh* c) cnt) 7)))
        (declare (type u8 tail))
        (setf (aref *scc-rxb* (+ (* c 8) tail)) b
              (aref *scc-rxc* c) (+ cnt 1)
              (aref *scc-rr* (+ (* c 16) 0)) (logior (aref *scc-rr* (+ (* c 16) 0)) #x01))
        (scc-update-irq))))
  nil)

(defun scc-data-read (c)
  (declare (type u8 c))
  (let ((cnt (aref *scc-rxc* c)))
    (declare (type u8 cnt))
    (if (= cnt 0)
        0
        (let* ((h (aref *scc-rxh* c))
               (b (aref *scc-rxb* (+ (* c 8) h))))
          (declare (type u8 h b))
          (setf (aref *scc-rxh* c) (logand (+ h 1) 7)
                (aref *scc-rxc* c) (- cnt 1))
          (when (= (- cnt 1) 0)
            (setf (aref *scc-rr* (+ (* c 16) 0)) (logand (aref *scc-rr* (+ (* c 16) 0)) #xFE)))
          (scc-update-irq)
          b))))

(defun scc-data-write (c v)
  (declare (type u8 c v))
  (setf (aref *scc-txip* c) 1)
  (if (/= (logand (aref *scc-wr* (+ (* c 16) 14)) #x10) 0) ; Local Loopback
      (scc-rx-push c v)
      (let ((cnt (aref *scc-txc* c)))
        (declare (type u8 cnt))
        (when (< cnt 8)
          (let ((tail (logand (+ (aref *scc-txh* c) cnt) 7)))
            (declare (type u8 tail))
            (setf (aref *scc-txb* (+ (* c 8) tail)) v
                  (aref *scc-txc* c) (+ cnt 1))))))
  (scc-update-irq)
  nil)

(defun scc-ctrl-read (c)
  (declare (type u8 c))
  (let ((reg (aref *scc-ptr* c)))
    (declare (type u8 reg))
    (setf (aref *scc-ptr* c) 0)
    (case reg
      (0 (aref *scc-rr* (+ (* c 16) 0)))
      (1 (aref *scc-rr* (+ (* c 16) 1)))
      (2 (aref *scc-wr* 2))
      (3 (if (= c 0) (aref *scc-rr* 3) 0))
      (8 (scc-data-read c))
      (12 (aref *scc-wr* (+ (* c 16) 12)))
      (13 (aref *scc-wr* (+ (* c 16) 13)))
      (15 (aref *scc-wr* (+ (* c 16) 15)))
      (t (aref *scc-rr* (+ (* c 16) reg))))))

(defun scc-ctrl-write (c v)
  (declare (type u8 c v))
  (let ((reg (aref *scc-ptr* c)))
    (declare (type u8 reg))
    (setf (aref *scc-ptr* c) 0)
    (cond
      ((= reg 0)
       (let ((ptr (logand v 7))
             (cmd (ldb (byte 3 3) v)))
         (declare (type u8 ptr cmd))
         (setf (aref *scc-wr* (+ (* c 16) 0)) v)
         (case cmd
           (1 (setq ptr (logior ptr 8)))           ; Point High
           (5 (setf (aref *scc-txip* c) 0))        ; Reset Tx Int Pending
           (6 (setf (aref *scc-rr* (+ (* c 16) 1)) (logand (aref *scc-rr* (+ (* c 16) 1)) #x8F)))
           (t nil))
         (setf (aref *scc-ptr* c) ptr)
         (scc-update-irq)))
      ((= reg 2) (setf (aref *scc-wr* 2) v))
      ((= reg 8) (scc-data-write c v))
      ((= reg 9)
       (setf (aref *scc-wr* 9) v)
       (case (ldb (byte 2 6) v)
         (1 (scc-reset-ch 1))
         (2 (scc-reset-ch 0))
         (3 (scc-power-on))
         (t (scc-update-irq))))
      (t
       (setf (aref *scc-wr* (+ (* c 16) reg)) v)
       (scc-update-irq))))
  nil)

;; Macintosh ESCC address decode (stride 2):
;; +0 ChB Ctrl, +2 ChA Ctrl, +4 ChB Data, +6 ChA Data ([QEMU] q800.c / [MAME] mac.cpp)
(defun scc-read8 (off)
  (declare (type u32 off))
  (let ((port (logand (ash off -1) 3)))
    (declare (type u8 port))
    (case port
      (0 (scc-ctrl-read 1))
      (1 (scc-ctrl-read 0))
      (2 (scc-data-read 1))
      (t (scc-data-read 0)))))

(defun scc-write8 (off v)
  (declare (type u32 off) (type u8 v))
  (let ((port (logand (ash off -1) 3)))
    (declare (type u8 port))
    (case port
      (0 (scc-ctrl-write 1 v))
      (1 (scc-ctrl-write 0 v))
      (2 (scc-data-write 1 v))
      (t (scc-data-write 0 v))))
  nil)
