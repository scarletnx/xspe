;;;; joycon.lisp - tests of a Joy-Con on the rail (src/dev/input/joycon) behind Tegra's UART (src/dev/soc/tegra/uart.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; No CPU: the UART programmed as a console programs a rail's (8N1, RTS/CTS
;;;; flow control, TXD and RTS inverted), a Joy-Con on its line. The packets
;;;; sent, and the answers wanted, are those that [JOYCONRE] captured between a
;;;; console and a Joy-Con ("Handshake procedure", "Joy-Con status data
;;;; packet"), their CRCs with them; what is the model's own (the address, the
;;;; calibration) is worked out by hand from the layouts that the notes and
;;;; [SWITCHBREW] give.

(in-package :dev.soc.tegra)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defparameter *u* nil)
(defparameter *jc* nil)

(defun uw (off v) (tuart-write *u* off v #xFFFFFFFF))
(defun ur (off) (tuart-read *u* off))
(defun link () (tuart-link *u*))

(defun move ()
  (dev.input.joycon:jc-service *jc* (link))
  (tuart-pump *u*))

(defun setup (kind)
  (setq *u* (make-tegra-uart) *jc* (dev.input.joycon:make-joycon))
  (tuart-reset *u*)
  (dev.input.joycon:jc-setup *jc* kind)
  (dev.input.joycon:jc-plug *jc* (link))
  (uw #x0C #x80) (uw #x00 1) (uw #x04 0) (uw #x0C 3) (uw #x10 #x60) (uw #x08 #x4F) (uw #x20 #x0A)
  (move))

(defun answer ()
  (let ((r '()))
    (loop while (logbitp 0 (ur #x14)) do
      (push (ur 0) r)
      (move))
    (nreverse r)))

(defun send (&rest bytes)
  "BYTES sent through THR; 1 ms -> the bytes that come back"
  (dolist (b bytes) (uw 0 b))
  (move)
  (dev.input.joycon:jc-tick *jc* (link) 1000)
  (move)
  (answer))

(defun crc (bytes)
  (let ((c 0))
    (dolist (b bytes c)
      (setq c (logxor c b))
      (dotimes (k 8) (setq c (if (logbitp 7 c) (logxor (logand (ash c 1) #xFF) #x8D) (logand (ash c 1) #xFF)))))))

(defun packet (type cmd &rest data)
  "a packet to the Joy-Con, its CRCs right"
  (let* ((n (length data)) (h (list type cmd n 0 0 (crc data))))
    (append (list #x19 1 3 (+ n 7) 0) h (list (crc h)) data)))

(defun good-p (r)
  "true when the answer R's length and both CRCs are right"
  (and (= (length r) (+ 5 (nth 3 r)))
       (= (nth 11 r) (crc (subseq r 5 11)))
       (= (nth 10 r) (crc (subseq r 12)))))

(defun hid (c &rest args)
  "HID command C -> its answer's report, from a packet of 61 bytes whose CRCs are right"
  (let ((r (apply #'send (apply #'packet #x92 0 1 0 0 1 #x40 #x40 0 1 #x40 #x40 c
                                (append args (make-list (- 38 (length args)) :initial-element 0))))))
    (unless (and (= (length r) 61) (good-p r)) (error "FAIL HID command ~2,'0Xh: not a packet of 61 bytes with its CRCs right: ~S" c r))
    (subseq r 12)))

(defun reply (c n &rest args)
  "the acknowledge byte, the command, N bytes of data"
  (subseq (apply #'hid c args) 13 (+ 15 n)))

(defun flash (at n)
  (nthcdr 7 (reply #x10 (+ 5 n) (logand at #xFF) (ash at -8) 0 0 n)))

(defun state () (subseq (send #x19 1 3 8 0 #x92 0 1 0 0 #x69 #x2D #x1F) 12))

(defun handshake ()
  (send #xA1 #xA2 #xA3 #xA4 #x19 1 3 7 0 #xA5 2 1 #x7E 0 0 0))

(defun connect ()
  (handshake)
  (send #x19 1 3 7 0 #x91 #x10 0 0 0 0 #x3D))

(defun test-crc ()
  (check "the capture's state report: its data's CRC E9h, its header's 2Eh"
         (list (crc '(#x30 #x7F #x40 0 0 0 #x65 #xF7 #x81 0 0 0 #xC0 #x23 1 #xE2 #xFF #x3E #x10 #x0A 0 #xD6 #xFF #xD0 #xFF
                      #x23 1 #xE1 #xFF #x37 #x10 #x0A 0 #xD6 #xFF #xCF #xFF #x29 1 #xDD #xFF #x34 #x10 #x0A 0 #xD7 #xFF #xCE #xFF))
               (crc '(#x92 0 #x31 0 0 #xE9)))
         '(#xE9 #x2E)))

(defun test-handshake ()
  (setup dev.input.joycon:+jc-left+)
  (check "before the handshake nothing is answered" (send #x19 1 3 7 0 #x91 1 0 0 0 0 #x24) '())
  (check "the handshake" (handshake) '(#x19 #x81 3 7 0 #xA5 2 2 #x7D 0 0 #x64))
  (let ((r (send #x19 1 3 7 0 #x91 1 0 0 0 0 #x24)))
    (check "Inquiry: the left one, its address, the least byte first" (list (good-p r) (subseq r 0 10) (nthcdr 12 r))
           '(t (#x19 #x81 3 #x0F 0 #x94 1 8 0 0) (1 #x11 0 0 #xE9 #xB6 #x98 0))))
  (check "WriteChargerSettings 14h: the result 0, no data" (subseq (apply #'send (packet #x91 2 #x14 0 0 0)) 5 10) '(#x94 2 0 0 0))
  (check "ReadChargerSettings: 14h back" (nthcdr 12 (apply #'send (packet #x91 3))) '(#x14 0 0 0))
  (check "UpdateUartBaudRate" (send #x19 1 3 #x0F 0 #x91 #x20 8 0 0 #xBD #xB1 #xC0 #xC6 #x2D 0 0 0 0 0)
         '(#x19 #x81 3 7 0 #x94 #x20 0 0 0 0 #xA8))
  (check "3 000 000 baud" (dev.input.joycon:jc-baud *jc*) 3000000)
  (check "DisconnectHid with no connection: 0Fh" (send #x19 1 3 7 0 #x91 #x11 0 0 0 0 #x0E)
         '(#x19 #x81 3 7 0 #x94 #x11 0 0 #x0F 0 #x33))
  (check "a report with no connection: no answer" (send #x19 1 3 8 0 #x92 0 1 0 0 #x69 #x2D #x1F) '())
  (check "CreateHidConnection" (send #x19 1 3 7 0 #x91 #x10 0 0 0 0 #x3D) '(#x19 #x81 3 7 0 #x94 #x10 0 0 0 0 #xD6))
  (check "SetHidInterval, 15 ms" (send #x19 1 3 #x0B 0 #x91 #x12 4 0 0 #x12 #xA6 #x0F 0 0 0)
         '(#x19 #x81 3 7 0 #x94 #x12 0 0 0 0 #xB0))
  (check "GetHidInterval" (nthcdr 12 (apply #'send (packet #x91 #x13))) '(15 0 0 0))
  (check "SetHidInterval, 7 ms: the result 1" (nth 9 (apply #'send (packet #x91 #x12 7 0 0 0))) 1)
  (check "a device command that no source describes: no answer" (apply #'send (packet #x91 #x3F)) '())
  (setup dev.input.joycon:+jc-right+)
  (handshake)
  (check "Inquiry: the right one" (nthcdr 12 (send #x19 1 3 7 0 #x91 1 0 0 0 0 #x24)) '(2 #x12 0 0 #xE9 #xB6 #x98 0)))

(defun test-line ()
  (setup dev.input.joycon:+jc-left+)
  (uw #x20 8)
  (check "a line that the console does not invert: nothing is understood" (handshake) '())
  (uw #x20 2)
  (check "RTS not inverted: the answer waits in the Joy-Con" (list (handshake) (sl-up-n (link))) '(() 12))
  (uw #x20 #x0A)
  (check "and comes once it is" (length (answer)) 12))

(defun test-report ()
  (setup dev.input.joycon:+jc-left+)
  (connect)
  (check "the state, nothing pressed: 30h, a full battery, the stick at 2048 2048" (butlast (nthcdr 2 (state)) 34)
         '(#x80 0 0 0 0 8 #x80 0 0 0 #xC0 0 0))
  ;; ZL and L (23, 22), Up (17), Minus (8), and A (3), which the left one does not have; the stick full right and up
  (dev.input.joycon:jc-input *jc* #xC20108 32767 -32768)
  (check "Minus, Up, L, ZL, the stick full right and up (3583, 3584): the right side's A is not there"
         (subseq (state) 3 12) '(0 1 #xC2 #xFF #x0D #xE0 0 0 0))
  (check "SensorSleep 1: the sensor on" (reply #x40 0 1) '(#x80 #x40))
  (check "the first sample: 1 g on Z, no turn" (subseq (state) 13 25) '(0 0 0 0 0 #x10 0 0 0 0 0 0))
  (setup dev.input.joycon:+jc-right+)
  (connect)
  (dev.input.joycon:jc-input *jc* #xC20288 0 32767)
  (check "the right one: A, ZR, Plus, its stick full down (513), the left's bytes 0" (subseq (state) 3 12) '(#x88 2 0 0 0 0 0 #x18 #x20)))

(defun test-commands ()
  (setup dev.input.joycon:+jc-right+)
  (connect)
  (check "GetDeviceInfo: 04.20h, the right one, its address, the flash's colours" (reply 2 12)
         '(#x82 2 4 #x20 2 2 #x98 #xB6 #xE9 0 0 #x12 1 1))
  (check "SetDataFormat 30h, SetIndicatorLed 1, Shipment 0, MotorEnable 1"
         (list (reply 3 0 #x30) (reply #x30 0 1) (reply 8 0 0) (reply #x48 0 1))
         '((#x80 3) (#x80 #x30) (#x80 8) (#x80 #x48)))
  (check "GetIndicatorLed" (reply #x31 1) '(#xB0 #x31 1))
  (check "SerialFlashRead: the address and the size back, the colours" (reply #x10 11 #x50 #x60 0 0 6)
         '(#x90 #x10 #x50 #x60 0 0 6 #x80 #x80 #x80 #x20 #x20 #x20))
  (check "the right stick's calibration: the centre, below, above; no left one" (flash #x603D 18)
         '(#xFF #xFF #xFF #xFF #xFF #xFF #xFF #xFF #xFF 0 8 #x80 0 6 #x60 0 6 #x60))
  (check "the user's calibration: none" (flash #x8010 2) '(#xFF #xFF))
  (check "past the flash that is modelled: erased" (flash #xF000 2) '(#xFF #xFF))
  (check "SerialFlashWrite: 0, and read back" (list (reply #x11 1 #x10 #x80 0 0 2 #xB2 #xA1) (flash #x8010 3))
         '((#x80 #x11 0) (#xB2 #xA1 #xFF)))
  (check "SerialFlashSectorErase" (list (reply #x12 1 0 #x80 0 0) (flash #x8010 2)) '((#x80 #x12 0) (#xFF #xFF)))
  (check "a pairing's first step: the address, the least byte first, a gamepad's class"
         (reply 1 10 1 1 2 3 4 5 6) '(#x81 1 1 #x12 0 0 #xE9 #xB6 #x98 0 #x25 8))
  (check "its second, 16 bytes, each way with AAh" (reply 1 3 2) '(#x81 1 2 #x8A #x8B))
  (check "no console is paired yet" (reply 5 1) '(#x80 5 0))
  (check "its third: saved" (reply 1 1 3) '(#x81 1 3))
  (check "a console is paired: 95h, 22h, its address, the most significant byte first"
         (list (reply 5 1) (flash #x2000 2) (flash #x2004 6)) '((#x80 5 1) (#x95 #x22) (6 5 4 3 2 1)))
  (check "the record's checksum: the sum of 22h bytes and it make 55h"
         (logxor (logand (+ (reduce #'+ (flash #x2004 17)) (reduce #'+ (flash #x2015 17))) #xFF) (nth 0 (flash #x2002 1))) #x55)
  (check "a command that a Joy-Con does not know: 80h, 3" (reply #x3F 1) '(#x80 #x3F 3))
  (check "one whose answer is not described: refused" (reply #x43 1) '(0 #x43 0)))

(defun test-detach ()
  (setup dev.input.joycon:+jc-left+)
  (connect)
  (dev.input.joycon:jc-tick *jc* (link) 1999000)
  (check "2 s of silence, less 1 ms: still connected" (length (state)) 49)
  (dev.input.joycon:jc-tick *jc* (link) 2000001)
  (check "more: the HID connection is gone" (send #x19 1 3 8 0 #x92 0 1 0 0 #x69 #x2D #x1F) '())
  (connect)
  (dolist (b '(#x19 1 3 8 0 #x92 0 1 0 0 #x69 #x2D #x1F)) (uw 0 b))
  (move)
  (check "a report is due" (list (dev.input.joycon:jc-due-p *jc* 999) (dev.input.joycon:jc-due-p *jc* 1000)) '(nil t))
  (dev.input.joycon:jc-unplug *jc* (link))
  (dev.input.joycon:jc-tick *jc* (link) 1000)
  (move)
  (check "taken off the rail before it went: nothing comes" (answer) '())
  (dev.input.joycon:jc-plug *jc* (link))
  (check "on again: the handshake first" (list (send #x19 1 3 7 0 #x91 1 0 0 0 0 #x24) (length (handshake))) '(() 12)))

(defun joycon-main ()
  (test-crc) (test-handshake) (test-line) (test-report) (test-commands) (test-detach)
  nil)

(joycon-main)
