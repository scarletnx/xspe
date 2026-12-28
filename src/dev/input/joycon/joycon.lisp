;;;; joycon.lisp - a Joy-Con on a console's rail: its UART's packets, the HID reports in them, its flash, buttons and stick.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A Joy-Con slid onto the console talks through the rail's contacts, a
;;;; UART, and not by radio. The facts, each with its source:
;;;;
;;;;   * the line ([JOYCONRE] README "Joy-Con Connector Pinout" and
;;;;     "Handshake procedure"): 1 000 000 baud, then 3 000 000 when the console asks
;;;;     (the notes measured 3 125 000; the command's own number is 3 000 000); the
;;;;     console's data line inverted (idle low), the Joy-Con's not; the
;;;;     Joy-Con sends only while the flow control pin is HIGH, the opposite
;;;;     of a plain RTS ([HEKATE] bdk/input/joycon.c sets the UART's
;;;;     INVERT_TXD and INVERT_RTS for it);
;;;;   * a packet ([SWITCHBREW] "Joy-Con", NwcpPacket): 19h, the direction
;;;;     (01h to the Joy-Con, 81h from it), 03h, the length of the rest
;;;;     (16 bits, little-endian); then the command's type, the command, the
;;;;     data's size (16 bits), a result, the data's CRC, the CRC of the
;;;;     six bytes before it; then the data;
;;;;   * the CRC: CRC-8, polynomial 8Dh, from 0 ([JOYCONRE] "Pesky
;;;;     checksums", [HEKATE] _jc_crc). The Joy-Con takes a packet whatever
;;;;     its CRC ([HEKATE] sends its HID reports with 0 and a Joy-Con
;;;;     answers; "result only checked on HORI");
;;;;   * the start: A1 A2 A3 A4, then the handshake packet (type A5h,
;;;;     command 02h, 01 7E), answered with 02 7D ([JOYCONRE], the table of
;;;;     "Handshake procedure"). Before it the Joy-Con answers nothing
;;;;     *(the model's reading: the notes only show this order)*;
;;;;   * the device commands (type 91h, answered with 94h; their names from
;;;;     [SWITCHBREW] "DeviceCommand"): Inquiry (01h) gives the kind (1
;;;;     left, 2 right), the address, the least byte first, and a 0;
;;;;     UpdateUartBaudRate (20h) is answered at the old rate;
;;;;     DisconnectHid (11h) has the result 0Fh when there was no
;;;;     connection; CreateHidConnection (10h); SetHidInterval (12h: 5, 10
;;;;     or 15 ms; another has the result 1) ([JOYCONRE]'s captures,
;;;;     [HEKATE] _jc_parse_wired_init and its comments). A console sends
;;;;     WriteChargerSettings (02h, four bytes: 14h) after the Inquiry and
;;;;     starts again when nothing answers (seen in the lle Switch's boot): the answer
;;;;     has the result 0 and no data, as the captured ones of 10h, 12h and
;;;;     20h, which write too, have *(unverified: no capture has 02h)*. What
;;;;     ReadChargerSettings (03h) and GetHidInterval (13h) answer is
;;;;     taken to be as the console wrote it *(unverified)*;
;;;;   * the HID reports (type 92h, both ways): the console sends a report
;;;;     every 15 ms and the Joy-Con answers each with one of its own of 49
;;;;     bytes ([JOYCONRE] "Joy-Con status data packet": 61 bytes on the
;;;;     line): to a command report (01h) the command's answer (21h), to any
;;;;     other the state (30h). With nothing from the console for 2 s the
;;;;     connection ends ([HEKATE]: "Actual connection timeout is 2000ms");
;;;;   * the reports' layout and the HID commands with their answers'
;;;;     acknowledge bytes: [JOYCONRE] bluetooth_hid_notes.md and
;;;;     bluetooth_hid_subcommands_notes.md, [SWITCHBREW] "HidCommand"; what
;;;;     the pairing command and the right Joy-Con's NFC controller answer:
;;;;     [MISSIONCTL] switch_hid_command_processor.cpp. A command that a
;;;;     Joy-Con does not know is acknowledged with 80h and a 3.
;;;;   * the flash's map (the calibration's and the colours' places and
;;;;     forms): [JOYCONRE] spi_flash_notes.md, [SWITCHBREW] "Joy-Con", "Firmware".
;;;;
;;;; The model's own values, not a console's: the address (98:B6:E9, the OUI
;;;; of src/dev/net/bt's, and a number); the calibration (each axis centred at
;;;; 2048 with 1536 each way, the sensor's offsets 0 and its scales the
;;;; notes' defaults, 4000h and 343Bh), the stick's parameters (round numbers near
;;;; the notes' samples), grey colours, no serial number, no battery but a
;;;; full one, the link key of a pairing (no radio uses it). The firmware's
;;;; version is 04.20h, the newest that [SWITCHBREW] "HID services" ("Ukyosakyo") lists,
;;;; so that a console asks for no update.
;;;;
;;;; Not modelled, or *unverified*:
;;;;   * the time to an answer, 1 ms (+JC-ANSWER-US+): [JOYCONRE] saw about
;;;;     4 ms for a state report, [HEKATE] waits 2 ms for a device command's;
;;;;   * a packet that comes before the last one's answer went: the answer
;;;;     goes at once, then the packet is read;
;;;;   * the sensor is at rest, flat on a table: 1 g on Z, the right
;;;;     Joy-Con's Z the other way up ([JOYCONRE]'s horizontal offsets,
;;;;     4081 and -4081), no turn;
;;;;   * the power byte's low half is 0, as in [JOYCONRE]'s capture on the
;;;;     rail; the motor's status is the capture's C0h for both sides;
;;;;   * the lights, the motor and the charge current are kept, no more;
;;;;   * the NFC and IR controller answers its version and that it is on
;;;;     standby, and does nothing else; the attachments and the sensor's own registers
;;;;     are not described;
;;;;   * a device command of which no source gives the answer gets none, and
;;;;     is said once. A HID command that a Joy-Con answers with data the
;;;;     model does not have is refused (a not-acknowledge, 00h) and said once.
;;;;
;;;; With --log 2 each device command and each new HID command is said.

(in-package :dev.input.joycon)

(defconstant +jc-left+ 1)                ; the kinds, as Inquiry says them
(defconstant +jc-right+ 2)
(defconstant +jc-answer-us+ 1000)        ; a packet's end to its answer's start
(defconstant +jc-timeout-us+ 2000000)    ; the console silent for so long: the HID connection is gone
(defconstant +jc-firmware+ #x0420)       ; major, minor
(defconstant +jc-mcu-firmware+ #x0920)   ; the NFC controller's ([SWITCHBREW] "HID services", "Tera", 20.1.0)
(defconstant +jc-stick-centre+ 2048)
(defconstant +jc-stick-range+ 1536)
(defconstant +jc-flash+ #x9000)          ; the flash up to the user's calibration; the firmware after it is not modelled
(defconstant +jc-in+ 512)                ; the longest packet taken

;; The report's three button bytes as one word: 7:0 the right side's, 15:8 the shared, 23:16 the left side's. The
;; controls at their places on the two Joy-Cons in a grip, in the frame of src/lib/hid.lisp. SL and SR have no
;; control of a host pad left
(defhid-pad rail-pad
  (y       :button :place (20 0)    :bit 0)
  (x       :button :place (30 -10)  :bit 1)
  (b       :button :place (30 10)   :bit 2)
  (a       :button :place (40 0)    :bit 3)
  (r       :button :place (30 -30)  :bit 6)
  (zr      :button :place (30 -40)  :bit 7)
  (minus   :button :place (-10 -5)  :bit 8 :role :select)
  (plus    :button :place (10 -5)   :bit 9 :role :start)
  (stick-r :button :place (15 20)   :bit 10 :role :press)
  (stick-l :button :place (-15 20)  :bit 11 :role :press)
  (home    :button :place (0 5)     :bit 12 :role :home)
  (capture :button :place (0 -15)   :bit 13 :role :misc)
  (down    :button :place (-30 10)  :bit 16)
  (up      :button :place (-30 -10) :bit 17)
  (right   :button :place (-20 0)   :bit 18)
  (left    :button :place (-40 0)   :bit 19)
  (l       :button :place (-30 -30) :bit 22)
  (zl      :button :place (-30 -40) :bit 23)
  (lx      :axis   :axis :x :place (-15 20) :form :s16)
  (ly      :axis   :axis :y :place (-15 20) :form :s16)
  (rx      :axis   :axis :x :place (15 20)  :form :s16)
  (ry      :axis   :axis :y :place (15 20)  :form :s16))
;; the buttons that each side has: its own byte, and of the shared one Minus, the left stick and Capture (left),
;; Plus, the right stick and Home (right)
(defconstant +jc-left-buttons+ #xFF2900)
(defconstant +jc-right-buttons+ #x0016FF)

(defstruct (joycon (:conc-name jc-))
  (kind 1 :type (unsigned-byte 8))
  (on 0 :type (unsigned-byte 8))         ; 1 on the rail
  ;; the receiver
  (n 0 :type (unsigned-byte 32))         ; the bytes of the packet in IN
  (in (make-array +jc-in+ :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (512)))
  ;; the answer that waits: 0 none, 1 the packet in OUT, 2 a state report, 3 a command's answer, made when it goes
  (pending 0 :type (unsigned-byte 8))
  (left 0 :type (unsigned-byte 64))      ; µs until it goes
  (out-n 0 :type (unsigned-byte 32))     ; the data's bytes in OUT, from 12
  (out (make-array 128 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (128)))
  (ack 0 :type (unsigned-byte 8))        ; a command's answer: its acknowledge byte, the command, its data
  (sub 0 :type (unsigned-byte 8))
  (rep-n 0 :type (unsigned-byte 32))
  (rep (make-array 40 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (40)))
  ;; the connection
  (awake 0 :type (unsigned-byte 8))      ; 1 after the handshake
  (hid 0 :type (unsigned-byte 8))        ; 1 while the HID connection stands
  (drop 0 :type (unsigned-byte 8))       ; 1: asleep once the answer went
  (baud 1000000 :type (unsigned-byte 32))
  (interval 15 :type (unsigned-byte 32))
  (idle 0 :type (unsigned-byte 64))      ; µs since the console's last HID packet
  (clock 0 :type (unsigned-byte 64))     ; µs on the rail
  ;; what the console set
  (lights 0 :type (unsigned-byte 8))
  (sensor 0 :type (unsigned-byte 8))
  (motor 0 :type (unsigned-byte 8))
  (charge 4 :type (unsigned-byte 8))
  (host 0 :type (unsigned-byte 64))      ; the console's address, in a pairing
  ;; the controls
  (buttons 0 :type (unsigned-byte 32))
  (x 2048 :type (unsigned-byte 32))
  (y 2048 :type (unsigned-byte 32))
  (flash (make-array +jc-flash+ :element-type '(unsigned-byte 8) :initial-element 255)
   :type (simple-array (unsigned-byte 8) (36864)))
  ;; the commands said: a bit each, the device's then the HID's
  (said (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (16)))
  (frames 0 :type (unsigned-byte 32)))   ; the packets taken

(defmacro jc-say (level jc &rest items)
  "SAY, after which Joy-Con it is"
  `(when (>= *fmt-verbose* ,level)
     (host-write-string (if (= (jc-kind ,jc) +jc-left+) "joy-con (L): " "joy-con (R): "))
     (say ,level ,@items)))

(defun jc-new-p (jc k)
  "true the first time command K (100h + a HID command, or a device command) is asked about"
  (declare (type joycon jc) (type u32 k))
  (let ((w (ash k -5)) (b (logand k 31)))
    (if (logbitp b (aref (jc-said jc) w))
        nil
        (progn (setf (aref (jc-said jc) w) (logior (aref (jc-said jc) w) (ash 1 b))) t))))

(defmacro jc-crc-step (crc b)
  "CRC, the CRC-8 of the bytes so far, taken over byte B"
  `(progn
     (setq ,crc (logxor ,crc ,b))
     (dotimes (bit 8)
       (setq ,crc (if (logbitp 7 ,crc) (logxor (logand (ash ,crc 1) #xFF) #x8D) (logand (ash ,crc 1) #xFF))))))

(defun jc-crc8 (jc from n)
  "the CRC-8 (8Dh, from 0) of N bytes of OUT"
  (declare (type joycon jc) (type u32 from n))
  (let ((crc 0))
    (declare (type u32 crc))
    (dotimes (i n) (jc-crc-step crc (aref (jc-out jc) (+ from i))))
    crc))

;;; ---- the flash -------------------------------------------------------------------------------------

(defun jc-flash-put (jc at v n)
  "N bytes of V, the least first, at AT"
  (declare (type joycon jc) (type u32 at n) (type u64 v))
  (dotimes (k n) (setf (aref (jc-flash jc) (+ at k)) (ldb (byte 8 (* 8 k)) v)))
  nil)

(defmacro jc-pair (a b)
  "two 12-bit values in three bytes"
  `(logior ,a (ash ,b 12)))

(defun jc-stick-model (jc at)
  "the stick's parameters: the noise and the usual stroke, the dead zone and the range's scale, the least strokes,
   the ranges a centre may have"
  (declare (type joycon jc) (type u32 at))
  (jc-flash-put jc at (jc-pair 16 1200) 3)
  (jc-flash-put jc (+ at 3) (jc-pair 160 3584) 3)
  (jc-flash-put jc (+ at 6) (jc-pair 750 750) 3)
  (jc-flash-put jc (+ at 9) (jc-pair 750 750) 3)
  (jc-flash-put jc (+ at 12) (jc-pair 2700 2700) 3)
  (jc-flash-put jc (+ at 15) (jc-pair 1200 1200) 3)
  nil)

(defun jc-setup (jc kind)
  "a new Joy-Con of KIND, off the rail: its flash erased but for the factory's configuration"
  (declare (type joycon jc) (type u32 kind))
  (setf (jc-kind jc) kind (jc-on jc) 0 (jc-buttons jc) 0 (jc-x jc) +jc-stick-centre+ (jc-y jc) +jc-stick-centre+
        (jc-frames jc) 0 (jc-charge jc) 4 (jc-host jc) 0 (jc-clock jc) 0)
  (dotimes (k 16) (setf (aref (jc-said jc) k) 0))
  (dotimes (k +jc-flash+) (setf (aref (jc-flash jc) k) #xFF))
  (jc-flash-put jc #x6012 kind 1)
  (jc-flash-put jc #x6013 #xA0 1)
  (jc-flash-put jc #x601B 1 1)            ; the colours are there
  ;; the sensor: the offsets, 1 g; the offsets, 78 rpm
  (jc-flash-put jc #x6020 0 6)
  (jc-flash-put jc #x6026 #x400040004000 6)
  (jc-flash-put jc #x602C 0 6)
  (jc-flash-put jc #x6032 #x343B343B343B 6)
  ;; the stick it has: the left's is the range above the centre, the centre, the range below; the right's the
  ;; centre, below, above
  (let ((c (jc-pair +jc-stick-centre+ +jc-stick-centre+)) (r (jc-pair +jc-stick-range+ +jc-stick-range+)))
    (declare (type u32 c r))
    (if (= kind +jc-left+)
        (progn (jc-flash-put jc #x603D r 3) (jc-flash-put jc #x6040 c 3) (jc-flash-put jc #x6043 r 3))
        (progn (jc-flash-put jc #x6046 c 3) (jc-flash-put jc #x6049 r 3) (jc-flash-put jc #x604C r 3))))
  (jc-flash-put jc #x6050 #x808080 3)     ; the body
  (jc-flash-put jc #x6053 #x202020 3)     ; the buttons
  ;; flat on a table: 1 g on Z
  (jc-flash-put jc #x6080 (if (= kind +jc-left+) #x100000000000 #xF00000000000) 6)
  (jc-stick-model jc #x6086)
  (jc-stick-model jc #x6098)
  (jc-sleep jc)
  nil)

;;; ---- on and off the rail -----------------------------------------------------------------------------

(defun jc-sleep (jc)
  "no connection: the handshake is awaited again"
  (declare (type joycon jc))
  (setf (jc-awake jc) 0 (jc-hid jc) 0 (jc-drop jc) 0 (jc-baud jc) 1000000 (jc-interval jc) 15 (jc-n jc) 0
        (jc-pending jc) 0 (jc-left jc) 0 (jc-idle jc) 0 (jc-sensor jc) 0 (jc-motor jc) 0 (jc-lights jc) 0)
  nil)

(defun jc-plug (jc l)
  "slid onto the rail whose line is L: the flow control's sense is its own"
  (declare (type joycon jc) (type serial-link l))
  (setf (jc-on jc) 1 (jc-clock jc) 0)
  (jc-sleep jc)
  (serial-dev-flush l)
  (setf (sl-rts-off l) 1)
  nil)

(defun jc-unplug (jc l)
  "off the rail: what it still had to send is lost"
  (declare (type joycon jc) (type serial-link l))
  (setf (jc-on jc) 0)
  (jc-sleep jc)
  (serial-dev-flush l)
  (setf (sl-rts-off l) 0)
  nil)

(defun jc-input (jc buttons x y)
  "the controls as they are now: BUTTONS as RAIL-PAD has them (the other side's are not taken), the stick as the
   host's, -32768..32767 with y down"
  (declare (type joycon jc) (type u32 buttons) (type s32 x y))
  (setf (jc-buttons jc) (logand buttons (if (= (jc-kind jc) +jc-left+) +jc-left-buttons+ +jc-right-buttons+))
        (jc-x jc) (wrap 32 (+ +jc-stick-centre+ (floor (* x +jc-stick-range+) 32768)))
        (jc-y jc) (wrap 32 (- +jc-stick-centre+ (floor (* y +jc-stick-range+) 32768))))
  nil)

;;; ---- the answers --------------------------------------------------------------------------------------

(defmacro jc-o (jc i) `(aref (jc-out ,jc) ,i))
(defmacro jc-data (jc i) "the packet's data" `(aref (jc-in ,jc) (+ 12 ,i)))
(defmacro jc-arg (jc i) "a HID command's arguments: after the report's id, number and motor data" `(jc-data ,jc (+ 11 ,i)))

(defun jc-send (jc l type cmd result n)
  "a packet of N bytes of data, in OUT from 12, to the console: its headers and CRCs"
  (declare (type joycon jc) (type serial-link l) (type u32 type cmd result n))
  (setf (jc-o jc 0) #x19 (jc-o jc 1) #x81 (jc-o jc 2) 3 (jc-o jc 3) (+ n 7) (jc-o jc 4) 0
        (jc-o jc 5) type (jc-o jc 6) cmd (jc-o jc 7) n (jc-o jc 8) 0 (jc-o jc 9) result
        (jc-o jc 10) (jc-crc8 jc 12 n))
  (setf (jc-o jc 11) (jc-crc8 jc 5 6))
  (dotimes (k (+ n 12)) (serial-dev-put l (jc-o jc k)))
  nil)

(defun jc-answer (jc what)
  "the answer WHAT (PENDING's values) goes in +JC-ANSWER-US+"
  (declare (type joycon jc) (type u32 what))
  (setf (jc-pending jc) what (jc-left jc) +jc-answer-us+)
  nil)

(defun jc-reply (jc cmd result)
  "a device command's answer, its OUT-N bytes of data in OUT"
  (declare (type joycon jc) (type u32 cmd result))
  (setf (jc-o jc 6) cmd (jc-o jc 9) result)
  (jc-answer jc 1)
  nil)

(defun jc-put (jc v n)
  "N bytes of V, the least first, to the device command's answer"
  (declare (type joycon jc) (type u64 v) (type u32 n))
  (dotimes (k n)
    (setf (jc-o jc (+ 12 (jc-out-n jc))) (ldb (byte 8 (* 8 k)) v) (jc-out-n jc) (+ (jc-out-n jc) 1)))
  nil)

(defun jc-address (jc)
  (declare (type joycon jc))
  (logior #x98B6E9000010 (jc-kind jc)))

(defun jc-stick-put (jc at)
  (declare (type joycon jc) (type u32 at))
  (let ((v (jc-pair (jc-x jc) (jc-y jc))))
    (declare (type u32 v))
    (dotimes (k 3) (setf (jc-o jc (+ at k)) (ldb (byte 8 (* 8 k)) v))))
  nil)

(defun jc-report (jc l)
  "the input report that is due: the controls as they are now, then the sensor's samples or a command's answer"
  (declare (type joycon jc) (type serial-link l))
  (dotimes (k 49) (setf (jc-o jc (+ 12 k)) 0))
  (let ((answer (= (jc-pending jc) 3)) (b (jc-buttons jc)))
    (declare (type u32 b))
    (setf (jc-o jc 12) (if answer #x21 #x30)
          (jc-o jc 13) (logand (floor (jc-clock jc) 5000) #xFF)
          (jc-o jc 14) #x80               ; a full battery, not charging
          (jc-o jc 15) (ldb (byte 8 0) b) (jc-o jc 16) (ldb (byte 8 8) b) (jc-o jc 17) (ldb (byte 8 16) b)
          (jc-o jc 24) #xC0)
    (jc-stick-put jc (if (= (jc-kind jc) +jc-left+) 18 21))
    (if answer
        (progn
          (setf (jc-o jc 25) (jc-ack jc) (jc-o jc 26) (jc-sub jc))
          (dotimes (k (min (jc-rep-n jc) 34)) (setf (jc-o jc (+ 27 k)) (aref (jc-rep jc) k))))
        (when (= (jc-sensor jc) 1)
          ;; three samples of the accelerometer's X, Y, Z and the gyroscope's: 1 g is 4096
          (dotimes (k 3) (setf (jc-o jc (+ 30 (* 12 k))) (if (= (jc-kind jc) +jc-left+) #x10 #xF0))))))
  (jc-send jc l #x92 0 0 49)
  nil)

(defun jc-go (jc l)
  "the answer that waits, sent"
  (declare (type joycon jc) (type serial-link l))
  (let ((p (jc-pending jc)))
    (cond ((= p 1)
           (if (= (jc-o jc 5) #xA5)
               (dotimes (k 12) (serial-dev-put l (jc-o jc k)))
               (jc-send jc l #x94 (jc-o jc 6) (jc-o jc 9) (jc-out-n jc))))
          ((>= p 2) (jc-report jc l)))
    (setf (jc-pending jc) 0 (jc-left jc) 0)
    (when (= (jc-drop jc) 1) (jc-sleep jc)))
  nil)

;;; ---- the device commands -------------------------------------------------------------------------------

(defcommands jc-device
  :width 8 :state (joycon jc) :answers u32 :unknown (0)
  :doc "the rail's device commands (type 91h): each answers 1, one not described 0")
(definsn jc-device inquiry "00000001" (:doc "01h: the kind, the address, a 0")
  (jc-put jc (jc-kind jc) 1) (jc-put jc (jc-address jc) 6) (jc-put jc 0 1)
  (jc-reply jc insn 0) 1)
(definsn jc-device write-charger "00000010" (:doc "02h: the charge current's two pins, as HID command 51h's; 14h, 200 mA, from a console")
  (setf (jc-charge jc) (logand (jc-data jc 0) #x14))
  (jc-reply jc insn 0) 1)
(definsn jc-device read-charger "00000011" (:doc "03h: what 02h wrote, in 02h's form")
  (jc-put jc (jc-charge jc) 4)
  (jc-reply jc insn 0) 1)
(definsn jc-device create-hid "00010000" (:doc "10h: the HID connection stands")
  (setf (jc-hid jc) 1 (jc-idle jc) 0)
  (jc-reply jc insn 0) 1)
(definsn jc-device disconnect-hid "00010001" (:doc "11h: the result 0Fh when there was none")
  (jc-reply jc insn (if (= (jc-hid jc) 1) 0 #x0F))
  (setf (jc-hid jc) 0) 1)
(definsn jc-device set-interval "00010010" (:doc "12h: 5, 10 or 15 ms")
  (let ((ms (jc-data jc 0)))
    (if (or (= ms 5) (= ms 10) (= ms 15))
        (progn (setf (jc-interval jc) ms) (jc-reply jc insn 0))
        (jc-reply jc insn 1)))
  1)
(definsn jc-device get-interval "00010011" (:doc "13h: what 12h wrote, in 12h's form")
  (jc-put jc (jc-interval jc) 4)
  (jc-reply jc insn 0) 1)
(definsn jc-device baud-rate "00100000" (:doc "20h: answered at the old rate, then the new one")
  (setf (jc-baud jc) (logior (jc-data jc 0) (ash (jc-data jc 1) 8) (ash (jc-data jc 2) 16) (ash (jc-data jc 3) 24)))
  (jc-reply jc insn 0) 1)
(define-commands jc-device :run jc-device-run)

;;; ---- the HID commands ------------------------------------------------------------------------------------

(defun jc-r8 (jc v)
  "a byte to the command's answer"
  (declare (type joycon jc) (type u32 v))
  (when (< (jc-rep-n jc) 34)
    (setf (aref (jc-rep jc) (jc-rep-n jc)) (logand v #xFF) (jc-rep-n jc) (+ (jc-rep-n jc) 1)))
  nil)

(defun jc-arg32 (jc i)
  (declare (type joycon jc) (type u32 i))
  (logior (jc-arg jc i) (ash (jc-arg jc (+ i 1)) 8) (ash (jc-arg jc (+ i 2)) 16) (ash (jc-arg jc (+ i 3)) 24)))

(defun jc-flash-erase (jc at)
  "the 4 KiB sector of AT erased -> 0, or 1 (write protected) when the model does not have it"
  (declare (type joycon jc) (type u32 at))
  (if (>= at +jc-flash+)
      1
      (progn (dotimes (k 4096) (setf (aref (jc-flash jc) (+ (logand at #xF000) k)) #xFF)) 0)))

(defun jc-pairing-save (jc)
  "the pairing written as the first record of 2000h: 95h, its size, a checksum, the console's address, the key, what
   the console can do. The checksum is what [HEKATE] _jc_validate_pairing_info checks: the sum of the 22h bytes, each
   way with 55h"
  (declare (type joycon jc))
  (jc-flash-erase jc #x2000)
  (jc-flash-put jc #x2000 #x2295 2)
  (dotimes (k 6) (setf (aref (jc-flash jc) (+ #x2004 k)) (ldb (byte 8 (- 40 (* 8 k))) (jc-host jc))))
  (dotimes (k 16) (setf (aref (jc-flash jc) (+ #x200A k)) (+ (* 16 (jc-kind jc)) k)))
  (dotimes (k 12) (setf (aref (jc-flash jc) (+ #x201A k)) 0))
  (setf (aref (jc-flash jc) #x2024) #x68)
  (let ((sum 0))
    (declare (type u32 sum))
    (dotimes (k #x22) (setq sum (+ sum (aref (jc-flash jc) (+ #x2004 k)))))
    (jc-flash-put jc #x2002 (logxor (logand sum #xFF) #x55) 2))
  nil)

(defun jc-crc8-7 (jc n)
  "the CRC-8 (polynomial 7, from 0) of the answer's first N bytes: the NFC controller's own"
  (declare (type joycon jc) (type u32 n))
  (let ((crc 0))
    (declare (type u32 crc))
    (dotimes (i n)
      (setq crc (logxor crc (aref (jc-rep jc) i)))
      (dotimes (bit 8)
        (setq crc (if (logbitp 7 crc) (logxor (logand (ash crc 1) #xFF) 7) (logand (ash crc 1) #xFF)))))
    crc))

(defcommands jc-command
  :width 8 :state (joycon jc) :answers u32 :unknown (0)
  :doc "the HID commands (report 01h): each sets the answer's data and gives its acknowledge byte; 0: not described")
(definsn jc-command state "00000000" (:doc "00h: nothing but the state") (jc-r8 jc 3) #x80)
(definsn jc-command pairing "00000001" (:doc "01h: in three steps, the addresses, the key, saved")
  (let ((step (jc-arg jc 0)))
    (jc-r8 jc step)
    (cond ((= step 1)
           (setf (jc-host jc) (logior (jc-arg32 jc 1) (ash (logior (jc-arg jc 5) (ash (jc-arg jc 6) 8)) 32)))
           (dotimes (k 6) (jc-r8 jc (ldb (byte 8 (* 8 k)) (jc-address jc))))
           ;; the class of the device, its name in 20 bytes, its services
           (jc-r8 jc #x00) (jc-r8 jc #x25) (jc-r8 jc #x08)
           (jc-r8 jc 74) (jc-r8 jc 111) (jc-r8 jc 121) (jc-r8 jc 45) (jc-r8 jc 67) (jc-r8 jc 111) (jc-r8 jc 110)
           (jc-r8 jc 32) (jc-r8 jc 40) (jc-r8 jc (if (= (jc-kind jc) +jc-left+) 76 82)) (jc-r8 jc 41)
           (dotimes (k 9) (jc-r8 jc 0))
           (jc-r8 jc #x68))
          ((= step 2) (dotimes (k 16) (jc-r8 jc (logxor #xAA (+ (* 16 (jc-kind jc)) k)))))
          ((= step 3) (jc-pairing-save jc))))
  #x81)
(definsn jc-command device-info "00000010" (:doc "02h: the firmware, the kind, the address, that the flash has the colours")
  (jc-r8 jc (ash +jc-firmware+ -8)) (jc-r8 jc +jc-firmware+) (jc-r8 jc (jc-kind jc)) (jc-r8 jc 2)
  (dotimes (k 6) (jc-r8 jc (ldb (byte 8 (- 40 (* 8 k))) (jc-address jc))))
  (jc-r8 jc 1) (jc-r8 jc 1) #x82)
(definsn jc-command data-format "00000011" (:doc "03h: the report to push; on the rail each is asked for, 30h")
  (let ((f (jc-arg jc 0)))
    (when (and (/= f #x30) (/= f #x3F))
      (jc-say 1 jc "the report " (hex f 2) "h is not described: 30h instead")))
  #x80)
(definsn jc-command triggers "00000100" (:doc "04h: how long L, R, ZL, ZR, SL, SR and Home were down: not measured, 0")
  (dotimes (k 14) (jc-r8 jc 0)) #x83)
(definsn jc-command page "00000101" (:doc "05h: 1 when a console is paired")
  (jc-r8 jc (if (= (aref (jc-flash jc) #x2000) #x95) 1 0)) #x80)
(definsn jc-command reset "00000110" (:doc "06h: it sleeps or starts again: the connection ends after the answer")
  (setf (jc-drop jc) 1) #x80)
(definsn jc-command clear-pairing "00000111" (:doc "07h") (jc-flash-erase jc #x2000) #x80)
(definsn jc-command shipment "00001000" (:doc "08h: the first byte of 5000h, 1 or erased")
  (setf (aref (jc-flash jc) #x5000) (if (= (jc-arg jc 0) 1) 1 #xFF))
  (jc-r8 jc 0) #x80)
(definsn jc-command flash-read "00010000" (:doc "10h: an address and a size, both back, then the bytes")
  (let ((at (jc-arg32 jc 0)) (n (min (jc-arg jc 4) #x1D)))
    (declare (type u32 at n))
    (dotimes (k 5) (jc-r8 jc (jc-arg jc k)))
    (dotimes (k n)
      (let ((a (wrap 32 (+ at k))))
        (declare (type u32 a))
        (jc-r8 jc (if (< a +jc-flash+) (aref (jc-flash jc) a) #xFF)))))
  #x90)
(definsn jc-command flash-write "00010001" (:doc "11h: 0 written, 1 protected; a write clears bits only")
  (let ((at (jc-arg32 jc 0)) (n (min (jc-arg jc 4) #x1D)))
    (declare (type u32 at n))
    (if (and (< at +jc-flash+) (<= (+ at n) +jc-flash+))
        (progn (dotimes (k n)
                 (setf (aref (jc-flash jc) (+ at k)) (logand (aref (jc-flash jc) (+ at k)) (jc-arg jc (+ 5 k)))))
               (jc-r8 jc 0))
        (jc-r8 jc 1)))
  #x80)
(definsn jc-command flash-erase "00010010" (:doc "12h: a sector of 4 KiB") (jc-r8 jc (jc-flash-erase jc (jc-arg32 jc 0))) #x80)
(definsn jc-command mcu-reset "00100000" (:doc "20h") #x80)
(definsn jc-command mcu-write "00100001" (:doc "21h: the right side's NFC controller says its version, on standby")
  (if (= (jc-kind jc) +jc-right+)
      (progn
        (jc-r8 jc 1) (jc-r8 jc 0) (jc-r8 jc #xFF) (jc-r8 jc 0)
        (jc-r8 jc (ash +jc-mcu-firmware+ -8)) (jc-r8 jc 0) (jc-r8 jc +jc-mcu-firmware+) (jc-r8 jc 1)
        (dotimes (k 25) (jc-r8 jc 0))
        (jc-r8 jc (jc-crc8-7 jc 33))
        #xA0)
      (progn (jc-r8 jc 3) #x80)))
(definsn jc-command mcu-resume "00100010" (:doc "22h") #x80)
(definsn jc-command mcu-poll "00100100" (:doc "24h") (jc-r8 jc 0) #x80)
(definsn jc-command mcu-poll-off "00100101" (:doc "25h") (jc-r8 jc 0) #x80)
(definsn jc-command set-lights "00110000" (:doc "30h: the player's lights") (setf (jc-lights jc) (jc-arg jc 0)) #x80)
(definsn jc-command get-lights "00110001" (:doc "31h") (jc-r8 jc (jc-lights jc)) #xB0)
(definsn jc-command home-light "00111000" (:doc "38h") #x80)
(definsn jc-command sensor "01000000" (:doc "40h: the sensor on or off") (setf (jc-sensor jc) (if (= (jc-arg jc 0) 0) 0 1)) #x80)
(definsn jc-command sensor-config "01000001" (:doc "41h: the ranges: only 8 g and 2000 degrees a second")
  (when (or (/= (jc-arg jc 0) 3) (/= (jc-arg jc 1) 0))
    (jc-say 1 jc "the sensor's ranges " (hex (jc-arg jc 0) 2) "h " (hex (jc-arg jc 1) 2) "h are not described: the default ones stay"))
  #x80)
(definsn jc-command sensor-write "01000010" (:doc "42h") #x80)
(definsn jc-command motor "01001000" (:doc "48h: vibration on or off") (setf (jc-motor jc) (if (= (jc-arg jc 0) 0) 0 1)) #x80)
(definsn jc-command voltage "01010000" (:doc "50h: a full battery, 1680 for 4.2 V") (jc-r8 jc #x90) (jc-r8 jc #x06) #xD0)
(definsn jc-command set-charge "01010001" (:doc "51h: the charge current's two pins") (setf (jc-charge jc) (logand (jc-arg jc 0) #x14)) #x80)
(definsn jc-command get-charge "01010010" (:doc "52h")
  (jc-r8 jc (logior (if (logbitp 2 (jc-charge jc)) 4 0) (if (logbitp 4 (jc-charge jc)) 8 0))) #xD1)
(define-commands jc-command :run jc-command-run)

(defun jc-data-command-p (c)
  "true for a HID command that a Joy-Con answers with data which the model does not have: the attachments' (29h,
   2Bh, 59h, 61h) and the sensor's registers (43h)"
  (declare (type u32 c))
  (or (= c #x29) (= c #x2B) (= c #x43) (= c #x59) (= c #x61)))

(defun jc-hid-command (jc)
  "the command report in IN: its answer made ready"
  (declare (type joycon jc))
  (let ((c (jc-data jc 10)) (ack 0))
    (declare (type u32 c ack))
    (setf (jc-rep-n jc) 0)
    (setq ack (jc-command-run jc c))
    (when (jc-new-p jc (+ #x100 c))
      (jc-say 2 jc "HID command " (hex c 2) "h, " (hex (jc-arg32 jc 0) 8) " " (hex (jc-arg jc 4) 2))
      (when (= ack 0)
        (if (jc-data-command-p c)
            (jc-say 1 jc "HID command " (hex c 2) "h is not described: refused")
            (jc-say 1 jc "HID command " (hex c 2) "h is not described: acknowledged as one that a Joy-Con does not know"))))
    (when (and (= ack 0) (not (jc-data-command-p c)))
      (jc-r8 jc 3)
      (setq ack #x80))
    (setf (jc-ack jc) ack (jc-sub jc) c))
  (jc-answer jc 3)
  nil)

;;; ---- the packets from the console ------------------------------------------------------------------------

(defun jc-packet (jc l)
  "the packet in IN, whole: its answer made ready. An answer that still waits goes first"
  (declare (type joycon jc) (type serial-link l))
  (when (/= (jc-pending jc) 0) (jc-go jc l))
  (setf (jc-frames jc) (+ (jc-frames jc) 1))
  (when (> (jc-idle jc) +jc-timeout-us+) (setf (jc-hid jc) 0))
  (let* ((in (jc-in jc)) (type (aref in 5)) (cmd (aref in 6)))
    (cond
      ((= type #xA5)
       ;; the handshake: any connection there was is gone
       (jc-say 2 jc "handshake")
       (jc-sleep jc)
       (setf (jc-awake jc) 1
             (jc-o jc 0) #x19 (jc-o jc 1) #x81 (jc-o jc 2) 3 (jc-o jc 3) 7 (jc-o jc 4) 0
             (jc-o jc 5) #xA5 (jc-o jc 6) 2 (jc-o jc 7) 2 (jc-o jc 8) #x7D (jc-o jc 9) 0 (jc-o jc 10) 0
             (jc-o jc 11) (jc-crc8 jc 5 6))
       (jc-answer jc 1))
      ((= (jc-awake jc) 0) nil)
      ((= type #x91)
       (jc-say 2 jc "device command " (hex cmd 2) "h, " (udec (aref in 7)) " bytes: "
            (hex (logior (jc-data jc 0) (ash (jc-data jc 1) 8) (ash (jc-data jc 2) 16) (ash (jc-data jc 3) 24)) 8))
       (setf (jc-out-n jc) 0 (jc-o jc 5) #x94)
       (when (and (= (jc-device-run jc cmd) 0) (jc-new-p jc cmd))
         (jc-say 1 jc "device command " (hex cmd 2) "h is not described: no answer")))
      ((= type #x92)
       (when (= (jc-hid jc) 1)
         (setf (jc-idle jc) 0)
         (if (= (jc-data jc 0) 1) (jc-hid-command jc) (jc-answer jc 2))))
      ((jc-new-p jc type)
       (jc-say 1 jc "a packet of type " (hex type 2) "h is not described: no answer"))))
  nil)

(defun jc-byte (jc l b)
  "byte B from the console: the wake bytes and whatever starts no packet are passed over"
  (declare (type joycon jc) (type serial-link l) (type u32 b))
  (let ((n (jc-n jc)) (in (jc-in jc)))
    (declare (type u32 n))
    (when (or (and (= n 0) (/= b #x19)) (and (= n 1) (/= b 1)) (and (= n 2) (/= b 3)))
      (setf (jc-n jc) (if (= b #x19) 1 0) (aref in 0) #x19)
      (return-from jc-byte nil))
    (setf (aref in n) b n (+ n 1) (jc-n jc) n)
    (when (>= n 5)
      (let ((len (+ 5 (logior (aref in 3) (ash (aref in 4) 8)))))
        (declare (type u32 len))
        (cond ((or (< len 12) (> len +jc-in+)) (setf (jc-n jc) 0))
              ((= n len)
               ;; a short packet has no old one's data behind it
               (loop while (< n 64) do (setf (aref in n) 0 n (+ n 1)))
               (setf (jc-n jc) 0)
               (jc-packet jc l))))))
  nil)

(defun jc-service (jc l)
  "the bytes the console sent, taken; the line is inverted"
  (declare (type joycon jc) (type serial-link l))
  (loop while (> (serial-dev-n l) 0) do
    (jc-byte jc l (logxor (serial-dev-take l) #xFF)))
  nil)

(defun jc-due-p (jc us)
  "true when an input report goes within US microseconds: JC-INPUT gives it the controls"
  (declare (type joycon jc) (type u64 us))
  (and (>= (jc-pending jc) 2) (<= (jc-left jc) us)))

(defun jc-tick (jc l us)
  "US microseconds pass: an answer that is due goes"
  (declare (type joycon jc) (type serial-link l) (type u64 us))
  (setf (jc-clock jc) (+ (jc-clock jc) us) (jc-idle jc) (+ (jc-idle jc) us))
  (when (/= (jc-pending jc) 0)
    (if (> (jc-left jc) us)
        (setf (jc-left jc) (- (jc-left jc) us))
        (jc-go jc l)))
  nil)
