;;;; adb.lisp - Macintosh Egret/CUDA MCU, classic ADB transceiver, PowerBook PMU, and RTC/PRAM.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [MAME] (cuda.cpp, egret.cpp, macadb.cpp, macrtc.cpp,
;;;; macpwrbk030.cpp) and [QEMU] (hw/misc/mac_via.c facts, no code copied).
;;;;
;;;; - Egret / CUDA (Quadra 610/650/800/840AV, LC/LC II/LC III, IIsi, Classic II):
;;;;   Connected to VIA1 Port B bits 5..3 (PB5=TIP, PB4=BYTEACK, PB3=TREQ active-low)
;;;;   and VIA1 Shift Register (SR). Handles ADB packets (type 0x00) and pseudo-
;;;;   commands (type 0x01): AUTOPOLL, GET/SET_TIME, GET/SET_PRAM, POWERDOWN,
;;;;   RESET_SYSTEM, GET_DFAC, SET_IPL, FILE_SERVER_FLAG, GET_DEVICE_LIST.
;;;; - Classic ADB (Mac SE/Classic/II/IIx/IIcx/IIci/SE30/Q700): VIA1 PB5:4 = ST1:ST0
;;;;   and SR; virtual ADB Keyboard (addr 2) & Mouse (addr 3).
;;;; - RTC / 256-byte PRAM: Mac epoch (seconds since 1904-01-01) plus classic 128K..II
;;;;   3-wire serial RTC protocol on VIA1 PB2 (/CE), PB1 (CLK), PB0 (DATA).
;;;; - Compact Mac keyboard (128K/512K/Plus): VIA1 SR inquiry ($10->$7B, $16->$0B).
;;;; - PowerBook PMU (PB100/140/170/180/540): VIA1 handshake stub.

(in-package :sys.mac)

;; Default deterministic Mac epoch time: 1994-01-01 00:00:00 UTC (seconds since 1904-01-01)
(defconstant +mac-epoch-default+ #xA98AC700)

(declaim (type u32 *rtc-seconds* *rtc-accum*)
         (type (simple-array u8 (256)) *pram*)
         (type (simple-array u8 (32)) *cuda-in* *cuda-out*)
         (type u8 *cuda-in-len* *cuda-out-len* *cuda-out-pos* *cuda-last-orb*
               *cuda-autopoll* *adb-state* *rtc-wp*
               *rtc-shift* *rtc-bits* *rtc-cmd* *rtc-active* *rtc-last-pb*))

(defparameter *rtc-seconds* +mac-epoch-default+)
(defparameter *rtc-accum* 0)
(defparameter *pram* (make-array 256 :element-type 'u8 :initial-element 0))
(defparameter *cuda-in* (make-array 32 :element-type 'u8 :initial-element 0))
(defparameter *cuda-out* (make-array 32 :element-type 'u8 :initial-element 0))
(defparameter *cuda-in-len* 0)
(defparameter *cuda-out-len* 0)
(defparameter *cuda-out-pos* 0)
(defparameter *cuda-last-orb* #x38)
(defparameter *cuda-autopoll* 0)
(defparameter *adb-state* 3)
(defparameter *rtc-wp* 1)
(defparameter *rtc-shift* 0)
(defparameter *rtc-bits* 0)
(defparameter *rtc-cmd* 0)
(defparameter *rtc-active* 0)
(defparameter *rtc-last-pb* #xFF)

(defun adb-power-on ()
  (setq *rtc-seconds* +mac-epoch-default+
        *rtc-accum* 0
        *cuda-in-len* 0 *cuda-out-len* 0 *cuda-out-pos* 0
        *cuda-last-orb* #x38 *cuda-autopoll* 0 *cuda-treq* 1
        *adb-state* 3 *rtc-wp* 1
        *rtc-shift* 0 *rtc-bits* 0 *rtc-cmd* 0 *rtc-active* 0 *rtc-last-pb* #xFF)
  (dotimes (i 256) (setf (aref *pram* i) 0))
  ;; Standard Mac PRAM validation signature ($A8 at $00) & video/clock defaults
  (setf (aref *pram* #x00) #xA8
        (aref *pram* #x01) #x00
        (aref *pram* #x08) #x00
        (aref *pram* #x09) #x00
        (aref *pram* #x10) #x4C ; PRAM valid marker ("L" / Mac OS 7)
        (aref *pram* #x11) #x6F)
  nil)

(defun cuda-reply-push (b)
  (declare (type u8 b))
  (when (< *cuda-out-len* 32)
    (setf (aref *cuda-out* *cuda-out-len*) b)
    (setq *cuda-out-len* (+ *cuda-out-len* 1)))
  nil)

(defun cuda-handle-adb ()
  "Process ADB command byte in *cuda-in*[1] for virtual Keyboard (2) and Mouse (3)."
  (let* ((cmd (if (> *cuda-in-len* 1) (aref *cuda-in* 1) 0))
         (addr (ldb (byte 4 4) cmd))
         (op (ldb (byte 2 2) cmd))
         (reg (logand cmd 3)))
    (declare (type u8 cmd addr op reg))
    (setq *cuda-out-len* 0 *cuda-out-pos* 0)
    (cuda-reply-push #x00) ; ADB response packet
    (cond
      ((and (= op 3) (= addr 2)) ; TALK Keyboard
       (cuda-reply-push #x00)
       (cuda-reply-push cmd)
       (case reg
         (0 (cuda-reply-push #xFF) (cuda-reply-push #xFF)) ; no keys pressed
         (2 (cuda-reply-push #xFF) (cuda-reply-push #xFF)) ; modifier state
         (3 (cuda-reply-push #x62) (cuda-reply-push #x01)) ; addr 2, handler 1 (Apple ADB kbd)
         (t nil)))
      ((and (= op 3) (= addr 3)) ; TALK Mouse
       (cuda-reply-push #x00)
       (cuda-reply-push cmd)
       (case reg
         (0 (cuda-reply-push #x80) (cuda-reply-push #x80)) ; button up, dx=0, dy=0
         (3 (cuda-reply-push #x63) (cuda-reply-push #x01)) ; addr 3, handler 1 (Apple ADB mouse)
         (t nil)))
      (t
       ;; Timeout / no device at address
       (cuda-reply-push #x01)
       (cuda-reply-push cmd))))
  nil)

(defun cuda-handle-pseudo ()
  "Process Egret/CUDA pseudo-command packet in *cuda-in*[1..] ([MAME] cuda.cpp)."
  (let ((cmd (if (> *cuda-in-len* 1) (aref *cuda-in* 1) 0)))
    (declare (type u8 cmd))
    (setq *cuda-out-len* 0 *cuda-out-pos* 0)
    (cuda-reply-push #x01) ; pseudo-command reply
    (cuda-reply-push #x00) ; status OK
    (cuda-reply-push cmd)
    (case cmd
      (#x01 ; AUTOPOLL
       (setq *cuda-autopoll* (if (> *cuda-in-len* 2) (aref *cuda-in* 2) 0)))
      (#x03 ; GET_TIME (4-byte big-endian seconds since 1904-01-01)
       (cuda-reply-push (ldb (byte 8 24) *rtc-seconds*))
       (cuda-reply-push (ldb (byte 8 16) *rtc-seconds*))
       (cuda-reply-push (ldb (byte 8 8)  *rtc-seconds*))
       (cuda-reply-push (ldb (byte 8 0)  *rtc-seconds*)))
      (#x07 ; GET_PRAM (addr hi, addr lo -> 1 byte)
       (let ((addr (if (> *cuda-in-len* 3) (aref *cuda-in* 3) 0)))
         (declare (type u8 addr))
         (cuda-reply-push (aref *pram* addr))))
      (#x09 ; SET_TIME
       (when (>= *cuda-in-len* 6)
         (setq *rtc-seconds*
               (logior (ash (aref *cuda-in* 2) 24)
                       (ash (aref *cuda-in* 3) 16)
                       (ash (aref *cuda-in* 4) 8)
                       (aref *cuda-in* 5)))))
      (#x0A ; POWERDOWN
       (setq *q8-stop* 1))
      (#x0C ; SET_PRAM (addr hi, addr lo, val)
       (when (>= *cuda-in-len* 5)
         (setf (aref *pram* (aref *cuda-in* 3)) (aref *cuda-in* 4))))
      (#x11 ; RESET_SYSTEM
       (setf (m68k-resets *cpu*) (wrap 32 (+ (m68k-resets *cpu*) 1))))
      (#x13 ; GET_DFAC
       (cuda-reply-push #x00))
      (#x22 ; GET_DEVICE_LIST
       (cuda-reply-push #x00)
       (cuda-reply-push #x0C)) ; bits 2 & 3 = keyboard + mouse
      (t nil)))
  nil)

(defun cuda-process-packet ()
  (when (> *cuda-in-len* 0)
    (let ((ptype (aref *cuda-in* 0)))
      (declare (type u8 ptype))
      (cond
        ((= ptype #x00) (cuda-handle-adb))
        ((= ptype #x01) (cuda-handle-pseudo))
        (t
         (setq *cuda-out-len* 0 *cuda-out-pos* 0)
         (cuda-reply-push #x02) ; error packet
         (cuda-reply-push #x01)
         (cuda-reply-push ptype))))
    (setq *cuda-in-len* 0
          *cuda-treq* (if (> *cuda-out-len* 0) 0 1))
    ;; Reflect TREQ on VIA1 ORB bit 3 (0 = active)
    (let ((orb (via-reg 0 +via-orb+)))
      (declare (type u8 orb))
      (set-via-reg 0 +via-orb+ (if (= *cuda-treq* 0) (logand orb #xF7) (logior orb #x08)))))
  nil)

(defun adb-via1-orb-write (val)
  "Handle VIA1 Port B writes for Egret/CUDA (PB5=TIP, PB4=BYTEACK) and classic RTC (PB2:0)."
  (declare (type u8 val))
  (with-machine-model (mac)
    (feature-case
      ((:cuda :egret)
       (let ((tip (logand (ash val -5) 1))
             (ack (logand (ash val -4) 1))
             (old-tip (logand (ash *cuda-last-orb* -5) 1))
             (old-ack (logand (ash *cuda-last-orb* -4) 1))
             (shift-out (/= (logand (via-reg 0 +via-acr+) #x10) 0)))
         (declare (type u8 tip ack old-tip old-ack))
         (setq *cuda-last-orb* val)
         (cond
           ;; TIP asserted (0): active transaction
           ((= tip 0)
            (when (or (/= old-tip 0) (/= ack old-ack))
              (if shift-out
                  ;; Host sending a byte to CUDA/Egret via VIA1 SR
                  (progn
                    (when (and (= old-tip 0) (< *cuda-in-len* 32))
                      (setf (aref *cuda-in* *cuda-in-len*) (via-reg 0 +via-sr+))
                      (setq *cuda-in-len* (+ *cuda-in-len* 1)))
                    (via-raise-ifr 0 +via-irq-sr+))
                  ;; Host receiving a reply byte from CUDA/Egret via VIA1 SR
                  (if (< *cuda-out-pos* *cuda-out-len*)
                      (progn
                        (set-via-reg 0 +via-sr+ (aref *cuda-out* *cuda-out-pos*))
                        (setq *cuda-out-pos* (+ *cuda-out-pos* 1))
                        (when (>= *cuda-out-pos* *cuda-out-len*)
                          (setq *cuda-treq* 1))
                        (via-raise-ifr 0 +via-irq-sr+))
                      (setq *cuda-treq* 1)))))
           ;; TIP released (1 -> end of host packet)
           ((and (= tip 1) (= old-tip 0))
            (when (> *cuda-in-len* 0)
              (cuda-process-packet))
            (when (= *cuda-out-pos* *cuda-out-len*)
              (setq *cuda-out-len* 0 *cuda-out-pos* 0 *cuda-treq* 1))))))
      (t
       ;; Classic 3-wire RTC (PB2=/CE, PB1=CLK, PB0=DATA) on 128K..II/Q700
       (let ((ce (logand (ash val -2) 1))
             (clk (logand (ash val -1) 1))
             (old-clk (logand (ash *rtc-last-pb* -1) 1))
             (dat (logand val 1)))
         (declare (type u8 ce clk old-clk dat))
         (setq *rtc-last-pb* val)
         (if (= ce 1)
             (setq *rtc-active* 0 *rtc-bits* 0 *rtc-shift* 0)
             (when (and (= clk 1) (= old-clk 0))
               (setq *rtc-shift* (wrap 8 (logior (ash *rtc-shift* 1) dat))
                     *rtc-bits* (+ *rtc-bits* 1))
               (when (= *rtc-bits* 8)
                 (if (= *rtc-active* 0)
                     (progn
                       (setq *rtc-cmd* *rtc-shift* *rtc-active* 1 *rtc-bits* 0)
                       ;; Read seconds bytes $81/$85/$89/$8D
                       (when (/= (logand *rtc-cmd* #x80) 0)
                         (let ((reg (logand (ash *rtc-cmd* -2) 3)))
                           (declare (type u8 reg))
                           (setq *rtc-shift* (ldb (byte 8 (* reg 8)) *rtc-seconds*)))))
                     (progn
                       (when (= (logand *rtc-cmd* #x80) 0)
                         (let ((reg (logand (ash *rtc-cmd* -2) 3)))
                           (declare (type u8 reg))
                           (when (= (logand *rtc-cmd* #x73) #x01)
                             (let ((sh (* reg 8)))
                               (declare (type u8 sh))
                               (setq *rtc-seconds*
                                     (logior (logand *rtc-seconds* (lognot (ash #xFF sh)))
                                             (ash *rtc-shift* sh)))))))
                       (setq *rtc-active* 0 *rtc-bits* 0))))))))))
  nil)

(defun adb-via1-sr-write (val)
  "Handle Compact Mac keyboard inquiry/model commands written to VIA1 SR."
  (declare (type u8 val))
  (with-machine-model (mac)
    (feature-case
      (:kybd-via
       (cond
         ((= val #x10) (set-via-reg 0 +via-sr+ #x7B) (via-raise-ifr 0 +via-irq-sr+)) ; inquiry -> null
         ((= val #x14) (set-via-reg 0 +via-sr+ #x7B) (via-raise-ifr 0 +via-irq-sr+)) ; instant -> null
         ((= val #x16) (set-via-reg 0 +via-sr+ #x0B) (via-raise-ifr 0 +via-irq-sr+)) ; model -> Plus kbd
         ((= val #x36) (set-via-reg 0 +via-sr+ #x7D) (via-raise-ifr 0 +via-irq-sr+)) ; test -> ACK
         (t nil)))
      (t nil)))
  nil)

(defun rtc-tick (cpu-cycles)
  "Advance the 1 Hz Macintosh RTC clock and raise VIA1 CA2 when 1 second elapses."
  (declare (type u32 cpu-cycles))
  (let ((hz (with-machine-model (mac) (model-value :clock-hz)))
        (acc (+ *rtc-accum* cpu-cycles)))
    (declare (type u32 hz acc))
    (if (>= acc hz)
        (progn
          (setq *rtc-accum* (- acc hz)
                *rtc-seconds* (wrap 32 (+ *rtc-seconds* 1)))
          ;; VIA1 CA2 = 1 Hz interrupt (only triggers CPU IPL 1 if guest enables VIA1 IER bit 0)
          (via-raise-ifr 0 +via-irq-ca2+))
        (setq *rtc-accum* acc)))
  nil)
