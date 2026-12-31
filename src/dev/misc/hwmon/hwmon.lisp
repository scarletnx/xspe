;;;; hwmon.lisp - National's LM78 and Winbond's W83781D and W83782D: voltages, fans and temperatures as registers.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [86BOX] src/device/hwm_lm78.c, hwm_lm75.c (commit 3434f88, by RichardG) for the registers, what a reset gives
;;;; and which of them read only. An index port (base + 5) and a data port (base + 6), and the same registers on the
;;;; board's SMBus. 20h-26h voltages in 16 mV, 27h the temperature, 28h-2Ah the fans' counts, 2Bh-3Dh limits; 60h-7Dh
;;;; are 20h-3Dh again, the index going on by itself. Winbond's add banks (4Eh) for registers 50h-57h: 1 and 2 two
;;;; temperature sensors as LM75s, 4 and 5 the W83782D's.
;;;;
;;;; What is measured is the machine's to say (HWMON-VOLTS in mV at the pins, -TEMPS, -FANS in turns a minute); it
;;;; does not change by itself, and no limit raises an interrupt.

(in-package :dev.misc.hwmon)

(defconstant +lm78+ 0)
(defconstant +w83781d+ 1)
(defconstant +w83782d+ 2)

(defstruct (hwmon (:include dev))
  (kind 0 :type u32)
  (addr #x2D :type u32)                 ; the address on the SMBus
  (index 0 :type u32)
  (volts (make-array 9 :element-type 'u32 :initial-element 0) :type (simple-array u32 (9)))
  (temps (make-array 3 :element-type 'u32 :initial-element 30) :type (simple-array u32 (3)))
  (fans (make-array 3 :element-type 'u32 :initial-element 3000) :type (simple-array u32 (3)))
  (regs (make-array 256 :element-type 'u8 :initial-element 0) :type (simple-array u8 (256)))
  ;; the banks' registers 50h-57h, 16 a bank: 1 and 2 (sensors), 4 and 5
  (banks (make-array 128 :element-type 'u8 :initial-element 0) :type (simple-array u8 (128))))

(defun winbond-p (h) (declare (type hwmon h)) (/= (hwmon-kind h) +lm78+))

(defun hwmon-reset (h)
  (declare (type hwmon h))
  (dotimes (k 256) (setf (aref (hwmon-regs h) k) 0))
  (dotimes (k 128) (setf (aref (hwmon-banks h) k) 0))
  (macrolet ((r (&rest l) `(setf ,@(loop for (a v) in l append `((aref (hwmon-regs h) ,a) ,v)))))
    (r (#x40 #x08) (#x46 #x40) (#x47 #x50) (#x48 (wrap 8 (hwmon-addr h))))
    (if (winbond-p h)
        (progn
          (r (#x49 #x02) (#x4A #x01) (#x4B #x44) (#x4C #x01) (#x4D #x15) (#x4E #x80) (#x57 #x80)
             (#x58 (if (= (hwmon-kind h) +w83781d+) #x10 #x30)))
          ;; the sensors' limits: 75 and 80 degrees
          (loop for b of-type u32 from 1 to 2 do
            (setf (aref (hwmon-banks h) (+ (* b 16) 3)) #x4B (aref (hwmon-banks h) (+ (* b 16) 5)) #x50)))
        (r (#x49 #x40))))
  nil)

(defun hwmon-attach (h kind vcore)
  "a monitor of KIND on a board whose processor takes VCORE mV, the supplies behind the datasheets' dividers"
  (declare (type hwmon h) (type u32 kind vcore))
  (setf (hwmon-kind h) kind)
  (macrolet ((v (&rest l) `(setf ,@(loop for x in l for k from 0 append `((aref (hwmon-volts h) ,k) ,x)))))
    ;; +12 V through 28K/10K; -12 V and -5 V as the W83781D's formula has them; the W83782D's standby and battery
    (v vcore 0 3300 2963 3158 3451 3322 2976 3000))
  (hwmon-reset h)
  nil)

(defun volt-byte (h k) (declare (type hwmon h) (type u32 k)) (logand (ash (aref (hwmon-volts h) k) -4) #xFF))

(defun fan-byte (h k)
  "the count of a turn: 1350000 / (turns a minute x the divisor of 47h's and 4Bh's fields); the LM78's third fan has 2
   and no field *(unverified)*"
  (declare (type hwmon h) (type u32 k))
  (let ((div (ash 1 (logand 3 (case k (0 (ash (aref (hwmon-regs h) #x47) -4)) (1 (ash (aref (hwmon-regs h) #x47) -6))
                                (t (if (winbond-p h) (ash (aref (hwmon-regs h) #x4B) -6) 1))))))
        (rpm (aref (hwmon-fans h) k)))
    (declare (type u32 div rpm))
    (if (= rpm 0) 0 (max 1 (min 255 (floor 1350000 (* rpm div)))))))

(defun bank (h) (declare (type hwmon h)) (if (winbond-p h) (logand (aref (hwmon-regs h) #x4E) 7) 0))

(defun hwmon-read (h reg)
  (declare (type hwmon h) (type u32 reg))
  (let ((b (bank h)) (m reg))
    (declare (type u32 b m))
    (when (and (= (logand reg #xF8) #x50) (/= b 0))
      (return-from hwmon-read
        (cond ((and (<= b 2) (= (logand reg 7) 0)) (logand (aref (hwmon-temps h) b) #xFF))
              ((and (= b 5) (<= reg #x51) (= (hwmon-kind h) +w83782d+)) (volt-byte h (+ 7 (logand reg 1))))
              (t (aref (hwmon-banks h) (+ (* b 16) (logand reg 7)))))))
    (when (and (>= reg #x60) (<= reg #x94)) (setq m (logand reg #x3F)))
    (cond ((and (>= m #x20) (<= m #x26)) (volt-byte h (- m #x20)))
          ((= m #x27) (logand (aref (hwmon-temps h) 0) #xFF))
          ((and (>= m #x28) (<= m #x2A)) (fan-byte h (- m #x28)))
          ;; Winbond's number, 5CA3h, the half that 4Eh bit 7 says
          ((and (= reg #x4F) (winbond-p h)) (if (logbitp 7 (aref (hwmon-regs h) #x4E)) #x5C #xA3))
          (t (aref (hwmon-regs h) (logand m #xFF))))))

(defun hwmon-write (h reg v)
  (declare (type hwmon h) (type u32 reg) (type u8 v))
  (let ((b (bank h)) (m (if (and (>= reg #x60) (<= reg #x94)) (logand reg #x3F) reg)))
    (declare (type u32 b m))
    (cond
      ((and (= (logand reg #xF8) #x50) (/= b 0))
       (when (if (<= b 2) (and (>= (logand reg 7) 2) (/= (logand reg 7) 7)) (and (= b 5) (>= reg #x54)))
         (setf (aref (hwmon-banks h) (+ (* b 16) (logand reg 7))) v)))
      ;; what is measured, the status and the chip's number read only
      ((or (and (>= m #x20) (<= m #x2A)) (= m #x41) (= m #x42) (= m #x4F) (= m #x58) (< m 6)) nil)
      ((and (>= m #x4A) (<= m #x4E) (not (winbond-p h))) nil)
      ((and (= m #x40) (logbitp 7 v)) (hwmon-reset h))
      ((and (= m #x49) (winbond-p h)) (setf (aref (hwmon-regs h) m) (logand v 1)))
      ((= m #x49) (when (logbitp 5 v) (hwmon-reset h)))
      (t (setf (aref (hwmon-regs h) (logand m #xFF)) v))))
  nil)

(defun step-index (h)
  "the interrupts' status and masks and the values' second place: the index goes on"
  (declare (type hwmon h))
  (let ((i (hwmon-index h)))
    (declare (type u32 i))
    (when (and (= (bank h) 0) (or (= i #x41) (= i #x43) (= i #x45) (= i #x56) (>= i #x60)))
      (setf (hwmon-index h) (logand (+ i 1) #x7F))))
  nil)

(defun hwmon-port-read (h a)
  "address A (0-7) of the chip's eight ports"
  (declare (type hwmon h) (type u32 a))
  (case a
    (5 (hwmon-index h))
    (6 (prog1 (hwmon-read h (hwmon-index h)) (step-index h)))
    (t #xFF)))

(defun hwmon-port-write (h a v)
  (declare (type hwmon h) (type u32 a) (type u8 v))
  (case a
    (5 (setf (hwmon-index h) (logand v #x7F)))
    (6 (hwmon-write h (hwmon-index h) v) (step-index h))
    (t nil))
  nil)
