;;;; gpio.lisp - Sunplus SPG290 GPIO Ports A..F and HyperScan dual 14-button+joystick controller interface.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; SPG290 provides 6 GPIO ports (Port A..F), each with Data, Output Buffer,
;;;; Direction, Attribute, and Interrupt registers *(unverified offsets)*.
;;;; On the Mattel HyperScan, two 6-pin PS/2-style controller ports connect
;;;; controllers with internal SPC MCUs (14 buttons + 8-way/analog joystick)
;;;; over ENABLE / CLK / DATA / RESET lines ([MAME] *(unverified bit assignments)*).

(in-package :dev.soc.spg290)

(defconstant +spg-gpio-ports+ 6)

;;; HyperScan 14-button digital mask bit positions (canonical internal bit layout)
(defconstant +hs-btn-up+     #x0001)
(defconstant +hs-btn-down+   #x0002)
(defconstant +hs-btn-left+   #x0004)
(defconstant +hs-btn-right+  #x0008)
(defconstant +hs-btn-green+  #x0010)
(defconstant +hs-btn-yellow+ #x0020)
(defconstant +hs-btn-red+    #x0040)
(defconstant +hs-btn-blue+   #x0080)
(defconstant +hs-btn-l1+     #x0100)
(defconstant +hs-btn-l2+     #x0200)
(defconstant +hs-btn-r1+     #x0400)
(defconstant +hs-btn-r2+     #x0800)
(defconstant +hs-btn-start+  #x1000)
(defconstant +hs-btn-select+ #x2000)

(defstruct (spg-gpio (:include dev) (:conc-name sgpio-))
  ;; 6 GPIO ports (A..F), 32 pins max each
  (in-pin   (make-array 6 :element-type 'u32 :initial-element 0) :type (simple-array u32 (6)))
  (out-buf  (make-array 6 :element-type 'u32 :initial-element 0) :type (simple-array u32 (6)))
  (dir      (make-array 6 :element-type 'u32 :initial-element 0) :type (simple-array u32 (6)))
  (attrib   (make-array 6 :element-type 'u32 :initial-element 0) :type (simple-array u32 (6)))
  (irq-en   (make-array 6 :element-type 'u32 :initial-element 0) :type (simple-array u32 (6)))
  (irq-sts  (make-array 6 :element-type 'u32 :initial-element 0) :type (simple-array u32 (6)))
  ;; Dual HyperScan controller state (ports 0 and 1): 14-bit buttons + (x | (y << 8)) axes
  (pad-btn  (make-array 2 :element-type 'u32 :initial-element 0) :type (simple-array u32 (2)))
  (pad-axis (make-array 2 :element-type 'u32 :initial-element #x00008080) :type (simple-array u32 (2)))
  (pad-shift (make-array 2 :element-type 'u32 :initial-element 0) :type (simple-array u32 (2)))
  (pad-ctrl 0 :type u32))                    ; serial shift latch/clock control

(defun sgpio-sync-irq (g)
  (declare (type spg-gpio g))
  (let ((any 0))
    (declare (type u32 any))
    (dotimes (p +spg-gpio-ports+)
      (when (/= (logand (aref (sgpio-irq-sts g) p) (aref (sgpio-irq-en g) p)) 0)
        (setq any 1)))
    (setf (dev-irq g) any))
  nil)

(defun sgpio-reset (g)
  (declare (type spg-gpio g))
  (dev-reset g)
  (dotimes (p +spg-gpio-ports+)
    (setf (aref (sgpio-in-pin g) p)  0
          (aref (sgpio-out-buf g) p) 0
          (aref (sgpio-dir g) p)     0
          (aref (sgpio-attrib g) p)  0
          (aref (sgpio-irq-en g) p)  0
          (aref (sgpio-irq-sts g) p) 0))
  (dotimes (c 2)
    (setf (aref (sgpio-pad-btn g) c)   0
          (aref (sgpio-pad-axis g) c)  #x00008080
          (aref (sgpio-pad-shift g) c) 0))
  (setf (sgpio-pad-ctrl g) 0)
  nil)

(defun sgpio-set-pad (g port buttons stick-x stick-y)
  "Update HyperScan controller PORT (0 or 1): 14-bit BUTTONS and 8-bit STICK-X / STICK-Y (128=centre)."
  (declare (type spg-gpio g) (type u32 port buttons stick-x stick-y))
  (when (< port 2)
    (let ((b (logand buttons #x3FFF))
          (ax (logior (logand stick-x #xFF) (ash (logand stick-y #xFF) 8))))
      (declare (type u32 b ax))
      (setf (aref (sgpio-pad-btn g) port) b
            (aref (sgpio-pad-axis g) port) ax)))
  nil)

(defun sgpio-pad-buttons (g port)
  (declare (type spg-gpio g) (type u32 port))
  (if (< port 2) (aref (sgpio-pad-btn g) port) 0))

(defun sgpio-pad-axes (g port)
  (declare (type spg-gpio g) (type u32 port))
  (if (< port 2) (aref (sgpio-pad-axis g) port) #x00008080))

(defun sgpio-set-input-pin (g port bit level)
  "Drive external GPIO input pin (PORT 0..5, BIT 0..31) and latch edge interrupt."
  (declare (type spg-gpio g) (type u32 port bit level))
  (when (and (< port +spg-gpio-ports+) (< bit 32))
    (let* ((old (aref (sgpio-in-pin g) port))
           (m (wrap 32 (ash 1 bit)))
           (nxt (if (/= level 0) (logior old m) (logand old (wrap 32 (lognot m))))))
      (declare (type u32 old m nxt))
      (setf (aref (sgpio-in-pin g) port) nxt)
      (when (and (/= old nxt) (logbitp bit (aref (sgpio-irq-en g) port)))
        (setf (aref (sgpio-irq-sts g) port) (logior (aref (sgpio-irq-sts g) port) m))
        (sgpio-sync-irq g))))
  nil)

(defun sgpio-port-read (g p)
  (declare (type spg-gpio g) (type u32 p))
  (let ((d (aref (sgpio-dir g) p)))
    (declare (type u32 d))
    (logior (logand (aref (sgpio-out-buf g) p) d)
            (logand (aref (sgpio-in-pin g) p) (wrap 32 (lognot d))))))

(defun sgpio-pad-packet (g port)
  "Pack HyperScan controller PORT state into a 32-bit word: bits 0..13 buttons, 16..23 X, 24..31 Y."
  (declare (type spg-gpio g) (type u32 port))
  (logior (aref (sgpio-pad-btn g) port)
          (ash (aref (sgpio-pad-axis g) port) 16)))

(defdevice spg-gpio-regs :size #x10000 :width 32 :lanes t :state (spg-gpio g :declared t)
  :rest (dev-read g off)
  :rest-write ((dev-store g off v mask)))

(defmacro def-spg-gpio-ports ()
  "Declare GPIO Ports A..F at 0x0020 stride *(unverified offsets)*."
  `(progn
     (defdevreg spg-gpio-regs gpio-data   (#x0000 :count 6 :stride #x0020)
       :keep 0 :moves t :read (sgpio-port-read g i)
       :write ((setf (aref (sgpio-out-buf g) i) (dev-merge (aref (sgpio-out-buf g) i) v mask))))
     (defdevreg spg-gpio-regs gpio-buf    (#x0004 :count 6 :stride #x0020)
       :place (aref (sgpio-out-buf g) i))
     (defdevreg spg-gpio-regs gpio-dir    (#x0008 :count 6 :stride #x0020)
       :place (aref (sgpio-dir g) i))
     (defdevreg spg-gpio-regs gpio-attrib (#x000C :count 6 :stride #x0020)
       :place (aref (sgpio-attrib g) i))
     (defdevreg spg-gpio-regs gpio-irq-en (#x0010 :count 6 :stride #x0020)
       :place (aref (sgpio-irq-en g) i)
       :write ((sgpio-sync-irq g)))
     (defdevreg spg-gpio-regs gpio-irq-st (#x0014 :count 6 :stride #x0020)
       :place (aref (sgpio-irq-sts g) i)
       :fields ((sts 0 32 :w1c))
       :write ((sgpio-sync-irq g)))))

(def-spg-gpio-ports)

;; HyperScan dual controller serial-shift and direct status registers at +0200h *(unverified)*
;; pad-ctrl: bit 0 = P1 latch, bit 1 = P1 clock, bit 2 = P2 latch, bit 3 = P2 clock
(defdevreg spg-gpio-regs pad-ctrl #x0200 :place (sgpio-pad-ctrl g) :reset 0
  :write ((when (logbitp 0 written) (setf (aref (sgpio-pad-shift g) 0) (sgpio-pad-packet g 0)))
          (when (logbitp 1 written) (setf (aref (sgpio-pad-shift g) 0) (ash (aref (sgpio-pad-shift g) 0) -1)))
          (when (logbitp 2 written) (setf (aref (sgpio-pad-shift g) 1) (sgpio-pad-packet g 1)))
          (when (logbitp 3 written) (setf (aref (sgpio-pad-shift g) 1) (ash (aref (sgpio-pad-shift g) 1) -1)))))
(defdevreg spg-gpio-regs pad1-serial #x0204 :access :ro :moves t :read (aref (sgpio-pad-shift g) 0))
(defdevreg spg-gpio-regs pad2-serial #x0208 :access :ro :moves t :read (aref (sgpio-pad-shift g) 1))
(defdevreg spg-gpio-regs pad1-direct #x020C :access :ro :moves t :read (sgpio-pad-packet g 0))
(defdevreg spg-gpio-regs pad2-direct #x0210 :access :ro :moves t :read (sgpio-pad-packet g 1))

(define-device-access spg-gpio-regs :read sgpio-read :write sgpio-write :reset sgpio-reg-reset)
