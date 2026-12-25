;;;; simhdev.lisp - OpenSIMH S/360-370-390 channel peripherals wired to dev.bus.css.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Wires the shared OpenSIMH mainframe channel devices into the System/370
;;;; channel subsystem (src/dev/bus/css):
;;;;   * dev.storage.tape3420 : IBM 2400/3420/3480/3490 tape drives (0x180..0x187)
;;;;   * dev.io.ibm3270       : IBM 3215 console (0x009) & 3270/3274 terminals (0x0C0..0x0C7)
;;;;   * dev.io.ibm1403       : IBM 2540 card reader (0x00C), punch (0x00D), 1403 printer (0x00E)

(in-package :sys.s390)

(defconstant +kind-tape3420+ 7)
(defconstant +kind-ibm3270+ 8)
(defconstant +kind-ibm1403+ 9)

(declaim (type dev.storage.tape3420:tape3420 *tape3420*)
         (type dev.io.ibm3270:ibm3270 *ibm3270-con*
               *ibm3270-0* *ibm3270-1* *ibm3270-2* *ibm3270-3*
               *ibm3270-4* *ibm3270-5* *ibm3270-6* *ibm3270-7*)
         (type dev.io.ibm1403:ibm1403 *ibm1403*)
         (type (simple-array u16 (9)) *ibm3270-addr*)
         (type u32 *ibm3270-count*))

(defvar *tape3420* (dev.storage.tape3420:make-tape3420))
(defvar *ibm3270-con* (dev.io.ibm3270:make-ibm3270))
(defvar *ibm3270-0* (dev.io.ibm3270:make-ibm3270))
(defvar *ibm3270-1* (dev.io.ibm3270:make-ibm3270))
(defvar *ibm3270-2* (dev.io.ibm3270:make-ibm3270))
(defvar *ibm3270-3* (dev.io.ibm3270:make-ibm3270))
(defvar *ibm3270-4* (dev.io.ibm3270:make-ibm3270))
(defvar *ibm3270-5* (dev.io.ibm3270:make-ibm3270))
(defvar *ibm3270-6* (dev.io.ibm3270:make-ibm3270))
(defvar *ibm3270-7* (dev.io.ibm3270:make-ibm3270))
(defvar *ibm1403* (dev.io.ibm1403:make-ibm1403))
(defvar *ibm3270-addr* (make-array 9 :element-type 'u16 :initial-element #xFFFF))
(defparameter *ibm3270-count* 0)

(defun ibm3270-unit (u)
  "Select ibm3270 controller instance for unit U (0..7 = local 3270 terminals, 8 = 3215 console)."
  (declare (type u32 u))
  (case u
    (0 *ibm3270-0*)
    (1 *ibm3270-1*)
    (2 *ibm3270-2*)
    (3 *ibm3270-3*)
    (4 *ibm3270-4*)
    (5 *ibm3270-5*)
    (6 *ibm3270-6*)
    (7 *ibm3270-7*)
    (otherwise *ibm3270-con*)))

(defun s390-simh-reset ()
  "Reset all wired OpenSIMH mainframe channel peripherals."
  (dev.storage.tape3420:tape3420-reset *tape3420*)
  (dev.io.ibm3270:ibm3270-reset *ibm3270-con*)
  (dev.io.ibm3270:ibm3270-write *ibm3270-con* #x00 dev.io.ibm3270:+ibm3270-mode-3215+)
  (dotimes (i 8)
    (let ((term (ibm3270-unit i)))
      (dev.io.ibm3270:ibm3270-reset term)
      (dev.io.ibm3270:ibm3270-write term #x00 dev.io.ibm3270:+ibm3270-mode-3270+)))
  (dev.io.ibm1403:ibm1403-reset *ibm1403*)
  (dotimes (i 9) (setf (aref *ibm3270-addr* i) #xFFFF))
  (setq *ibm3270-count* 0)
  nil)

(defun tape3420-attach (addr model)
  "Attach IBM 2400/3420/3480/3490 tape unit at channel address ADDR with MODEL -> 1 or 0."
  (declare (type u16 addr) (type u32 model))
  (let ((u (logand addr 7)))
    (declare (type u32 u))
    (if (= (css-attach addr +kind-tape3420+ (wrap 16 u)) +css-none+)
        0
        (progn
          (dev.storage.tape3420:tape3420-set-model *tape3420* u model)
          1))))

(defun ibm3270-attach (addr mode)
  "Attach IBM 3270 terminal (MODE 0) or 3215 console (MODE 1) at channel address ADDR -> 1 or 0."
  (declare (type u16 addr) (type u32 mode))
  (let ((u (if (= mode dev.io.ibm3270:+ibm3270-mode-3215+) 8 (logand addr 7))))
    (declare (type u32 u))
    (if (= (css-attach addr +kind-ibm3270+ (wrap 16 u)) +css-none+)
        0
        (let ((d (ibm3270-unit u)))
          (dev.io.ibm3270:ibm3270-write d #x00 mode)
          (setf (aref *ibm3270-addr* u) addr)
          (when (< u 8) (setq *ibm3270-count* (+ *ibm3270-count* 1)))
          1))))

(defun ibm1403-attach (addr subdev)
  "Attach IBM 1403 printer (SUBDEV 0), 2540 card reader (1), or 2540 punch (2) at ADDR -> 1 or 0."
  (declare (type u16 addr) (type u32 subdev))
  (if (= (css-attach addr +kind-ibm1403+ (wrap 16 subdev)) +css-none+)
      0
      1))

(defun s390-simh-attach-defaults ()
  "Attach default OpenSIMH channel devices on any addresses not already claimed by conf.lisp:
   0x009 (3215 console), 0x00C (2540 reader), 0x00D (2540 punch), 0x00E (1403 printer),
   0x0C0..0x0C7 (3270 local terminals), 0x180..0x187 (3420/3480 tape drives)."
  (with-machine-model (s390hw)
    (let ((tmodel (feature-case
                    (:s360 dev.storage.tape3420:+tape3420-model-2400+)
                    (:esa390 dev.storage.tape3420:+tape3420-model-3490+)
                    (:s370xa dev.storage.tape3420:+tape3420-model-3480+)
                    (t dev.storage.tape3420:+tape3420-model-3420+))))
      (declare (type u32 tmodel))
      (ibm3270-attach #x009 dev.io.ibm3270:+ibm3270-mode-3215+)
      (ibm1403-attach #x00C dev.io.ibm1403:+ibm1403-dev-cdr+)
      (ibm1403-attach #x00D dev.io.ibm1403:+ibm1403-dev-cdp+)
      (ibm1403-attach #x00E dev.io.ibm1403:+ibm1403-dev-lpr+)
      (dotimes (i 8)
        (ibm3270-attach (wrap 16 (+ #x0C0 i)) dev.io.ibm3270:+ibm3270-mode-3270+)
        (tape3420-attach (wrap 16 (+ #x180 i)) tmodel))))
  nil)

;;; ---- CSS CCW dispatch adapters --------------------------------------------

(defun tape3420-css-ccw (unit cmd count)
  "Execute CSS channel command CMD of COUNT bytes on tape3420 drive UNIT through *css-buf*."
  (declare (type u16 unit) (type u8 cmd) (type u32 count))
  (let ((n (min count 65536)))
    (declare (type u32 n))
    (when (= (logand cmd 3) 1)
      (dotimes (i n)
        (dev.storage.tape3420:tape3420-buf-set *tape3420* i (aref *css-buf* i))))
    (let* ((st (dev.storage.tape3420:tape3420-ccw *tape3420* unit cmd n))
           (resid (min count (dev.storage.tape3420:tape3420-read *tape3420* #x0C)))
           (back (min (- count resid) 65536)))
      (declare (type u32 st resid back))
      (when (and (/= (logand cmd 3) 1) (/= (logand cmd 3) 3))
        (dotimes (i back)
          (setf (aref *css-buf* i) (wrap 8 (dev.storage.tape3420:tape3420-buf-get *tape3420* i)))))
      (logior (logand st #xFF) (ash (logand resid #xFFFF) 8)))))

(defun ibm3270-css-ccw (unit cmd count)
  "Execute CSS channel command CMD of COUNT bytes on ibm3270 unit UNIT through *css-buf*."
  (declare (type u16 unit) (type u8 cmd) (type u32 count))
  (let ((d (ibm3270-unit unit))
        (n (min count 4096)))
    (declare (type u32 n))
    (when (= (logand cmd 3) 1)
      (dotimes (i n)
        (dev.io.ibm3270:ibm3270-io-set d i (aref *css-buf* i))))
    (let* ((st (dev.io.ibm3270:ibm3270-ccw d cmd n))
           (avail (dev.io.ibm3270:ibm3270-io-count d))
           (back (min count (min avail 4096)))
           (resid (if (= (logand cmd 3) 1) 0 (if (> count back) (- count back) 0))))
      (declare (type u32 st avail back resid))
      (when (and (/= (logand cmd 3) 1) (/= (logand cmd 3) 3))
        (dotimes (i back)
          (setf (aref *css-buf* i) (wrap 8 (dev.io.ibm3270:ibm3270-io-get d i)))))
      (logior (logand st #xFF) (ash (logand resid #xFFFF) 8)))))

(defun ibm1403-css-ccw (unit cmd count)
  "Execute CSS channel command CMD of COUNT bytes on ibm1403 subdevice UNIT through *css-buf*."
  (declare (type u16 unit) (type u8 cmd) (type u32 count))
  (let ((n (min count 256)))
    (declare (type u32 n))
    (when (= (logand cmd 3) 1)
      (dotimes (i n)
        (dev.io.ibm1403:ibm1403-buf-set *ibm1403* i (aref *css-buf* i))))
    (let* ((st (dev.io.ibm1403:ibm1403-ccw *ibm1403* unit cmd n))
           (is-read (or (= (logand cmd 3) 2) (= cmd #x04) (= cmd #xE4)))
           (back (if is-read (min n (if (= cmd #x04) 1 (if (= cmd #xE4) 7 80))) 0))
           (resid (if is-read (if (> count back) (- count back) 0) 0)))
      (declare (type u32 st back resid))
      (when is-read
        (dotimes (i back)
          (setf (aref *css-buf* i) (wrap 8 (dev.io.ibm1403:ibm1403-buf-get *ibm1403* i)))))
      (logior (logand st #xFF) (ash (logand resid #xFFFF) 8)))))

(defun s390-simh-tick (cycles)
  "Tick OpenSIMH channel peripherals and forward pending attention interrupts to CSS."
  (declare (type u32 cycles))
  (dev.storage.tape3420:tape3420-tick *tape3420* cycles)
  (dev.io.ibm1403:ibm1403-tick *ibm1403* cycles)
  (dotimes (i 9)
    (let ((d (ibm3270-unit i))
          (addr (aref *ibm3270-addr* i)))
      (declare (type u16 addr))
      (dev.io.ibm3270:ibm3270-tick d cycles)
      (when (and (/= addr #xFFFF) (/= (dev.io.ibm3270:ibm3270-irq-p d) 0))
        (css-attention addr))))
  nil)
