;;;; timer.lisp - Sunplus SPG290 programmable timers (6 channels at 0x0400 stride).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; MAME (`spg29x.cpp` [MAME]) maps the SPG290 timer bank at `0x08160000`
;;;; (`0x88160000` KSEG0) with channel index `(offset >> 10) & 0x07` (`0x400`
;;;; byte stride per timer). Each timer provides Control 1/2, Preload, Counter,
;;;; Prescaler, and W1C Status registers (sub-register layout *(unverified)*).

(in-package :dev.soc.spg290)

(defconstant +spg-timer-count+ 6)

(defstruct (spg-timer (:include dev) (:conc-name stmr-))
  (ctrl1   (make-array 6 :element-type 'u32 :initial-element 0) :type (simple-array u32 (6)))
  (ctrl2   (make-array 6 :element-type 'u32 :initial-element 0) :type (simple-array u32 (6)))
  (preload (make-array 6 :element-type 'u32 :initial-element 0) :type (simple-array u32 (6)))
  (count   (make-array 6 :element-type 'u32 :initial-element 0) :type (simple-array u32 (6)))
  (presc   (make-array 6 :element-type 'u32 :initial-element 0) :type (simple-array u32 (6)))
  (status  (make-array 6 :element-type 'u32 :initial-element 0) :type (simple-array u32 (6))))

(defun stmr-sync-irq (tm)
  (declare (type spg-timer tm))
  (let ((bits 0))
    (declare (type u32 bits))
    (dotimes (k +spg-timer-count+)
      (when (and (logbitp 0 (aref (stmr-status tm) k))
                 (logbitp 2 (aref (stmr-ctrl1 tm) k)))
        (setq bits (logior bits (ash 1 k)))))
    (setf (dev-irq tm) bits))
  nil)

(defun stmr-reset (tm)
  (declare (type spg-timer tm))
  (dev-reset tm)
  (dotimes (k +spg-timer-count+)
    (setf (aref (stmr-ctrl1 tm) k)   0
          (aref (stmr-ctrl2 tm) k)   0
          (aref (stmr-preload tm) k) 0
          (aref (stmr-count tm) k)   0
          (aref (stmr-presc tm) k)   0
          (aref (stmr-status tm) k)  0))
  nil)

(defun stmr-tick (tm cycles)
  "Advance all enabled SPG290 timers by CYCLES CPU clocks."
  (declare (type spg-timer tm) (type u32 cycles))
  (dotimes (k +spg-timer-count+)
    (let ((c1 (aref (stmr-ctrl1 tm) k)))
      (declare (type u32 c1))
      (when (logbitp 0 c1)                   ; bit 0 = timer enable
        (let* ((shift (ldb (byte 4 4) c1))   ; bits 7:4 = power-of-2 prescaler shift
               (step (if (= shift 0)
                         cycles
                         (let* ((acc (+ (aref (stmr-presc tm) k) cycles))
                                (q (ash acc (- shift)))
                                (rem (logand acc (- (ash 1 shift) 1))))
                           (declare (type u32 acc q rem))
                           (setf (aref (stmr-presc tm) k) rem)
                           q))))
          (declare (type u32 shift step))
          (when (> step 0)
            (let ((cnt (aref (stmr-count tm) k))
                  (pre (aref (stmr-preload tm) k)))
              (declare (type u32 cnt pre))
              (if (<= cnt step)
                  (progn
                    ;; Timer expired: latch status bit 0, reload if auto-reload (bit 1)
                    (setf (aref (stmr-status tm) k) (logior (aref (stmr-status tm) k) 1))
                    (if (logbitp 1 c1)
                        (setf (aref (stmr-count tm) k)
                              (spg-reloaded-count (if (= pre 0) #xFFFF pre) (- step cnt)))
                        (setf (aref (stmr-count tm) k) 0
                              (aref (stmr-ctrl1 tm) k) (logand c1 #xFFFFFFFE))))
                  (setf (aref (stmr-count tm) k) (- cnt step)))))))))
  (stmr-sync-irq tm)
  nil)

(defdevice spg-timer-regs :size #x10000 :width 32 :lanes t :state (spg-timer tm :declared t)
  :rest (dev-read tm off)
  :rest-write ((dev-store tm off v mask)))

(defmacro def-spg-timer-bank ()
  "Declare the 6 SPG290 timer channels at 0x0400 stride (`(offset >> 10) & 7` [MAME])."
  `(progn
     (defdevreg spg-timer-regs tmr-ctrl1   (#x0000 :count 6 :stride #x0400)
       :place (aref (stmr-ctrl1 tm) i)
       :write ((when (and (logbitp 0 (aref (stmr-ctrl1 tm) i))
                          (= (aref (stmr-count tm) i) 0)
                          (/= (aref (stmr-preload tm) i) 0))
                 (setf (aref (stmr-count tm) i) (aref (stmr-preload tm) i)))
               (stmr-sync-irq tm)))
     (defdevreg spg-timer-regs tmr-ctrl2   (#x0004 :count 6 :stride #x0400)
       :place (aref (stmr-ctrl2 tm) i))
     (defdevreg spg-timer-regs tmr-preload (#x0008 :count 6 :stride #x0400)
       :place (aref (stmr-preload tm) i)
       :write ((when (= (logand (aref (stmr-ctrl1 tm) i) 1) 0)
                 (setf (aref (stmr-count tm) i) (aref (stmr-preload tm) i)))))
     (defdevreg spg-timer-regs tmr-count   (#x000C :count 6 :stride #x0400)
       :place (aref (stmr-count tm) i) :moves t)
     (defdevreg spg-timer-regs tmr-status  (#x0010 :count 6 :stride #x0400)
       :place (aref (stmr-status tm) i)
       :fields ((sts 0 32 :w1c))
       :write ((stmr-sync-irq tm)))))

(def-spg-timer-bank)

(define-device-access spg-timer-regs :read stmr-read :write stmr-write :reset stmr-reg-reset)
