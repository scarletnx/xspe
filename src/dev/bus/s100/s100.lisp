;;;; s100.lisp - IEEE-696 / Altair S-100 bus backplane (I/O map, 16/24-bit banks, VI0-VI7, front panel, phantom ROM).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Modelled from [SIMH] (AltairZ80/altairz80_sys.c, Altair/altair_sys.c) and
;;;; IEEE Std 696-1983 Standard Interface Devices (S-100 Bus) *(unverified:
;;;; default port assignments and front-panel LED bit order from memory)*.

(in-package :dev.bus.s100)

;; Front-panel status LED bit masks (Altair 8800 / IMSAI 8080)
(defconstant +s100-led-inte+ #x0001)
(defconstant +s100-led-prot+ #x0002)
(defconstant +s100-led-memr+ #x0004)
(defconstant +s100-led-inp+ #x0008)
(defconstant +s100-led-m1+ #x0010)
(defconstant +s100-led-out+ #x0020)
(defconstant +s100-led-hlta+ #x0040)
(defconstant +s100-led-stack+ #x0080)
(defconstant +s100-led-wo+ #x0100)
(defconstant +s100-led-int+ #x0200)
(defconstant +s100-led-wait+ #x0400)
(defconstant +s100-led-hlda+ #x0800)

(defmacro s100-arr (type n init)
  `(make-array ,n :element-type ',type :initial-element ,init))

(defstruct (s100 (:include dev))
  ;; Declared 32-bit backplane control register backing slots
  (bank-reg 0 :type u32)                ; global A23:A16 bank register (8-bit)
  (phantom-ctrl #x00100001 :type u32)   ; bit 0: active, bits 15:4: base/256, bits 27:16: size/256 (default 4 KiB at 0)
  (wp-mask 0 :type u32)                 ; 16-bit per-4 KiB page write-protect mask
  (vi-en 0 :type u32)                   ; VI0..VI7 enable mask
  (sense-sw 0 :type u32)                ; 16-bit front-panel sense switches (high byte = port 0xFF)
  (addr-led 0 :type u32)                ; 16-bit front-panel address LEDs
  (data-led 0 :type u32)                ; 8-bit front-panel data LEDs
  (stat-led 0 :type u32)                ; 12-bit front-panel status LEDs
  ;; Phantom ROM window parameters
  (phantom-on 1 :type u8)
  (phantom-base 0 :type u32)
  (phantom-size 4096 :type u32)
  ;; Front-panel run/stop state
  (running 0 :type u8)
  ;; Vectored interrupt controller (VI0 highest .. VI7 lowest)
  (vi-pend 0 :type u8)
  (vi-isr 0 :type u8)
  (vi-vec (make-array 8 :element-type 'u8 :initial-contents '(#xC7 #xCF #xD7 #xDF #xE7 #xEF #xF7 #xFF))
          :type (simple-array u8 (8)))
  ;; Per-4 KiB page extended bank map (16 entries -> A23:A16)
  (page-bank (s100-arr u8 16 0) :type (simple-array u8 (16)))
  ;; 256-port I/O slot latches and device tags
  (io-val (s100-arr u8 256 #xFF) :type (simple-array u8 (256)))
  (io-tag (s100-arr u8 256 0) :type (simple-array u8 (256)))
  ;; 64 KiB backing RAM staging window + 4 KiB Phantom Boot ROM
  (ram (s100-arr u8 65536 0) :type (simple-array u8 (65536)))
  (rom (s100-arr u8 4096 #xFF) :type (simple-array u8 (4096))))

(declaim (type s100 *s100*))
(defparameter *s100* (make-s100))

(defun s100-update-irq (b)
  (declare (type s100 b))
  (let ((active (logand (s100-vi-pend b) (s100-vi-en b) #xFF)))
    (declare (type u32 active))
    (setf (dev-irq b) active)
    (if (/= active 0)
        (setf (s100-stat-led b) (logior (s100-stat-led b) +s100-led-int+))
        (setf (s100-stat-led b) (logand (s100-stat-led b) (wrap 32 (lognot +s100-led-int+))))))
  nil)

(defun s100-apply-phantom-ctrl (b v)
  (declare (type s100 b) (type u32 v))
  (let* ((on (if (logbitp 0 v) 1 0))
         (base (ash (logand (ash v -4) #xFFF) 8))
         (sz (ash (logand (ash v -16) #xFFF) 8)))
    (declare (type u32 on base sz))
    (setf (s100-phantom-on b) (wrap 8 on)
          (s100-phantom-base b) base
          (s100-phantom-size b) (min sz 4096)))
  nil)

(defun s100-phantom-active-p (b)
  (declare (type s100 b))
  (if (and (/= (s100-phantom-on b) 0) (> (s100-phantom-size b) 0)) 1 0))

;;; ---- Vectored Interrupt Controller (VI0..VI7) -----------------------------

(defun s100-vi-raise (b line)
  "Assert vectored interrupt line LINE (0..7; VI0 highest priority)."
  (declare (type s100 b) (type u32 line))
  (let ((bit (ash 1 (logand line 7))))
    (declare (type u32 bit))
    (setf (s100-vi-pend b) (wrap 8 (logior (s100-vi-pend b) bit)))
    (s100-update-irq b))
  nil)

(defun s100-vi-clear (b line)
  "Deassert pending vectored interrupt line LINE (0..7)."
  (declare (type s100 b) (type u32 line))
  (let ((mask (wrap 8 (lognot (ash 1 (logand line 7))))))
    (declare (type u32 mask))
    (setf (s100-vi-pend b) (logand (s100-vi-pend b) mask))
    (s100-update-irq b))
  nil)

(defun s100-vi-ack (b)
  "Acknowledge highest-priority enabled pending VI0..VI7; moves bit to ISR and returns vector byte (or #xFF)."
  (declare (type s100 b))
  (let ((active (logand (s100-vi-pend b) (s100-vi-en b) #xFF)))
    (declare (type u32 active))
    (dotimes (i 8)
      (when (logbitp i active)
        (let ((bit (ash 1 i)))
          (declare (type u32 bit))
          (setf (s100-vi-pend b) (logand (s100-vi-pend b) (wrap 8 (lognot bit)))
                (s100-vi-isr b) (wrap 8 (logior (s100-vi-isr b) bit)))
          (s100-update-irq b)
          (return-from s100-vi-ack (aref (s100-vi-vec b) i)))))
    #xFF))

(defun s100-vi-eoi (b line)
  "End-of-interrupt for VI line LINE (0..7) or all if LINE >= 8."
  (declare (type s100 b) (type u32 line))
  (if (>= line 8)
      (setf (s100-vi-isr b) 0)
      (setf (s100-vi-isr b) (logand (s100-vi-isr b) (wrap 8 (lognot (ash 1 line))))))
  nil)

(defun s100-vi-set-vec (b line vec)
  (declare (type s100 b) (type u32 line vec))
  (setf (aref (s100-vi-vec b) (logand line 7)) (wrap 8 vec))
  nil)

;;; ---- 16/24-bit Banked Memory & Phantom ROM --------------------------------

(defun s100-set-bank (b bank)
  "Set global A23:A16 bank register and update all 16 page bank entries."
  (declare (type s100 b) (type u32 bank))
  (let ((bk (logand bank #xFF)))
    (declare (type u32 bk))
    (setf (s100-bank-reg b) bk)
    (dotimes (p 16) (setf (aref (s100-page-bank b) p) (wrap 8 bk))))
  nil)

(defun s100-set-page-bank (b page bank)
  "Map 4 KiB page PAGE (0..15) to 8-bit extended bank BANK (A23:A16)."
  (declare (type s100 b) (type u32 page bank))
  (setf (aref (s100-page-bank b) (logand page 15)) (wrap 8 bank))
  nil)

(defun s100-translate-addr (b addr16)
  "Translate 16-bit CPU address ADDR16 to 24-bit IEEE-696 physical address via page bank map."
  (declare (type s100 b) (type u32 addr16))
  (let* ((a16 (logand addr16 #xFFFF))
         (pg (logand (ash a16 -12) 15))
         (bk (aref (s100-page-bank b) pg)))
    (declare (type u32 a16 pg bk))
    (logior (ash bk 16) a16)))

(defun s100-set-phantom (b active base size)
  "Configure Phantom Boot ROM overlay (ACTIVE 0/1, BASE, SIZE up to 4096)."
  (declare (type s100 b) (type u32 active base size))
  (let ((on (if (/= active 0) 1 0))
        (sz (min size 4096)))
    (declare (type u32 on sz))
    (setf (s100-phantom-on b) (wrap 8 on)
          (s100-phantom-base b) (logand base #xFFFFFF)
          (s100-phantom-size b) sz
          (s100-phantom-ctrl b) (logior on
                                        (ash (logand (ash base -8) #xFFF) 4)
                                        (ash (logand (ash sz -8) #xFFF) 16))))
  nil)

(defun s100-rom-load (b off byte)
  (declare (type s100 b) (type u32 off byte))
  (when (< off 4096)
    (setf (aref (s100-rom b) off) (wrap 8 byte)))
  nil)

(defun s100-ram-get (b addr)
  (declare (type s100 b) (type u32 addr))
  (aref (s100-ram b) (logand addr #xFFFF)))

(defun s100-ram-set (b addr byte)
  (declare (type s100 b) (type u32 addr byte))
  (let* ((a16 (logand addr #xFFFF))
         (pg (logand (ash a16 -12) 15)))
    (declare (type u32 a16 pg))
    (unless (logbitp pg (s100-wp-mask b))
      (setf (aref (s100-ram b) a16) (wrap 8 byte))))
  nil)

(defun s100-rom-read (b off bytes)
  (declare (type s100 b) (type u32 off bytes))
  (let ((lo (aref (s100-rom b) (logand off #xFFF))))
    (declare (type u32 lo))
    (if (= bytes 2)
        (logior lo (ash (aref (s100-rom b) (logand (+ off 1) #xFFF)) 8))
        lo)))

(defun s100-ram-read (b addr bytes)
  (declare (type s100 b) (type u32 addr bytes))
  (let* ((a16 (logand addr #xFFFF))
         (lo (aref (s100-ram b) a16)))
    (declare (type u32 a16 lo))
    (setf (s100-addr-led b) a16
          (s100-data-led b) lo)
    (if (= bytes 2)
        (logior lo (ash (aref (s100-ram b) (logand (+ a16 1) #xFFFF)) 8))
        lo)))

(defun s100-ram-write (b addr bytes val)
  (declare (type s100 b) (type u32 addr bytes val))
  (let ((a16 (logand addr #xFFFF)))
    (declare (type u32 a16))
    (setf (s100-addr-led b) a16
          (s100-data-led b) (logand val #xFF))
    (s100-ram-set b a16 (logand val #xFF))
    (when (= bytes 2)
      (s100-ram-set b (logand (+ a16 1) #xFFFF) (logand (ash val -8) #xFF))))
  nil)

;;; ---- 256-port I/O & Front-Panel Switches/LEDs -----------------------------

(defun s100-set-port-tag (b port tag)
  (declare (type s100 b) (type u32 port tag))
  (setf (aref (s100-io-tag b) (logand port #xFF)) (wrap 8 tag))
  nil)

(defun s100-port-tag (b port)
  (declare (type s100 b) (type u32 port))
  (aref (s100-io-tag b) (logand port #xFF)))

(defun s100-port-read (b port)
  (declare (type s100 b) (type u32 port))
  (aref (s100-io-val b) (logand port #xFF)))

(defun s100-port-write (b port val)
  (declare (type s100 b) (type u32 port val))
  (setf (aref (s100-io-val b) (logand port #xFF)) (wrap 8 val))
  nil)

(defun s100-bank-port-read (b) (declare (type s100 b)) (logand (s100-bank-reg b) #xFF))
(defun s100-bank-port-write (b v) (declare (type s100 b) (type u32 v)) (s100-set-bank b v) nil)

(defun s100-vi-port-read (b) (declare (type s100 b)) (s100-vi-ack b))
(defun s100-vi-port-write (b v)
  (declare (type s100 b) (type u32 v))
  (setf (s100-vi-en b) (logand v #xFF))
  (s100-update-irq b)
  nil)

(defun s100-sense-hi (b)
  "Altair/IMSAI port 0xFF reads high byte (A15..A8) of front-panel sense switches."
  (declare (type s100 b))
  (logand (ash (s100-sense-sw b) -8) #xFF))

(defun s100-panel-led-write (b v)
  "IMSAI port 0xFF write drives front-panel output LEDs."
  (declare (type s100 b) (type u32 v))
  (setf (s100-data-led b) (logand v #xFF))
  nil)

(defun s100-set-sense (b sw16)
  (declare (type s100 b) (type u32 sw16))
  (setf (s100-sense-sw b) (logand sw16 #xFFFF))
  nil)

(defun s100-panel-examine (b next-p)
  "Front-panel EXAMINE (loads addr from sense-sw) or EXAMINE NEXT (increments addr); updates data LEDs."
  (declare (type s100 b) (type u32 next-p))
  (let ((a (if (/= next-p 0)
               (logand (+ (s100-addr-led b) 1) #xFFFF)
               (logand (s100-sense-sw b) #xFFFF))))
    (declare (type u32 a))
    (setf (s100-addr-led b) a
          (s100-data-led b) (s100-ram-get b a))
    (s100-data-led b)))

(defun s100-panel-deposit (b next-p)
  "Front-panel DEPOSIT or DEPOSIT NEXT: writes low byte of sense-sw to memory at ADDR-LED."
  (declare (type s100 b) (type u32 next-p))
  (let ((a (if (/= next-p 0)
               (logand (+ (s100-addr-led b) 1) #xFFFF)
               (logand (s100-addr-led b) #xFFFF)))
        (d (logand (s100-sense-sw b) #xFF)))
    (declare (type u32 a d))
    (s100-ram-set b a d)
    (setf (s100-addr-led b) a (s100-data-led b) d))
  nil)

(defun s100-panel-run (b)
  (declare (type s100 b))
  (setf (s100-running b) 1
        (s100-stat-led b) (logand (s100-stat-led b) (wrap 32 (lognot +s100-led-wait+))))
  nil)

(defun s100-panel-stop (b)
  (declare (type s100 b))
  (setf (s100-running b) 0
        (s100-stat-led b) (logior (s100-stat-led b) +s100-led-wait+))
  nil)

(defun s100-panel-action (b cmd)
  (declare (type s100 b) (type u32 cmd))
  (let ((c (logand cmd #x0F)))
    (declare (type u32 c))
    (cond ((= c 1) (s100-panel-examine b 0))
          ((= c 2) (s100-panel-examine b 1))
          ((= c 3) (s100-panel-deposit b 0))
          ((= c 4) (s100-panel-deposit b 1))
          ((= c 5) (s100-panel-run b))
          ((= c 6) (s100-panel-stop b))))
  nil)

;;; ---- Declared register interface + DEFBUSMAP for I/O and Memory -----------

(defdevice s100 :size 64 :width 32 :state (s100 b :declared t))

(defdevreg s100 bank-reg     #x00 :keep #xFF :write ((s100-set-bank b v)))
(defdevreg s100 phantom-ctrl #x04 :reset #x00100001 :keep #x0FFFFFFF :write ((s100-apply-phantom-ctrl b v)))
(defdevreg s100 wp-mask      #x08 :keep #xFFFF)
(defdevreg s100 vi-en        #x0C :keep #xFF :write ((s100-update-irq b)))
(defdevreg s100 vi-pend-r    #x10 :access :ro :read (s100-vi-pend b))
(defdevreg s100 vi-isr-r     #x14 :access :ro :read (s100-vi-isr b))
(defdevreg s100 vi-ack-r     #x18 :access :ro :read (s100-vi-ack b) :read-acts t)
(defdevreg s100 vi-eoi-w     #x18 :access :wo :keep 0 :write ((s100-vi-eoi b v)))
(defdevreg s100 sense-sw     #x1C :keep #xFFFF)
(defdevreg s100 addr-led     #x20 :keep #xFFFF)
(defdevreg s100 data-led     #x24 :keep #xFF)
(defdevreg s100 stat-led     #x28 :keep #x0FFF)
(defdevreg s100 panel-cmd    #x2C :access :wo :keep 0 :write ((s100-panel-action b v)))
(defdevreg s100 run-stat     #x30 :access :ro
  :read (logior (s100-running b) (ash (s100-phantom-on b) 1) (ash (if (/= (dev-irq b) 0) 1 0) 2)))

(define-device-access s100)

(defbusmap s100-io (:bits 8 :sizes (8) :open #xFF)
  (bank-port  #xFD 1 :read (s100-bank-port-read *s100*) :write (s100-bank-port-write *s100* v))
  (vi-port    #xFE 1 :read (s100-vi-port-read *s100*) :write (s100-vi-port-write *s100* v))
  (sense-port #xFF 1 :read (s100-sense-hi *s100*) :write (s100-panel-led-write *s100* v))
  (io-slots   0 256  :read (s100-port-read *s100* off) :write (s100-port-write *s100* off v)))

(defbusmap s100-mem (:bits 24 :sizes (8 16) :order :le :open #xFF)
  (phantom-rom 0 #x1000000
               :access :ro
               :when (= (s100-phantom-active-p *s100*) 1)
               :window ((s100-phantom-base *s100*) (s100-phantom-size *s100*))
               :read (s100-rom-read *s100* off bytes))
  (ram         0 #x1000000
               :read (s100-ram-read *s100* a bytes)
               :write (s100-ram-write *s100* a bytes v)))

(defun s100-reset (b)
  (declare (type s100 b))
  (dev-reset b)
  (s100-registers-reset b)
  (setf (s100-phantom-on b) 1 (s100-phantom-base b) 0 (s100-phantom-size b) 4096
        (s100-running b) 0 (s100-vi-pend b) 0 (s100-vi-isr b) 0)
  (dotimes (p 16) (setf (aref (s100-page-bank b) p) 0))
  (dotimes (i 256) (setf (aref (s100-io-val b) i) #xFF))
  nil)

(defun s100-tick (b cycles)
  (declare (type s100 b) (type u32 cycles))
  (declare (ignore cycles))
  (s100-update-irq b)
  nil)

(defun s100-irq-p (b)
  (declare (type s100 b))
  (if (/= (dev-irq b) 0) 1 0))
