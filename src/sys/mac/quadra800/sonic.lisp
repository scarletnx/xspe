;;;; sonic.lisp - National Semiconductor DP83932C SONIC Ethernet ($50F0A000) & Apple MAC PROM ($50F08000).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [MAME] (dp83932c.cpp, macquadra800.cpp) and [QEMU]
;;;; (hw/net/dp8393x.c, hw/m68k/q800.c facts, no code copied):
;;;;   - 64 registers (32-bit stride, 16-bit data) at $50F0A000-$50F0BFFF:
;;;;     $00 CR (RST #x0080, ST #x0020, STP #x0010, RXEN #x0008, RXDIS #x0004,
;;;;             TXP #x0002, HTX #x0001, LCAM #x0200, RRRA #x0100)
;;;;     $01 DCR, $02 RCR, $03 TCR, $04 IMR, $05 ISR (W1C), $06 UTDA, $07 CTDA,
;;;;     $0D URDA, $0E CRDA, $13 EOBC, $14 URRA, $15 RSA, $16 REA, $17 RRP, $18 RWP,
;;;;     $21 CEP, $22 CAP2, $23 CAP1, $24 CAP0, $25 CE, $26 CDP, $27 CDC, $28 SR (#x0004),
;;;;     $29/$2A WT0/WT1, $2B RSC, $2C CRCT, $2D FAET, $2E MPT, $3E DCR2.
;;;;   - Interrupt routed to MC68040 IPL 3 (*sonic-irq*).
;;;;   - Apple MAC address PROM at $50F08000: 6 bit-reversed OUI/NIC bytes + 2 checksum bytes.
;;;;   - Also provides MACE Ethernet stub ($50F18000) for Quadra 840AV.

(in-package :sys.mac)

(defconstant +sonic-cr-htx+   #x0001)
(defconstant +sonic-cr-txp+   #x0002)
(defconstant +sonic-cr-rxdis+ #x0004)
(defconstant +sonic-cr-rxen+  #x0008)
(defconstant +sonic-cr-stp+   #x0010)
(defconstant +sonic-cr-st+    #x0020)
(defconstant +sonic-cr-rst+   #x0080)
(defconstant +sonic-cr-rrra+  #x0100)
(defconstant +sonic-cr-lcam+  #x0200)

(defconstant +sonic-isr-ptx+  #x0200)
(defconstant +sonic-isr-lcd+  #x1000)

(declaim (type (simple-array u16 (64)) *sonic-regs*)
         (type (simple-array u16 (48)) *sonic-cam*)
         (type (simple-array u8 (16)) *sonic-prom*)
         (type (simple-array u8 (32)) *mace-regs*))

(defparameter *sonic-regs* (make-array 64 :element-type 'u16 :initial-element 0))
(defparameter *sonic-cam*  (make-array 48 :element-type 'u16 :initial-element 0))
;; Apple MAC 08:00:07:80:08:00 bit-reversed per Quadra 800 PROM convention ([QEMU] q800.c facts)
(defparameter *sonic-prom*
  (make-array 16 :element-type 'u8 :initial-contents
    '(#x10 #x00 #xE0 #x01 #x10 #x00 #x1E #xE1
      #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00)))
(defparameter *mace-regs* (make-array 32 :element-type 'u8 :initial-element 0))

(defun sonic-update-irq ()
  (let ((imr (aref *sonic-regs* #x04))
        (isr (aref *sonic-regs* #x05)))
    (declare (type u16 imr isr))
    (setq *sonic-irq* (if (/= (logand imr isr) 0) 1 0))
    (q8-update-irq))
  nil)

(defun sonic-power-on ()
  (dotimes (i 64) (setf (aref *sonic-regs* i) 0))
  (dotimes (i 48) (setf (aref *sonic-cam* i) 0))
  (dotimes (i 32) (setf (aref *mace-regs* i) 0))
  ;; Power-on defaults: CR.RST=1, SR=#x0004 (DP83932C), EOBC=#x02F8
  (setf (aref *sonic-regs* #x00) +sonic-cr-rst+
        (aref *sonic-regs* #x13) #x02F8
        (aref *sonic-regs* #x28) #x0004)
  (setq *sonic-irq* 0)
  nil)

(defun sonic-dma-read (a dw)
  (declare (type u32 a) (type u8 dw))
  (if (/= dw 0)
      (if (< (+ a 3) *ram-size*) (mem-read 32 (+ +ram+ a) :be) 0)
      (if (< (+ a 1) *ram-size*) (mem-read 16 (+ +ram+ a) :be) 0)))

(defun sonic-load-cam ()
  "Load CAM entries from guest DRAM at (URRA << 16 | CDP) for CDC entries; raise ISR.LCD."
  (let* ((urra (aref *sonic-regs* #x14))
         (cdp (aref *sonic-regs* #x26))
         (cdc (logand (aref *sonic-regs* #x27) #x1F))
         (dw (if (/= (logand (aref *sonic-regs* #x01) #x0020) 0) 1 0))
         (stride (if (/= dw 0) 4 2))
         (base (logior (ash urra 16) cdp)))
    (declare (type u32 urra cdp cdc stride base) (type u8 dw))
    (dotimes (i (min cdc 16))
      (let* ((a (wrap 32 (+ base (* i stride 4))))
             (cep (logand (sonic-dma-read a dw) #x0F))
             (cap0 (logand (sonic-dma-read (wrap 32 (+ a stride)) dw) #xFFFF))
             (cap1 (logand (sonic-dma-read (wrap 32 (+ a (* stride 2))) dw) #xFFFF))
             (cap2 (logand (sonic-dma-read (wrap 32 (+ a (* stride 3))) dw) #xFFFF)))
        (declare (type u32 a cep cap0 cap1 cap2))
        (setf (aref *sonic-cam* (* cep 3))       cap0
              (aref *sonic-cam* (+ (* cep 3) 1)) cap1
              (aref *sonic-cam* (+ (* cep 3) 2)) cap2)))
    (let ((ce-addr (wrap 32 (+ base (* cdc stride 4)))))
      (declare (type u32 ce-addr))
      (setf (aref *sonic-regs* #x25) (logand (sonic-dma-read ce-addr dw) #xFFFF)))
    (setf (aref *sonic-regs* #x27) 0
          (aref *sonic-regs* #x00) (logandc2 (aref *sonic-regs* #x00) +sonic-cr-lcam+)
          (aref *sonic-regs* #x05) (logior (aref *sonic-regs* #x05) +sonic-isr-lcd+))
    (sonic-update-irq))
  nil)

(defun sonic-read32 (off)
  (declare (type u32 off))
  (let ((reg (logand (ash off -2) #x3F)))
    (declare (type u8 reg))
    (case reg
      (#x22 (aref *sonic-cam* (+ (* (logand (aref *sonic-regs* #x21) #x0F) 3) 2)))
      (#x23 (aref *sonic-cam* (+ (* (logand (aref *sonic-regs* #x21) #x0F) 3) 1)))
      (#x24 (aref *sonic-cam* (* (logand (aref *sonic-regs* #x21) #x0F) 3)))
      (t (aref *sonic-regs* reg)))))

(defun sonic-write32 (off v)
  (declare (type u32 off v))
  (let ((reg (logand (ash off -2) #x3F))
        (w (logand v #xFFFF)))
    (declare (type u8 reg) (type u16 w))
    (case reg
      (#x00 ; CR
       (cond
         ((/= (logand w +sonic-cr-rst+) 0)
          (setf (aref *sonic-regs* #x00) +sonic-cr-rst+
                (aref *sonic-regs* #x05) 0)
          (sonic-update-irq))
         (t
          (let ((cur (logandc2 (aref *sonic-regs* #x00) +sonic-cr-rst+)))
            (declare (type u16 cur))
            (when (/= (logand w +sonic-cr-rxen+) 0) (setq cur (logior cur +sonic-cr-rxen+)))
            (when (/= (logand w +sonic-cr-rxdis+) 0) (setq cur (logandc2 cur +sonic-cr-rxen+)))
            (when (/= (logand w +sonic-cr-st+) 0) (setq cur (logior cur +sonic-cr-st+)))
            (when (/= (logand w +sonic-cr-stp+) 0) (setq cur (logandc2 cur +sonic-cr-st+)))
            (setf (aref *sonic-regs* #x00) cur)
            (when (/= (logand w +sonic-cr-lcam+) 0)
              (sonic-load-cam))
            (when (/= (logand w +sonic-cr-txp+) 0)
              (setf (aref *sonic-regs* #x03) (logior (aref *sonic-regs* #x03) #x0001) ; PTX OK
                    (aref *sonic-regs* #x05) (logior (aref *sonic-regs* #x05) +sonic-isr-ptx+))
              (sonic-update-irq))))))
      (#x04 ; IMR
       (setf (aref *sonic-regs* #x04) w)
       (sonic-update-irq))
      (#x05 ; ISR (W1C)
       (setf (aref *sonic-regs* #x05) (logandc2 (aref *sonic-regs* #x05) w))
       (sonic-update-irq))
      (#x28 nil) ; SR read-only
      (t (setf (aref *sonic-regs* reg) w))))
  nil)

(defun sonic-read (off bytes)
  (declare (type u32 off bytes))
  (let ((w (sonic-read32 (logand off #xFFFFFFFC))))
    (declare (type u32 w))
    (case bytes
      (4 w)
      (2 (if (= (logand off 2) 0) (ash w -16) (logand w #xFFFF)))
      (t (logand (ash w (- (* 8 (- 3 (logand off 3))))) #xFF)))))

(defun sonic-write (off bytes v)
  (declare (type u32 off bytes v))
  (let ((a (logand off #xFFFFFFFC)))
    (declare (type u32 a))
    (sonic-write32 a (if (= bytes 2) (logand v #xFFFF) v)))
  nil)

(defun sonic-prom-read8 (off)
  (declare (type u32 off))
  (aref *sonic-prom* (logand off #x0F)))

(defun mace-read8 (off)
  (declare (type u32 off))
  (let ((r (logand (ash off -4) #x1F)))
    (declare (type u8 r))
    (case r
      (#x0E #x40) ; CHIPID lo
      (#x0F #x09) ; CHIPID hi
      (t (aref *mace-regs* r)))))

(defun mace-write8 (off v)
  (declare (type u32 off) (type u8 v))
  (setf (aref *mace-regs* (logand (ash off -4) #x1F)) v)
  nil)
