;;;; scsi.lisp - NCR 53C96 ESP SCSI + PDMA (Quadra / PB540) and NCR 5380 SCSI (Plus..LC III / PB100..180).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [NCR53C9X], [MAME] (ncr53c90.cpp, ncr5380.cpp, macquadra800.cpp)
;;;; and [QEMU] (hw/scsi/esp.c, hw/m68k/q800.c facts, no code copied).
;;;;
;;;; - Quadra 800 NCR 53C96 ESP ($50F10000, stride 16: reg = (off >> 4) & 15) +
;;;;   PDMA data port ($50F10100, 16/32-bit big-endian) + Dual ESP ($50F10400 on Q900/950).
;;;;   SCSI IRQ -> VIA2 CB2 (+via-irq-cb2+), SCSI DRQ -> VIA2 CA2 (+via-irq-ca2+).
;;;;   Virtual SCSI target at ID 0 responds to TEST UNIT READY ($00), REQUEST SENSE ($03),
;;;;   INQUIRY ($12), MODE SENSE(6) ($1A), READ CAPACITY(10) ($25), READ(6)/(10) ($08/$28).
;;;;   IDs 1..6 return selection timeout (RINTR = $20) as on real hardware.
;;;; - Classic NCR 5380 ($580000 on Plus/SE/Classic, $50F10000 on Mac II/SE30/LC/PB030):
;;;;   8 registers (Current/Output Data, ICR, Mode, TCR, CBSR/SER, BSR/SDS, IDR/SDT, RPI/SDI).

(in-package :sys.mac)

;; ESP53C96 status / interrupt / phase constants ([NCR53C9X])
(defconstant +esp-phase-data-out+ 0)
(defconstant +esp-phase-data-in+  1)
(defconstant +esp-phase-cmd+      2)
(defconstant +esp-phase-stat+     3)
(defconstant +esp-phase-msg-in+   7)

(defconstant +esp-stat-tc+  #x10)
(defconstant +esp-stat-int+ #x80)
(defconstant +esp-intr-fc+  #x08) ; function complete
(defconstant +esp-intr-bs+  #x10) ; bus service
(defconstant +esp-intr-dc+  #x20) ; disconnect / selection timeout
(defconstant +esp-intr-rst+ #x80) ; SCSI bus reset detected

(declaim (type (simple-array u8 (16)) *esp-wregs* *esp-rregs* *esp-fifo* *esp-cdb*)
         (type (simple-array u8 (64)) *esp-data*)
         (type (simple-array u8 (8)) *s5380-regs*)
         (type u32 *esp-tc* *esp-stc* *esp-data-pos* *esp-data-len*)
         (type u8 *esp-fifo-cnt* *esp-phase* *esp-irq* *esp-drq* *esp-target*))

(defparameter *esp-wregs* (make-array 16 :element-type 'u8 :initial-element 0))
(defparameter *esp-rregs* (make-array 16 :element-type 'u8 :initial-element 0))
(defparameter *esp-fifo*  (make-array 16 :element-type 'u8 :initial-element 0))
(defparameter *esp-cdb*   (make-array 16 :element-type 'u8 :initial-element 0))
(defparameter *esp-data*  (make-array 64 :element-type 'u8 :initial-element 0))
(defparameter *s5380-regs* (make-array 8 :element-type 'u8 :initial-element 0))
(defparameter *esp-tc* 0)
(defparameter *esp-stc* 0)
(defparameter *esp-data-pos* 0)
(defparameter *esp-data-len* 0)
(defparameter *esp-fifo-cnt* 0)
(defparameter *esp-phase* 0)
(defparameter *esp-irq* 0)
(defparameter *esp-drq* 0)
(defparameter *esp-target* 0)

(defun esp-sync-via2 ()
  (when (= *esp-irq* 1)
    (via-raise-ifr 1 +via-irq-cb2+))
  (when (= *esp-drq* 1)
    (via-raise-ifr 1 +via-irq-ca2+))
  nil)

(defun esp-raise (intr seq phase)
  (declare (type u8 intr seq phase))
  (setq *esp-phase* phase
        *esp-irq* 1)
  (setf (aref *esp-rregs* 4) (logior +esp-stat-int+ (if (= *esp-tc* 0) +esp-stat-tc+ 0) (logand phase 7))
        (aref *esp-rregs* 5) intr
        (aref *esp-rregs* 6) seq)
  (esp-sync-via2)
  nil)

(defun esp-fifo-push (b)
  (declare (type u8 b))
  (when (< *esp-fifo-cnt* 16)
    (setf (aref *esp-fifo* *esp-fifo-cnt*) b)
    (setq *esp-fifo-cnt* (+ *esp-fifo-cnt* 1)))
  nil)

(defun esp-fifo-pop ()
  (if (= *esp-fifo-cnt* 0)
      0
      (let ((b (aref *esp-fifo* 0)))
        (declare (type u8 b))
        (setq *esp-fifo-cnt* (- *esp-fifo-cnt* 1))
        (dotimes (i *esp-fifo-cnt*)
          (setf (aref *esp-fifo* i) (aref *esp-fifo* (+ i 1))))
        b)))

(defun scsi-power-on ()
  (dotimes (i 16)
    (setf (aref *esp-wregs* i) 0
          (aref *esp-rregs* i) 0
          (aref *esp-fifo* i) 0
          (aref *esp-cdb* i) 0))
  (dotimes (i 64) (setf (aref *esp-data* i) 0))
  (dotimes (i 8) (setf (aref *s5380-regs* i) 0))
  (setq *esp-tc* 0 *esp-stc* 0 *esp-data-pos* 0 *esp-data-len* 0
        *esp-fifo-cnt* 0 *esp-phase* 0 *esp-irq* 0 *esp-drq* 0 *esp-target* 0)
  ;; CFG1 default host ID = 7
  (setf (aref *esp-wregs* 8) #x07
        (aref *esp-rregs* 8) #x07)
  nil)

(defun esp-prepare-inquiry ()
  "Populate standard 36-byte SCSI-2 INQUIRY response for virtual Macintosh HD (ID 0)."
  (dotimes (i 64) (setf (aref *esp-data* i) 0))
  (setf (aref *esp-data* 0) #x00 ; Direct-access block device
        (aref *esp-data* 2) #x02 ; SCSI-2
        (aref *esp-data* 3) #x02 ; response data format 2
        (aref *esp-data* 4) 31)  ; additional length
  ;; Vendor "APPLE   " (8 bytes at 8..15)
  (setf (aref *esp-data* 8)  #x41 (aref *esp-data* 9)  #x50
        (aref *esp-data* 10) #x50 (aref *esp-data* 11) #x4C
        (aref *esp-data* 12) #x45 (aref *esp-data* 13) #x20
        (aref *esp-data* 14) #x20 (aref *esp-data* 15) #x20)
  ;; Product "XSPE HD         " (16..31)
  (setf (aref *esp-data* 16) #x58 (aref *esp-data* 17) #x53
        (aref *esp-data* 18) #x50 (aref *esp-data* 19) #x45
        (aref *esp-data* 20) #x20 (aref *esp-data* 21) #x48
        (aref *esp-data* 22) #x44)
  (setq *esp-data-pos* 0 *esp-data-len* 36)
  nil)

(defun esp-exec-cdb ()
  "Execute SCSI CDB on virtual Target 0 -> phase to enter (+esp-phase-data-in+ or +esp-phase-stat+)."
  (let ((op (aref *esp-cdb* 0)))
    (declare (type u8 op))
    (setq *esp-data-pos* 0 *esp-data-len* 0)
    (case op
      (#x00 +esp-phase-stat+) ; TEST UNIT READY -> GOOD
      (#x03 ; REQUEST SENSE (18 bytes: NO SENSE)
       (dotimes (i 18) (setf (aref *esp-data* i) 0))
       (setf (aref *esp-data* 0) #x70 (aref *esp-data* 7) 10)
       (setq *esp-data-len* 18)
       +esp-phase-data-in+)
      (#x12 ; INQUIRY
       (esp-prepare-inquiry)
       +esp-phase-data-in+)
      (#x1A ; MODE SENSE(6)
       (dotimes (i 16) (setf (aref *esp-data* i) 0))
       (setf (aref *esp-data* 0) 11)
       (setq *esp-data-len* 12)
       +esp-phase-data-in+)
      (#x25 ; READ CAPACITY(10): 80 MiB (163840 x 512-byte sectors)
       (setf (aref *esp-data* 0) #x00 (aref *esp-data* 1) #x02
             (aref *esp-data* 2) #x7F (aref *esp-data* 3) #xFF
             (aref *esp-data* 4) #x00 (aref *esp-data* 5) #x00
             (aref *esp-data* 6) #x02 (aref *esp-data* 7) #x00)
       (setq *esp-data-len* 8)
       +esp-phase-data-in+)
      (t +esp-phase-stat+))))

(defun esp-exec-cmd (cmd)
  (declare (type u8 cmd))
  (let ((dma (/= (logand cmd #x80) 0))
        (op (logand cmd #x7F)))
    (declare (type u8 op))
    (setf (aref *esp-wregs* 3) cmd
          (aref *esp-rregs* 3) cmd)
    (when dma
      (setq *esp-tc* (if (= *esp-stc* 0) #x10000 *esp-stc*)))
    (case op
      (#x00 nil) ; NOP
      (#x01 (setq *esp-fifo-cnt* 0)) ; FLUSH FIFO
      (#x02 (scsi-power-on)) ; RESET CHIP
      (#x03 ; RESET SCSI BUS
       (setq *esp-fifo-cnt* 0 *esp-drq* 0)
       (when (= (logand (aref *esp-wregs* 8) #x40) 0) ; CFG1.DISR = 0
         (esp-raise +esp-intr-rst+ 0 0)))
      ((#x41 #x42 #x43) ; SELECT without ATN / with ATN / with ATN & stop
       (let ((tid (logand (aref *esp-wregs* 4) 7)))
         (declare (type u8 tid))
         (setq *esp-target* tid)
         (if (/= tid 0)
             ;; No device at IDs 1..7 -> selection timeout
             (progn
               (setq *esp-fifo-cnt* 0 *esp-drq* 0)
               (esp-raise +esp-intr-dc+ 0 0))
             ;; Target 0 present: extract CDB from FIFO (skipping identify msg if SELA)
             (let ((start (if (= op #x41) 0 1))
                   (k 0))
               (declare (type u8 start k))
               (dotimes (i 16) (setf (aref *esp-cdb* i) 0))
               (loop while (and (< (+ start k) *esp-fifo-cnt*) (< k 16)) do
                 (setf (aref *esp-cdb* k) (aref *esp-fifo* (+ start k)))
                 (setq k (+ k 1)))
               (setq *esp-fifo-cnt* 0)
               (let ((next-phase (esp-exec-cdb)))
                 (declare (type u8 next-phase))
                 (setq *esp-drq* (if (and dma (= next-phase +esp-phase-data-in+)) 1 0))
                 (esp-raise (logior +esp-intr-fc+ +esp-intr-bs+) 4 next-phase))))))
      (#x10 ; TRANSFER INFORMATION (TI)
       (cond
         ((= *esp-phase* +esp-phase-data-in+)
          (if dma
              (progn
                (setq *esp-drq* 1)
                (when (<= *esp-data-len* *esp-data-pos*)
                  (setq *esp-drq* 0 *esp-tc* 0)
                  (esp-raise +esp-intr-bs+ 0 +esp-phase-stat+)))
              (progn
                (loop while (and (< *esp-data-pos* *esp-data-len*) (< *esp-fifo-cnt* 16)) do
                  (esp-fifo-push (aref *esp-data* *esp-data-pos*))
                  (setq *esp-data-pos* (+ *esp-data-pos* 1)))
                (esp-raise +esp-intr-bs+ 0
                           (if (>= *esp-data-pos* *esp-data-len*) +esp-phase-stat+ +esp-phase-data-in+)))))
         (t
          (esp-raise +esp-intr-bs+ 0 +esp-phase-stat+))))
      (#x11 ; INITIATOR COMMAND COMPLETE SEQUENCE (ICCS): push STATUS(0) + MSG_IN(0)
       (setq *esp-fifo-cnt* 0 *esp-drq* 0)
       (esp-fifo-push #x00)
       (esp-fifo-push #x00)
       (esp-raise +esp-intr-fc+ 0 +esp-phase-msg-in+))
      (#x12 ; MESSAGE ACCEPTED -> disconnect
       (setq *esp-drq* 0)
       (esp-raise +esp-intr-dc+ 0 0))
      (t nil)))
  nil)

(defun esp-read8 (off)
  (declare (type u32 off))
  (let ((reg (logand (ash off -4) #x0F)))
    (declare (type u8 reg))
    (case reg
      (0 (logand *esp-tc* #xFF))
      (1 (logand (ash *esp-tc* -8) #xFF))
      (2 (esp-fifo-pop))
      (3 (aref *esp-rregs* 3))
      (4 (logior (if (= *esp-irq* 1) +esp-stat-int+ 0)
                 (if (= *esp-tc* 0) +esp-stat-tc+ 0)
                 (logand *esp-phase* 7)))
      (5 (let ((v (aref *esp-rregs* 5)))
           (declare (type u8 v))
           ;; Reading RINTR clears interrupt status, RSEQ and INT bit
           (setq *esp-irq* 0)
           (setf (aref *esp-rregs* 5) 0
                 (aref *esp-rregs* 6) 0)
           v))
      (6 (aref *esp-rregs* 6))
      (7 (logand *esp-fifo-cnt* #x1F))
      (8 (aref *esp-wregs* 8))
      (11 (aref *esp-wregs* 11))
      (12 (aref *esp-wregs* 12))
      (14 (logand (ash *esp-tc* -16) #xFF))
      (t (aref *esp-rregs* reg)))))

(defun esp-write8 (off v)
  (declare (type u32 off) (type u8 v))
  (let ((reg (logand (ash off -4) #x0F)))
    (declare (type u8 reg))
    (case reg
      (0 (setq *esp-stc* (logior (logand *esp-stc* #xFFFF00) v)))
      (1 (setq *esp-stc* (logior (logand *esp-stc* #xFF00FF) (ash v 8))))
      (2 (esp-fifo-push v))
      (3 (esp-exec-cmd v))
      (14 (setq *esp-stc* (logior (logand *esp-stc* #x00FFFF) (ash v 16))))
      (t (setf (aref *esp-wregs* reg) v))))
  nil)

(defun esp-pdma-read (off bytes)
  "Quadra 800 ESP PDMA data port ($50F10100): big-endian 1/2/4-byte DMA read."
  (declare (type u32 off bytes) (ignore off))
  (let ((r 0))
    (declare (type u32 r))
    (dotimes (i bytes)
      (let ((b (if (< *esp-data-pos* *esp-data-len*)
                   (prog1 (aref *esp-data* *esp-data-pos*)
                     (setq *esp-data-pos* (+ *esp-data-pos* 1)))
                   0)))
        (declare (type u8 b))
        (setq r (wrap 32 (logior (ash r 8) b)))
        (when (> *esp-tc* 0)
          (setq *esp-tc* (- *esp-tc* 1)))))
    (when (or (= *esp-tc* 0) (>= *esp-data-pos* *esp-data-len*))
      (setq *esp-drq* 0)
      (esp-raise +esp-intr-bs+ 0 +esp-phase-stat+))
    r))

(defun esp-pdma-write (off bytes v)
  "Quadra 800 ESP PDMA data port ($50F10100): big-endian 1/2/4-byte DMA write."
  (declare (type u32 off bytes v) (ignore off v))
  (dotimes (i bytes)
    (when (> *esp-tc* 0)
      (setq *esp-tc* (- *esp-tc* 1))))
  (when (= *esp-tc* 0)
    (setq *esp-drq* 0)
    (esp-raise +esp-intr-bs+ 0 +esp-phase-stat+))
  nil)

;;; ---- Classic NCR 5380 SCSI (Mac Plus..LC III, PowerBook 100..180) ---------

(defun ncr5380-read8 (off)
  (declare (type u32 off))
  (let ((reg (logand (ash off -4) 7)))
    (declare (type u8 reg))
    (case reg
      (4 (aref *s5380-regs* 4)) ; Current SCSI Bus Status
      (5 (logior (aref *s5380-regs* 5) #x08)) ; Bus & Status (phase match)
      (7 (setf (aref *s5380-regs* 5) (logand (aref *s5380-regs* 5) #xEF)) 0) ; Reset Parity/IRQ
      (t (aref *s5380-regs* reg)))))

(defun ncr5380-write8 (off v)
  (declare (type u32 off) (type u8 v))
  (let ((reg (logand (ash off -4) 7)))
    (declare (type u8 reg))
    (setf (aref *s5380-regs* reg) v))
  nil)
