;;;; flash.lisp - Dreamcast 128 KiB Flash ROM (Macronix MX29LV002T / MX29F002T) JEDEC LLE state machine.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Mapped at physical 0x00200000..0x0021FFFF (G1 bus; A17 tied low on 2 Mbit Macronix
;;;; MX29LV002T/MX29F002T, device ID 0xB0 [MX29LV002T]). Supports standard AMD/JEDEC
;;;; software command sequences used by the Dreamcast Boot ROM and Katana/KallistiOS
;;;; flash drivers [MX29LV002T] *(unverified: from [WASHDC])*:
;;;;   - Read / Reset: 0xF0 at any address
;;;;   - Autoselect (0x5555<-0xAA, 0x2AAA<-0x55, 0x5555<-0x90): manufacturer ID, device ID,
;;;;     and sector write-protect status (factory partition 0x1A000..0x1BFFF protected)
;;;;   - Byte Program (0x5555<-0xAA, 0x2AAA<-0x55, 0x5555<-0xA0, addr<-data): NOR AND-program
;;;;   - Sector Erase (0xAA/0x55/0x80/0xAA/0x55, sector<-0x30): top-boot sector layout
;;;;     (64 KiB @ 0x00000, 32 KiB @ 0x10000, 8 KiB @ 0x18000, 8 KiB @ 0x1A000 RO, 16 KiB @ 0x1C000)
;;;;   - Chip Erase (0xAA/0x55/0x80/0xAA/0x55, 0x5555<-0x10): erases writable sectors to 0xFF.

(in-package :sys.dreamcast)

;; JEDEC FSM states:
;;   0 = READ, 1 = UNLOCK1 (saw 0x5555=0xAA), 2 = UNLOCK2 (saw 0x2AAA=0x55),
;;   3 = AUTOSELECT, 4 = PROGRAM (next write programs byte),
;;   5 = ERASE_SETUP (saw 0x80), 6 = ERASE_UNLOCK1, 7 = ERASE_UNLOCK2
(declaim (type u8 *flash-state*))
(defparameter *flash-state* 0)

(defun flash-reset ()
  "Reset Flash ROM JEDEC command state machine to READ mode."
  (setq *flash-state* 0)
  nil)

(defun flash-factory-ro-p (off)
  "Non-zero when OFF lies in the factory-protected 8 KiB partition (0x1A000..0x1BFFF)."
  (declare (type u32 off))
  (if (and (>= off #x1A000) (< off #x1C000)) 1 0))

(defun flash-erase-sector (off)
  "Erase the MX29LV001T top-boot sector containing OFF to 0xFF (factory partition ignored)."
  (declare (type u32 off))
  (let ((a (logand off #x1FFFF))
        (start 0)
        (len 0))
    (declare (type u32 a start len))
    (cond
      ((< a #x10000) (setq start #x00000 len #x10000))
      ((< a #x18000) (setq start #x10000 len #x08000))
      ((< a #x1A000) (setq start #x18000 len #x02000))
      ((< a #x1C000) (setq start #x1A000 len 0))       ; Partition 0: factory write-protected
      (t             (setq start #x1C000 len #x04000)))
    (dotimes (i len)
      (mem-write 8 (+ +flash+ start i) #xFF)))
  nil)

(defun flash-erase-chip ()
  "Erase all writable Flash ROM sectors to 0xFF, preserving factory partition 0x1A000..0x1BFFF."
  (dotimes (i #x1A000) (mem-write 8 (+ +flash+ i) #xFF))
  (dotimes (i #x04000) (mem-write 8 (+ +flash+ #x1C000 i) #xFF))
  nil)

(defun flash-read-byte (off)
  "Read one byte from Flash ROM at offset OFF (0..0x1FFFF)."
  (declare (type u32 off))
  (let ((a (logand off #x1FFFF)))
    (declare (type u32 a))
    (if (= *flash-state* 3)
        (case (logand a #xFF)
          (0 (machine-model-value dreamcast :flash-mfr))
          (1 (machine-model-value dreamcast :flash-dev))
          (2 (flash-factory-ro-p a))
          (t (mem-read 8 (+ +flash+ a))))
        (mem-read 8 (+ +flash+ a)))))

(defun flash-peek (off bytes)
  "Side-effect-free peek of 1, 2, or 4 little-endian bytes from Flash ROM."
  (declare (type u32 off bytes))
  (let ((a (logand off #x1FFFF)))
    (declare (type u32 a))
    (case bytes
      (1 (mem-read 8 (+ +flash+ a)))
      (2 (mem-read 16 (+ +flash+ (logand a #x1FFFE)) :le))
      (t (mem-read 32 (+ +flash+ (logand a #x1FFFC)) :le)))))

(defun flash-read (off bytes)
  "Bus read of 1, 2, or 4 little-endian bytes from Flash ROM."
  (declare (type u32 off bytes))
  (let ((a (logand off #x1FFFF)))
    (declare (type u32 a))
    (if (= *flash-state* 0)
        (case bytes
          (1 (mem-read 8 (+ +flash+ a)))
          (2 (mem-read 16 (+ +flash+ (logand a #x1FFFE)) :le))
          (t (mem-read 32 (+ +flash+ (logand a #x1FFFC)) :le)))
        (case bytes
          (1 (flash-read-byte a))
          (2 (logior (the u32 (flash-read-byte a))
                     (ash (the u32 (flash-read-byte (+ a 1))) 8)))
          (t (logior (the u32 (flash-read-byte a))
                     (ash (the u32 (flash-read-byte (+ a 1))) 8)
                     (ash (the u32 (flash-read-byte (+ a 2))) 16)
                     (ash (the u32 (flash-read-byte (+ a 3))) 24)))))))

(defun flash-write-byte (off val)
  "Process one JEDEC command or program byte write at Flash offset OFF."
  (declare (type u32 off) (type u8 val))
  (let ((a (logand off #x1FFFF))
        (cmd-a (logand off #x7FFF))
        (st *flash-state*))
    (declare (type u32 a cmd-a) (type u8 st))
    (cond
      ((= st 4)
       ;; NOR flash byte program clears 1->0 bits only; factory partition is protected
       (when (= (flash-factory-ro-p a) 0)
         (let ((old (mem-read 8 (+ +flash+ a))))
           (declare (type u8 old))
           (mem-write 8 (+ +flash+ a) (logand old val))))
       (setq *flash-state* 0))
      ((= val #xF0)
       (setq *flash-state* 0))
      ((= st 0)
       (when (and (= cmd-a #x5555) (= val #xAA))
         (setq *flash-state* 1)))
      ((= st 1)
       (if (and (= cmd-a #x2AAA) (= val #x55))
           (setq *flash-state* 2)
           (setq *flash-state* 0)))
      ((= st 2)
       (if (= cmd-a #x5555)
           (case val
             (#x90 (setq *flash-state* 3))
             (#xA0 (setq *flash-state* 4))
             (#x80 (setq *flash-state* 5))
             (t    (setq *flash-state* 0)))
           (setq *flash-state* 0)))
      ((= st 3)
       (when (and (= cmd-a #x5555) (= val #xAA))
         (setq *flash-state* 1)))
      ((= st 5)
       (if (and (= cmd-a #x5555) (= val #xAA))
           (setq *flash-state* 6)
           (setq *flash-state* 0)))
      ((= st 6)
       (if (and (= cmd-a #x2AAA) (= val #x55))
           (setq *flash-state* 7)
           (setq *flash-state* 0)))
      ((= st 7)
       (cond
         ((and (= cmd-a #x5555) (= val #x10)) (flash-erase-chip))
         ((= val #x30) (flash-erase-sector a)))
       (setq *flash-state* 0))
      (t (setq *flash-state* 0))))
  nil)

(defun flash-write (off bytes v)
  "Bus write of 1, 2, or 4 little-endian bytes to Flash ROM."
  (declare (type u32 off bytes v))
  (case bytes
    (1 (flash-write-byte off (wrap 8 v)))
    (2 (flash-write-byte off (wrap 8 v))
       (flash-write-byte (+ off 1) (wrap 8 (ash v -8))))
    (t (flash-write-byte off (wrap 8 v))
       (flash-write-byte (+ off 1) (wrap 8 (ash v -8)))
       (flash-write-byte (+ off 2) (wrap 8 (ash v -16)))
       (flash-write-byte (+ off 3) (wrap 8 (ash v -24)))))
  nil)
