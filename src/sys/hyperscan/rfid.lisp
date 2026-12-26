;;;; rfid.lisp - Mattel HyperScan 13.56 MHz ISO/IEC 15693 RFID trading card reader (hyperscan_card).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Models the contactless IntelliCard reader connected to the SPG290 I2C bus
;;;; (`spg290_i2c` / `hyperscan_card.cpp` [MAME]). Implements ISO/IEC 15693
;;;; CRC-16-CCITT (poly 0x8408, init 0xFFFF, inverted), 8-byte Tag-it HF-I UID,
;;;; 64 x 4-byte user memory blocks with per-block lock flags, and ISO-15693
;;;; commands: INVENTORY (0x01), STAY_QUIET (0x02), READ_SINGLE_BLOCK (0x20),
;;;; WRITE_SINGLE_BLOCK (0x21), LOCK_BLOCK (0x22), READ_MULTIPLE_BLOCKS (0x23),
;;;; SELECT (0x25), RESET_TO_READY (0x26), GET_SYSTEM_INFORMATION (0x2B), and
;;;; GET_MULTIPLE_BLOCK_SECURITY_STATUS (0x2C). I2C framing wrapper *(unverified)*.

(in-package :sys.hyperscan)

(defconstant +rfid-max-blocks+ 64)           ; up to 64 x 4-byte blocks = 256 bytes [MAME]
(defconstant +rfid-crc-ok+     #xF0B8)       ; ISO/IEC 15693 valid-frame CRC residual

(defstruct (hs-rfid (:conc-name rfid-))
  (present     0 :type u8)                   ; 1 when a card is placed on the reader
  (quiet       0 :type u8)                   ; 1 after STAY_QUIET until field reset
  (selected    0 :type u8)
  (dsfid       0 :type u8)
  (afi         0 :type u8)
  (block-count 64 :type u8)                  ; number of 4-byte blocks (24, 28, or 64)
  (uid         (make-array 8 :element-type 'u8 :initial-element 0) :type (simple-array u8 (8)))
  (blocks      (make-array 256 :element-type 'u8 :initial-element 0) :type (simple-array u8 (256)))
  (locked      (make-array 64 :element-type 'u8 :initial-element 0) :type (simple-array u8 (64)))
  ;; I2C packet staging buffers
  (cmd-buf     (make-array 64 :element-type 'u8 :initial-element 0) :type (simple-array u8 (64)))
  (cmd-len     0 :type u8)
  (resp-buf    (make-array 272 :element-type 'u8 :initial-element 0) :type (simple-array u8 (272)))
  (resp-len    0 :type u16)
  (resp-pos    0 :type u16)
  (cmd-count   0 :type u64))

(declaim (type hs-rfid *rfid*))
(defparameter *rfid* (make-hs-rfid))

(defun rfid-reset (r)
  (declare (type hs-rfid r))
  (setf (rfid-quiet r)    0
        (rfid-selected r) 0
        (rfid-cmd-len r)  0
        (rfid-resp-len r) 0
        (rfid-resp-pos r) 0
        (rfid-cmd-count r) 0)
  (dotimes (i 64) (setf (aref (rfid-cmd-buf r) i) 0))
  (dotimes (i 272) (setf (aref (rfid-resp-buf r) i) 0))
  nil)

(defun rfid-set-default-uid (r)
  "Populate a default TI Tag-it HF-I ISO-15693 8-byte UID (MSB 0xE0, mfr 0x07)."
  (declare (type hs-rfid r))
  (setf (aref (rfid-uid r) 0) #x01
        (aref (rfid-uid r) 1) #x00
        (aref (rfid-uid r) 2) #x00
        (aref (rfid-uid r) 3) #x00
        (aref (rfid-uid r) 4) #x00
        (aref (rfid-uid r) 5) #x00
        (aref (rfid-uid r) 6) #x07           ; Texas Instruments Tag-it HF-I [MAME]
        (aref (rfid-uid r) 7) #xE0)          ; ISO/IEC 15693 prefix
  nil)

(defun rfid-crc16-byte (crc octet)
  "Update the uninverted ISO/IEC 15693 CRC with one byte."
  (declare (type u16 crc) (type u8 octet))
  (setq crc (logxor crc octet))
  (dotimes (b 8)
    (if (logbitp 0 crc)
        (setq crc (logxor (ash crc -1) #x8408))
        (setq crc (ash crc -1))))
  crc)

(defun rfid-crc16 (buf len)
  "Compute final inverted ISO/IEC 15693 CRC-16 over LEN bytes of BUF."
  (declare (type (simple-array u8 (272)) buf) (type u32 len))
  (let ((crc #xFFFF))
    (declare (type u16 crc))
    (dotimes (i len) (setq crc (rfid-crc16-byte crc (aref buf i))))
    (logand (lognot crc) #xFFFF)))

(defun rfid-crc-ok-p (buf len)
  "Return 1 when BUF[0..LEN-1] (including 2-byte trailing CRC) has valid ISO-15693 CRC."
  (declare (type (simple-array u8 (64)) buf) (type u32 len))
  (let ((crc #xFFFF))
    (declare (type u16 crc))
    (dotimes (i len) (setq crc (rfid-crc16-byte crc (aref buf i))))
    (if (and (>= len 3) (= crc +rfid-crc-ok+)) 1 0)))

(defun rfid-resp-clear (r)
  (declare (type hs-rfid r))
  (setf (rfid-resp-len r) 0
        (rfid-resp-pos r) 0)
  nil)

(defun rfid-resp-put (r byte)
  (declare (type hs-rfid r) (type u8 byte))
  (let ((n (rfid-resp-len r)))
    (declare (type u16 n))
    (when (< n 270)
      (setf (aref (rfid-resp-buf r) n) byte
            (rfid-resp-len r) (+ n 1))))
  nil)

(defun rfid-resp-finish (r)
  "Append 2-byte ISO/IEC 15693 CRC-16 (LSB first) to response buffer."
  (declare (type hs-rfid r))
  (let* ((n (rfid-resp-len r))
         (crc (rfid-crc16 (rfid-resp-buf r) n)))
    (declare (type u16 n crc))
    (rfid-resp-put r (logand crc #xFF))
    (rfid-resp-put r (ldb (byte 8 8) crc)))
  nil)

(defun rfid-resp-err (r code)
  (declare (type hs-rfid r) (type u8 code))
  (rfid-resp-clear r)
  (rfid-resp-put r #x01)                     ; error flag bit 0
  (rfid-resp-put r code)
  (rfid-resp-finish r)
  nil)

(defun rfid-uid-match-p (r off)
  "Check if 8-byte UID in cmd-buf at OFF matches card UID."
  (declare (type hs-rfid r) (type u32 off))
  (dotimes (i 8 1)
    (when (/= (aref (rfid-cmd-buf r) (+ off i)) (aref (rfid-uid r) i))
      (return 0))))

(defun rfid-exec-cmd (r)
  "Parse and execute one ISO/IEC 15693 request frame in (rfid-cmd-buf r)."
  (declare (type hs-rfid r))
  (rfid-resp-clear r)
  (let ((len (rfid-cmd-len r)))
    (declare (type u8 len))
    (when (or (= (rfid-present r) 0) (< len 2))
      (return-from rfid-exec-cmd nil))
    (let* ((flags (aref (rfid-cmd-buf r) 0))
           (cmd   (aref (rfid-cmd-buf r) 1))
           (addr-p (if (logbitp 5 flags) 1 0))
           (param-off (if (= addr-p 1) 10 2)))
      (declare (type u8 flags cmd addr-p param-off))
      (when (and (= addr-p 1) (or (< len 10) (= (rfid-uid-match-p r 2) 0)))
        (return-from rfid-exec-cmd nil))
      (setf (rfid-cmd-count r) (wrap 64 (+ (rfid-cmd-count r) 1)))
      (case cmd
        ;; 0x01 INVENTORY
        (#x01
         (when (= (rfid-quiet r) 0)
           (rfid-resp-put r #x00)
           (rfid-resp-put r (rfid-dsfid r))
           (dotimes (i 8) (rfid-resp-put r (aref (rfid-uid r) i)))
           (rfid-resp-finish r)))
        ;; 0x02 STAY_QUIET (no response)
        (#x02
         (setf (rfid-quiet r) 1))
        ;; 0x20 READ_SINGLE_BLOCK
        (#x20
         (if (< len (+ param-off 1))
             (rfid-resp-err r #x02)
             (let ((blk (aref (rfid-cmd-buf r) param-off)))
               (declare (type u8 blk))
               (if (>= blk (rfid-block-count r))
                   (rfid-resp-err r #x10)
                   (progn
                     (rfid-resp-put r #x00)
                     (dotimes (b 4)
                       (rfid-resp-put r (aref (rfid-blocks r) (+ (* blk 4) b))))
                     (rfid-resp-finish r))))))
        ;; 0x21 WRITE_SINGLE_BLOCK
        (#x21
         (if (< len (+ param-off 5))
             (rfid-resp-err r #x02)
             (let ((blk (aref (rfid-cmd-buf r) param-off)))
               (declare (type u8 blk))
               (cond
                 ((>= blk (rfid-block-count r)) (rfid-resp-err r #x10))
                 ((/= (aref (rfid-locked r) blk) 0) (rfid-resp-err r #x12))
                 (t
                  (dotimes (b 4)
                    (setf (aref (rfid-blocks r) (+ (* blk 4) b))
                          (aref (rfid-cmd-buf r) (+ param-off 1 b))))
                  (rfid-resp-put r #x00)
                  (rfid-resp-finish r))))))
        ;; 0x22 LOCK_BLOCK
        (#x22
         (if (< len (+ param-off 1))
             (rfid-resp-err r #x02)
             (let ((blk (aref (rfid-cmd-buf r) param-off)))
               (declare (type u8 blk))
               (if (>= blk (rfid-block-count r))
                   (rfid-resp-err r #x10)
                   (progn
                     (setf (aref (rfid-locked r) blk) 1)
                     (rfid-resp-put r #x00)
                     (rfid-resp-finish r))))))
        ;; 0x23 READ_MULTIPLE_BLOCKS
        (#x23
         (if (< len (+ param-off 2))
             (rfid-resp-err r #x02)
             (let* ((first-blk (aref (rfid-cmd-buf r) param-off))
                    (cnt (+ (aref (rfid-cmd-buf r) (+ param-off 1)) 1)))
               (declare (type u32 first-blk cnt))
               (if (> (+ first-blk cnt) (rfid-block-count r))
                   (rfid-resp-err r #x10)
                   (progn
                     (rfid-resp-put r #x00)
                     (dotimes (k cnt)
                       (let ((blk (+ first-blk k)))
                         (declare (type u32 blk))
                         (dotimes (b 4)
                           (rfid-resp-put r (aref (rfid-blocks r) (+ (* blk 4) b))))))
                     (rfid-resp-finish r))))))
        ;; 0x25 SELECT
        (#x25
         (setf (rfid-selected r) 1)
         (rfid-resp-put r #x00)
         (rfid-resp-finish r))
        ;; 0x26 RESET_TO_READY
        (#x26
         (setf (rfid-quiet r) 0 (rfid-selected r) 0)
         (rfid-resp-put r #x00)
         (rfid-resp-finish r))
        ;; 0x2B GET_SYSTEM_INFORMATION
        (#x2B
         (rfid-resp-put r #x00)
         (rfid-resp-put r #x0F)              ; DSFID, AFI, VICC memory size, IC ref present
         (dotimes (i 8) (rfid-resp-put r (aref (rfid-uid r) i)))
         (rfid-resp-put r (rfid-dsfid r))
         (rfid-resp-put r (rfid-afi r))
         (rfid-resp-put r (- (rfid-block-count r) 1))
         (rfid-resp-put r 3)                 ; 4 bytes per block (n-1 = 3)
         (rfid-resp-put r #x01)              ; IC reference
         (rfid-resp-finish r))
        ;; 0x2C GET_MULTIPLE_BLOCK_SECURITY_STATUS
        (#x2C
         (if (< len (+ param-off 2))
             (rfid-resp-err r #x02)
             (let* ((first-blk (aref (rfid-cmd-buf r) param-off))
                    (cnt (+ (aref (rfid-cmd-buf r) (+ param-off 1)) 1)))
               (declare (type u32 first-blk cnt))
               (if (> (+ first-blk cnt) (rfid-block-count r))
                   (rfid-resp-err r #x10)
                   (progn
                     (rfid-resp-put r #x00)
                     (dotimes (k cnt)
                       (rfid-resp-put r (aref (rfid-locked r) (+ first-blk k))))
                     (rfid-resp-finish r))))))
        (t
         (rfid-resp-err r #x01)))))
  nil)

(defun rfid-service-i2c (r i2c)
  "Service one pending event on SPG290 I2C master I2C for the RFID reader R."
  (declare (type hs-rfid r) (type spg-i2c i2c))
  (let ((ev (si2c-cmd-event i2c)))
    (declare (type u8 ev))
    (when (/= ev 0)
      (si2c-clear-event i2c)
      (case ev
        ;; 1 = START: if write direction (bit 0 = 0), begin collecting command frame
        (1
         (when (= (logand (si2c-slave-addr i2c) 1) 0)
           (setf (rfid-cmd-len r) 0))
         (si2c-ack i2c 1))
        ;; 2 = TX byte from SPG290 master into RFID command buffer
        (2
         (let ((n (rfid-cmd-len r)))
           (declare (type u8 n))
           (when (< n 64)
             (setf (aref (rfid-cmd-buf r) n) (si2c-tx-byte i2c)
                   (rfid-cmd-len r) (+ n 1))))
         (si2c-ack i2c 1))
        ;; 3 = RX byte from RFID response buffer to SPG290 master
        (3
         (let ((pos (rfid-resp-pos r))
               (len (rfid-resp-len r)))
           (declare (type u16 pos len))
           (if (< pos len)
               (progn
                 (si2c-push-rx i2c (aref (rfid-resp-buf r) pos))
                 (setf (rfid-resp-pos r) (+ pos 1)))
               (si2c-push-rx i2c #xFF))))
        ;; 4 = STOP: execute collected command frame if any bytes were written
        (4
         (when (> (rfid-cmd-len r) 0)
           (rfid-exec-cmd r)
           (setf (rfid-cmd-len r) 0))))))
  nil)

(defun rfid-load-staged (r base len)
  "Load a HyperScan RFID IntelliCard image from staging buffer BASE (LEN bytes).
   Supports 96/112/256-byte raw block dumps and 104/264-byte UID+block dumps."
  (declare (type hs-rfid r) (type u32 base len))
  (rfid-reset r)
  (dotimes (i 256) (setf (aref (rfid-blocks r) i) 0))
  (dotimes (i 64)  (setf (aref (rfid-locked r) i) 0))
  (rfid-set-default-uid r)
  (when (= len 0)
    (setf (rfid-present r) 0)
    (return-from rfid-load-staged fmt-e-format))
  (let ((data-off 0)
        (data-len len))
    (declare (type u32 data-off data-len))
    ;; 104 (8+96) or 264 (8+256) bytes: first 8 bytes carry the ISO-15693 UID
    (when (or (= len 104) (= len 264))
      (dotimes (i 8)
        (setf (aref (rfid-uid r) i) (mem-read 8 (wrap 32 (+ base i)))))
      (setq data-off 8 data-len (- len 8)))
    (let ((n (min data-len 256)))
      (declare (type u32 n))
      (dotimes (i n)
        (setf (aref (rfid-blocks r) i) (mem-read 8 (wrap 32 (+ base data-off i)))))
      (setf (rfid-block-count r) (max 1 (min +rfid-max-blocks+ (ash (+ n 3) -2)))
            (rfid-present r) 1)))
  (say 1 "hyperscan: RFID card loaded (" (udec len) " bytes, "
       (udec (rfid-block-count r)) " blocks)")
  fmt-ok)

(defun rfid-load-file (r path-arg)
  "Load a HyperScan RFID card file from command-line path index PATH-ARG."
  (declare (type hs-rfid r) (type u32 path-arg))
  (arg-file-load (size path-arg +stage-file-buf+ 4 4096) "hyperscan" "the RFID card"
    (rfid-load-staged r +stage-file-buf+ (wrap 32 size))))
