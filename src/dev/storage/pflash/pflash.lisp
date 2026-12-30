;;;; pflash.lisp - a CFI parallel flash with the Intel command set: read array, status, CFI query, program, write to buffer, block erase.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Modelled on QEMU's hw/block/pflash_cfi01.c ([QEMU-PFLASH]). By default, a
;;;; flash has 4 KiB blocks and an 8-bit bank (the PC's OVMF variable store,
;;;; hw/i386/pc_sysfw.c); PFLASH-CONFIGURE sets another sector size, bank width
;;;; and device width (such as 256 KiB sectors, a 32-bit bank of two 16-bit
;;;; devices on QEMU's virt boards). Its contents are a block of the staging area
;;;; (PFLASH-ATTACH), which a write changes for the run. A command is a byte
;;;; written anywhere in the flash:
;;;;
;;;;   FFh, 00h, F0h  read array: reads give the contents
;;;;   70h            read status: reads give the status register (bit 7
;;;;                  ready, 5 an erase failed, 4 a program failed)
;;;;   50h            clear the status, then read array
;;;;   10h, 40h       program: the next write stores its value
;;;;   E8h            write to buffer: word/byte count N - 1, N data writes,
;;;;                  D0h confirms and commits (FFh or another byte aborts)
;;;;   20h, 28h       block erase: the block is all ones at once; D0h
;;;;                  confirms, FFh goes back to read array
;;;;   60h            block lock or unlock: D0h, 01h confirm (no block is
;;;;                  locked)
;;;;   90h            the device ID: reads give 0
;;;;   98h            the CFI query: reads give the geometry and capabilities
;;;;                  table replicated across the bank's devices
;;;;
;;;; After a command other than read array or ID/query, reads give the status
;;;; replicated per device width (or twice in 32 bits when device width is 0).
;;;; A read-only flash fails programs, buffer writes and erases in the status.

(in-package :dev.storage.pflash)

(defconstant +default-block+ 4096)
(defconstant +buf-max+ 2048)
(defconstant +rf-buffer+ 0)
(defconstant +rf-sequence+ 1)

(defstruct (pflash (:include dev) (:conc-name pflash-))
  (ea 0 :type u32)            ; the contents: the staging area's
  (size 0 :type u32)
  (sector-size +default-block+ :type u32)
  (bank-width 1 :type u8)     ; bus bank width in bytes (1, 2, 4)
  (device-width 0 :type u8)   ; chip width in bytes (0 = legacy unspecified, 1, 2, 4)
  (max-device-width 0 :type u8)
  (ro 0 :type u8)
  (cmd 0 :type u8)            ; 0 read array
  (wcycle 0 :type u32)
  (status #x80 :type u8)
  (writes 0 :type u32)        ; the bytes programmed and blocks erased (the machine's log)
  (buf-left 0 :type u32)      ; N - 1 count for write-to-buffer (E8h)
  (buf-base 0 :type u32)      ; aligned write-buffer base offset
  (buf-bytes 0 :type u32)     ; bytes staged in the active write buffer
  (buf-active 0 :type u8)
  (buf (make-array +buf-max+ :element-type 'u8 :initial-element 0)
   :type (simple-array u8 (2048))))

(defun pflash-attach (f ea size ro)
  "F's contents the SIZE bytes at EA of the staging area, read only when RO is 1"
  (declare (type pflash f) (type u32 ea size) (type u8 ro))
  (setf (pflash-ea f) ea (pflash-size f) size (pflash-ro f) ro)
  nil)

(defun pflash-configure (f sector-size bank-width device-width)
  "Configure F's erase SECTOR-SIZE (bytes), BANK-WIDTH (1, 2, 4 bytes) and DEVICE-WIDTH (0, 1, 2, 4 bytes)"
  (declare (type pflash f) (type u32 sector-size) (type u8 bank-width device-width))
  (let* ((bw (if (or (= bank-width 1) (= bank-width 2) (= bank-width 4)) bank-width 1))
         (dw (if (and (or (= device-width 0) (= device-width 1) (= device-width 2) (= device-width 4))
                      (<= device-width bw))
                 device-width
                 0)))
    (declare (type u8 bw dw))
    (setf (pflash-sector-size f) (if (= sector-size 0) +default-block+ sector-size)
          (pflash-bank-width f) bw
          (pflash-device-width f) dw
          (pflash-max-device-width f) dw))
  nil)

(defun pflash-reset (f)
  (declare (type pflash f))
  (setf (pflash-cmd f) 0 (pflash-wcycle f) 0 (pflash-status f) #x80
        (pflash-buf-left f) 0 (pflash-buf-base f) 0 (pflash-buf-bytes f) 0 (pflash-buf-active f) 0)
  nil)

(defun pflash-array-p (f)
  "reads give the contents (a machine may read them itself)"
  (declare (type pflash f))
  (= (pflash-cmd f) 0))

(defun read-array (f)
  (declare (type pflash f))
  (setf (pflash-cmd f) 0 (pflash-wcycle f) 0
        (pflash-buf-left f) 0 (pflash-buf-base f) 0 (pflash-buf-bytes f) 0 (pflash-buf-active f) 0)
  nil)

(defun ctz32-pos (x)
  "trailing zero bits of positive u32 X (0 when 0)"
  (declare (type u32 x))
  (if (= x 0) 0 (ctz 32 x)))

(defun writeblock-log2 (f)
  "log2 of F's maximum write-buffer size in bytes (8 for 8-bit bank, 11 for wider banks)"
  (declare (type pflash f))
  (if (= (pflash-bank-width f) 1) 8 11))

(defun writeblock-size (f)
  (declare (type pflash f))
  (ash 1 (writeblock-log2 f)))

(defun replicate-width (val unit-bytes total-bytes)
  "replicate the low UNIT-BYTES bytes of VAL across TOTAL-BYTES (1, 2, 4)"
  (declare (type u32 val) (type u8 unit-bytes total-bytes))
  (let* ((u (if (= unit-bytes 0) 1 unit-bytes))
         (mask (if (>= u 4) #xFFFFFFFF (- (ash 1 (* 8 u)) 1)))
         (unit-val (logand val mask))
         (res unit-val))
    (declare (type u8 u) (type u32 mask unit-val res))
    (when (< u total-bytes)
      (let ((shift (* 8 u)))
        (declare (type u8 shift))
        (loop while (<= (+ shift (* 8 u)) (* 8 total-bytes)) do
          (setq res (logior res (ash unit-val shift)))
          (setq shift (+ shift (* 8 u))))))
    res))

(defun cfi-byte (f boff)
  "byte BOFF of F's Intel CFI query table"
  (declare (type pflash f) (type u32 boff))
  (let* ((dw (pflash-device-width f))
         (bw (pflash-bank-width f))
         (ndev (if (and (/= dw 0) (<= dw bw)) (floor bw dw) 1))
         (ss (pflash-sector-size f))
         (sz (pflash-size f))
         (blocks (max 1 (floor sz ss)))
         (sec-per-dev (max 1 (floor ss ndev)))
         (dev-len (* sec-per-dev blocks))
         (bminus1 (- blocks 1)))
    (declare (type u8 dw bw) (type u32 ndev ss sz blocks sec-per-dev dev-len bminus1))
    (case boff
      (#x10 #x51) (#x11 #x52) (#x12 #x59)        ; "QRY"
      (#x13 #x01) (#x14 #x00)                    ; Intel/Sharp command set (0001h)
      (#x15 #x31) (#x16 #x00)                    ; primary extended table at 0031h
      (#x17 #x00) (#x18 #x00) (#x19 #x00) (#x1A #x00)
      (#x1B #x45) (#x1C #x55)                    ; Vcc min 4.5V, max 5.5V
      (#x1D #x00) (#x1E #x00)                    ; Vpp none
      (#x1F #x07) (#x20 #x07) (#x21 #x0A) (#x22 #x00)
      (#x23 #x04) (#x24 #x04) (#x25 #x04) (#x26 #x00)
      (#x27 (if (<= dev-len 1) 0 (- 32 (clz 32 (- dev-len 1))))) ; device size = 2^N bytes
      (#x28 #x02) (#x29 #x00)                    ; x8/x16 interface
      (#x2A (let ((wlog (writeblock-log2 f))
                  (dlog (ctz32-pos ndev)))
              (declare (type u32 wlog dlog))
              (if (> wlog dlog) (- wlog dlog) 0))) ; max multi-byte write per device = 2^N bytes
      (#x2B #x00)
      (#x2C #x01)                                ; 1 erase block region
      (#x2D (logand bminus1 #xFF))
      (#x2E (logand (ash bminus1 -8) #xFF))
      (#x2F (logand (ash sec-per-dev -8) #xFF))
      (#x30 (logand (ash sec-per-dev -16) #xFF))
      (#x31 #x50) (#x32 #x52) (#x33 #x49)        ; "PRI"
      (#x34 #x31) (#x35 #x30)                    ; "10"
      (#x3F #x01)
      (t 0))))

(defun cfi-read (f off size)
  "CFI query response at OFF for SIZE bytes"
  (declare (type pflash f) (type u32 off size))
  (let* ((bw (pflash-bank-width f))
         (dw (pflash-device-width f))
         (mdw (if (/= (pflash-max-device-width f) 0) (max (pflash-max-device-width f) dw) dw))
         (bw-shift (ctz32-pos bw)))
    (declare (type u8 bw dw mdw) (type u32 bw-shift))
    (if (= dw 0)
        (let ((boff (ash (logand off #xFF) (- bw-shift))))
          (declare (type u32 boff))
          (if (< boff #x40) (cfi-byte f boff) 0))
        (let* ((shift (+ bw-shift (ctz32-pos mdw) (- (ctz32-pos dw))))
               (boff (ash off (- shift))))
          (declare (type u32 shift boff))
          (if (>= boff #x40)
              0
              (let* ((b (cfi-byte f boff))
                     (resp (if (/= dw mdw) (replicate-width b 1 mdw) b))
                     (bank-val (if (< dw bw) (replicate-width resp dw bw) resp))
                     (lane (* 8 (logand off (- bw 1))))
                     (mask (if (>= size 4) #xFFFFFFFF (- (ash 1 (* 8 size)) 1))))
                (declare (type u32 b resp bank-val lane mask))
                (logand (ash bank-val (- lane)) mask)))))))

(defun status-read (f size)
  "status byte replicated across the bank's devices"
  (declare (type pflash f) (type u32 size))
  (let ((s (pflash-status f))
        (dw (pflash-device-width f))
        (w (min 4 (wrap 8 size))))
    (declare (type u8 s dw w))
    (cond ((and (/= dw 0) (> w dw)) (replicate-width s dw w))
          ((and (= dw 0) (> size 2)) (logior s (ash s 16)))
          (t s))))

(defun pflash-read (f off size)
  "SIZE bytes (1, 2, 4) at offset OFF"
  (declare (type pflash f) (type u32 off size))
  (let ((c (pflash-cmd f)))
    (declare (type u8 c))
    (cond ((= c 0)
           (let ((v 0))
             (declare (type u32 v))
             (dotimes (k size)
               (when (< (+ off k) (pflash-size f))
                 (setq v (logior v (ash (mem-read 8 (+ (pflash-ea f) off k)) (* 8 k))))))
             v))
          ((= c #x90) 0)
          ((= c #x98) (cfi-read f off size))
          (t (status-read f size)))))

(defun program (f off size v)
  (declare (type pflash f) (type u32 off size v))
  (if (= (pflash-ro f) 1)
      (setf (pflash-status f) (logior (pflash-status f) #x10))
      (dotimes (k size)
        (when (< (+ off k) (pflash-size f))
          (mem-write 8 (+ (pflash-ea f) off k) (ldb (byte 8 (* 8 k)) v))
          (setf (pflash-writes f) (+ (pflash-writes f) 1)))))
  (setf (pflash-status f) (logior (pflash-status f) #x80))
  nil)

(defun erase (f off)
  (declare (type pflash f) (type u32 off))
  (if (= (pflash-ro f) 1)
      (setf (pflash-status f) (logior (pflash-status f) #x20))
      (let* ((ss (pflash-sector-size f))
             (b (logand off (wrap 32 (lognot (- ss 1))))))
        (declare (type u32 ss b))
        (when (< b (pflash-size f))
          (dotimes (k ss)
            (when (< (+ b k) (pflash-size f))
              (mem-write 8 (+ (pflash-ea f) b k) #xFF)))
          (setf (pflash-writes f) (+ (pflash-writes f) 1)))))
  (setf (pflash-status f) (logior (pflash-status f) #x80))
  nil)

(defun buf-start (f)
  (declare (type pflash f))
  (setf (pflash-buf-active f) 0
        (pflash-buf-base f) 0
        (pflash-buf-bytes f) 0
        (pflash-buf-left f) 0
        (pflash-status f) (logior (pflash-status f) #x80))
  nil)

(defun buf-count (f v)
  (declare (type pflash f) (type u32 v))
  (let* ((dw (pflash-device-width f))
         (bw (pflash-bank-width f))
         (w (if (/= dw 0) dw bw))
         (mask (if (= w 4) #xFFFFFFFF (- (ash 1 (* 8 w)) 1)))
         (cnt (logand v mask))
         (limit (floor (writeblock-size f) bw)))
    (declare (type u8 dw bw w) (type u32 mask cnt limit))
    (if (< cnt limit)
        (setf (pflash-buf-left f) cnt)
        (progn
          (dev-refuse f +rf-buffer+ "pflash: write-to-buffer count " (hex cnt 4) " exceeds buffer")
          (setf (pflash-status f) (logior (pflash-status f) #x90)
                (pflash-wcycle f) 0
                (pflash-buf-left f) 0
                (pflash-buf-base f) 0
                (pflash-buf-bytes f) 0
                (pflash-buf-active f) 0))))
  nil)

(defun buf-data (f off size v)
  (declare (type pflash f) (type u32 off size v))
  (let ((wb (writeblock-size f)))
    (declare (type u32 wb))
    (if (= (pflash-ro f) 1)
        (setf (pflash-status f) (logior (pflash-status f) #x10))
        (progn
          (when (= (pflash-buf-active f) 0)
            (let ((base (logand off (wrap 32 (lognot (- wb 1))))))
              (declare (type u32 base))
              (setf (pflash-buf-base f) base
                    (pflash-buf-active f) 1)
              (dotimes (k wb)
                (setf (aref (pflash-buf f) k)
                      (if (< (+ base k) (pflash-size f))
                          (mem-read 8 (+ (pflash-ea f) base k))
                          #xFF)))))
          (let ((base (pflash-buf-base f)))
            (declare (type u32 base))
            (if (and (>= off base) (< (- off base) wb) (<= (+ (- off base) size) wb))
                (let ((rel (- off base)))
                  (declare (type u32 rel))
                  (dotimes (k size)
                    (when (< (+ base rel k) (pflash-size f))
                      (setf (aref (pflash-buf f) (+ rel k)) (ldb (byte 8 (* 8 k)) v))
                      (setf (pflash-buf-bytes f) (+ (pflash-buf-bytes f) 1)))))
                (progn
                  (dev-refuse f +rf-buffer+ "pflash: write-to-buffer write at " (hex off 8) " outside buffer")
                  (setf (pflash-status f) (logior (pflash-status f) #x10)))))))
    (setf (pflash-status f) (logior (pflash-status f) #x80)))
  nil)

(defun buf-flush (f)
  (declare (type pflash f))
  (if (= (pflash-ro f) 1)
      (setf (pflash-status f) (logior (pflash-status f) #x10))
      (when (= (pflash-buf-active f) 1)
        (let ((base (pflash-buf-base f))
              (wb (writeblock-size f)))
          (declare (type u32 base wb))
          (dotimes (k wb)
            (when (< (+ base k) (pflash-size f))
              (mem-write 8 (+ (pflash-ea f) base k) (aref (pflash-buf f) k))))
          (setf (pflash-writes f) (+ (pflash-writes f) (pflash-buf-bytes f))))))
  (setf (pflash-buf-active f) 0
        (pflash-buf-bytes f) 0)
  nil)

;; what follows 20h, 28h, 60h and E8h: B is the confirming byte, C the command that waits for it
(defcommands pflash-confirm
  :width 8 :state (pflash f) :with ((c u32) (b u32))
  :unknown ((when (= c #xE8) (setf (pflash-buf-active f) 0 (pflash-buf-bytes f) 0))
            (dev-refuse f +rf-sequence+ "pflash: " (hex b 2) " after " (hex c 2))
            (read-array f))
  :doc "the confirming write of an erase, a lock or a buffer program")
(definsn pflash-confirm confirm-d0 "11010000"
  (when (= c #xE8) (buf-flush f))
  (setf (pflash-wcycle f) 0 (pflash-status f) (logior (pflash-status f) #x80)))
(definsn pflash-confirm confirm-01 "00000001" (:when (= c #x60))
  (setf (pflash-wcycle f) 0 (pflash-status f) (logior (pflash-status f) #x80)))
(definsn pflash-confirm confirm-read-array "11111111"
  (read-array f))
(define-commands pflash-confirm :run pflash-confirm)

;; the commands: B the byte, then, for some, a second write of V, SIZE bytes at OFF
(defcommands pflash-command
  :width 8 :state (pflash f) :with ((off u32) (size u32) (v u32)) :item b
  :step (pflash-wcycle f) :word (pflash-cmd f) :answers u32
  ;; the step is 1 where the byte is a command, more where it is a write that no command waits for
  :unknown ((when (= (pflash-wcycle f) 1)
              (dev-refuse f +rf-sequence+ "pflash: an unknown command " (hex (pflash-cmd f) 2)))
            (read-array f)
            0)
  :doc "the Intel command set")

(definsn pflash-command read-array "11111111" (read-array f) 0)
(definsn pflash-command read-array-00 "00000000" (read-array f) 0)
(definsn pflash-command read-array-f0 "11110000" (read-array f) 0)
(definsn pflash-command clear-status "01010000" (setf (pflash-status f) 0) (read-array f) 0)
(definsn pflash-command read-status "01110000" (setf (pflash-cmd f) #x70) 0)
(definsn pflash-command device-id "10010000" (setf (pflash-cmd f) #x90) 0)
(definsn pflash-command program "00010000"
  (:then ((program f off size v) (setf (pflash-wcycle f) 0) 0))
  0)
(definsn pflash-command program-40 "01000000"
  (:then ((program f off size v) (setf (pflash-wcycle f) 0) 0))
  0)
(definsn pflash-command block-erase "0010-000" (:doc "20h, 28h: the block is all ones at once")
  (:then ((pflash-confirm f (pflash-cmd f) b b) 0))
  (erase f off)
  0)
(definsn pflash-command lock "01100000" (:doc "block lock or unlock")
  (:then ((pflash-confirm f (pflash-cmd f) b b) 0))
  0)
(definsn pflash-command cfi-query "10011000"
  ;; FFh reads the array, anything else stays in the query
  (:then ((if (= b #xFF) (read-array f) (setf (pflash-wcycle f) 1)) 0))
  0)
(definsn pflash-command write-to-buffer "11101000"
  (:doc "E8h: count N - 1, N data writes, D0h confirm")
  (:then ((buf-count f v) 0)
         (:times (+ (pflash-buf-left f) 1) (buf-data f off size v) 0)
         ((pflash-confirm f (pflash-cmd f) b b) 0))
  (buf-start f)
  0)
(define-commands pflash-command :take pflash-command)

(defun pflash-write (f off size v)
  "SIZE bytes (1, 2, 4) written V at offset OFF: a command, or the data a command waits for"
  (declare (type pflash f) (type u32 off size v))
  (pflash-command f off size v (logand v #xFF))
  nil)
