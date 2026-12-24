;;;; gdrom.lisp - Sega Dreamcast GD-ROM ATA/SPI interface (005F7000h) and G1 DMA.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.dreamcast)

;;; ---------------------------------------------------------------------------
;;; State variables
;;; ---------------------------------------------------------------------------

(declaim (type (simple-array u8 (2048)) *gd-pio-buf*))
(defparameter *gd-pio-buf* (make-array 2048 :element-type 'u8 :initial-element 0))

(declaim (type (simple-array u16 (6)) *gd-pkt*))
(defparameter *gd-pkt* (make-array 6 :element-type 'u16 :initial-element 0))

(declaim (type u8 *gd-pkt-pos*))
(defparameter *gd-pkt-pos* 0)

(declaim (type u8 *gd-wait-pkt*))
(defparameter *gd-wait-pkt* 0)

(declaim (type u32 *gd-pio-len*))
(defparameter *gd-pio-len* 0)

(declaim (type u32 *gd-pio-pos*))
(defparameter *gd-pio-pos* 0)

(declaim (type u8 *gd-status*))
(defparameter *gd-status* #x50)

(declaim (type u8 *gd-ireason*))
(defparameter *gd-ireason* 0)

(declaim (type u8 *gd-error*))
(defparameter *gd-error* 0)

(declaim (type u8 *gd-features*))
(defparameter *gd-features* 0)

(declaim (type u8 *gd-sectcnt*))
(defparameter *gd-sectcnt* 0)

(declaim (type u8 *gd-sectnum*))
(defparameter *gd-sectnum* #x11)

(declaim (type u16 *gd-byctl*))
(defparameter *gd-byctl* 0)

(declaim (type u8 *gd-drvsel*))
(defparameter *gd-drvsel* #xA0)

(declaim (type u32 *gd-dma-fad*))
(defparameter *gd-dma-fad* 150)

(declaim (type u32 *gd-dma-secs*))
(defparameter *gd-dma-secs* 0)

;;; ---------------------------------------------------------------------------
;;; gdrom-reset - zero all buffers and state, restore defaults
;;; ---------------------------------------------------------------------------

(defun gdrom-reset ()
  "Reset GD-ROM controller state to power-on defaults."
  (dotimes (i 2048)
    (setf (aref *gd-pio-buf* i) 0))
  (dotimes (i 6)
    (setf (aref *gd-pkt* i) 0))
  (setf *gd-pkt-pos* 0)
  (setf *gd-wait-pkt* 0)
  (setf *gd-pio-len* 0)
  (setf *gd-pio-pos* 0)
  (setf *gd-status* #x50)
  (setf *gd-ireason* 0)
  (setf *gd-error* 0)
  (setf *gd-features* 0)
  (setf *gd-sectcnt* 0)
  (setf *gd-sectnum* #x11)
  (setf *gd-byctl* 0)
  (setf *gd-drvsel* #xA0)
  (setf *gd-dma-fad* 150)
  (setf *gd-dma-secs* 0)
  nil)

;;; ---------------------------------------------------------------------------
;;; gdrom-read-sector - load one 2048-byte sector from disc image into PIO buf
;;; ---------------------------------------------------------------------------

(defun gdrom-read-sector (fad)
  "Read a single GD-ROM sector at FAD into *gd-pio-buf*."
  (declare (type u32 fad))
  (if (= *dc-disc-open* 1)
      (progn
        (dc-disc-read-sector fad *dc-disc-buf*)
        (dotimes (i 2048)
          (setf (aref *gd-pio-buf* i) (mem-read 8 (+ *dc-disc-buf* i)))))
      (let* ((adj-fad (if (>= fad 150) (- fad 150) fad))
             (offset (logand (* adj-fad 2048) #x007FFFFF)))
        (if (< offset *disc-size*)
            (let* ((remaining (- *disc-size* offset))
                   (copy-len (if (< remaining 2048) remaining 2048)))
              (dotimes (i copy-len)
                (setf (aref *gd-pio-buf* i)
                      (mem-read 8 (+ +gd-buf+ offset i))))
              (dotimes (i (- 2048 copy-len))
                (setf (aref *gd-pio-buf* (+ copy-len i)) 0)))
          ;; Offset beyond disc image: zero-fill entire buffer
          (dotimes (i 2048)
            (setf (aref *gd-pio-buf* i) 0)))))
  (setf *gd-sectors-read* (+ *gd-sectors-read* 1))
  nil)

;;; ---------------------------------------------------------------------------
;;; gdrom-start-pio - begin a PIO data transfer of nbytes
;;; ---------------------------------------------------------------------------

(defun gdrom-start-pio (nbytes)
  "Start a GD-ROM PIO transfer of NBYTES bytes."
  (declare (type u32 nbytes))
  (setf *gd-pio-len* nbytes)
  (setf *gd-pio-pos* 0)
  (setf *gd-byctl* nbytes)
  ;; IO=1, CoD=0 -> ireason = 2
  (setf *gd-ireason* 2)
  ;; DRDY | DSC | DRQ = #x50 | #x08 = #x58
  (setf *gd-status* #x58)
  (holly-raise-ext +ist-ext-gdrom+)
  nil)

;;; ---------------------------------------------------------------------------
;;; The SPI commands: a packet of twelve bytes, six words of *gd-pkt*, the first byte the low one of word 0
;;; ---------------------------------------------------------------------------

(defun gd-packet-byte (k)
  "byte K of the packet"
  (declare (type u32 k))
  (ldb (byte 8 (* 8 (logand k 1))) (aref *gd-pkt* (ash k -1))))

(defun gd-spi-done ()
  "a command with no data: DRDY | DSC, the interrupt reason of a completion"
  (setf *gd-status* #x50)
  (setf *gd-ireason* 3)
  (holly-raise-ext +ist-ext-gdrom+)
  nil)

(defcommands gd-spi
  :width 8 :items ((k) (gd-packet-byte k))
  :unknown ((setf *gd-status* #x50)
            (holly-raise-ext +ist-ext-gdrom+))
  :doc "the GD-ROM drive's SPI commands: the packet's bytes, multi-byte fields high byte first")

(definsn gd-spi test-unit "00000000" (:doc "00h TEST_UNIT_READY")
  (gd-spi-done))
(definsn gd-spi request-sense "00010000" (:doc "10h REQUEST_SENSE: ten bytes, PAUSE, GD format, FAD 150")
  (dotimes (i 10)
    (setf (aref *gd-pio-buf* i) 0))
  (setf (aref *gd-pio-buf* 0) #x01)
  (setf (aref *gd-pio-buf* 1) #x10)
  (setf (aref *gd-pio-buf* 2) #x00)
  (setf (aref *gd-pio-buf* 3) #x00)
  (setf (aref *gd-pio-buf* 4) #x96)
  (gdrom-start-pio 10))
(definsn gd-spi request-mode "00010001" (:doc "11h REQUEST_MODE: a 32-byte mode page, the version string at 10h")
  (dotimes (i 32)
    (setf (aref *gd-pio-buf* i) 0))
  (setf (aref *gd-pio-buf* 16) 83 (aref *gd-pio-buf* 17) 69
        (aref *gd-pio-buf* 18) 71 (aref *gd-pio-buf* 19) 65
        (aref *gd-pio-buf* 20) 32 (aref *gd-pio-buf* 21) 71
        (aref *gd-pio-buf* 22) 68 (aref *gd-pio-buf* 23) 45)
  (gdrom-start-pio 32))
(definsn gd-spi set-mode "00010010" (:doc "12h SET_MODE: the parameters are taken and the command completes")
  (gd-spi-done))
(definsn gd-spi get-toc "00010100 ------- select:1" (:doc "14h GET_TOC: the 408-byte table of contents")
  (if (= *dc-disc-open* 1)
      (progn
        (dc-disc-fill-toc select *dc-disc-buf*)
        (dotimes (i 408)
          (setf (aref *gd-pio-buf* i) (mem-read 8 (+ *dc-disc-buf* i)))))
      (progn
        (dotimes (i 408)
          (setf (aref *gd-pio-buf* i) 0))
        ;; track 1 at offset 0: start FAD = 150 (#x96), ctrl 4, track 1
        (setf (aref *gd-pio-buf* 0) #x96)
        (setf (aref *gd-pio-buf* 1) #x00)
        (setf (aref *gd-pio-buf* 2) #x01)
        (setf (aref *gd-pio-buf* 3) #x41)
        ;; the lead-out entry at offset 99*4 = 396
        (setf (aref *gd-pio-buf* (+ (* 99 4) 0)) #x96)
        (setf (aref *gd-pio-buf* (+ (* 99 4) 1)) #x00)
        (setf (aref *gd-pio-buf* (+ (* 99 4) 2)) #x01)
        (setf (aref *gd-pio-buf* (+ (* 99 4) 3)) #x41)
        ;; first and last session at offset 99*4+4 = 400
        (setf (aref *gd-pio-buf* (+ (* 99 4) 4)) #x00)
        (setf (aref *gd-pio-buf* (+ (* 99 4) 5)) #x00)
        (setf (aref *gd-pio-buf* (+ (* 99 4) 6)) #x01)
        (setf (aref *gd-pio-buf* (+ (* 99 4) 7)) #x01)))
  (gdrom-start-pio 408))
(definsn gd-spi get-session "00010101 -------- session:8" (:doc "15h GET_SES: six bytes of session SESSION (0: the disc)")
  (let* ((fad (cond ((= session 0) *dc-disc-end*)
                    ((= session 1) 150)
                    (t (aref *dc-tr-fad* (max 1 *dc-disc-hd-start*)))))
         (tr (cond ((= session 0) 2)
                   ((= session 1) 1)
                   (t (max 1 *dc-disc-hd-start*)))))
    (declare (type u32 fad tr))
    (setf (aref *gd-pio-buf* 0) #x02
          (aref *gd-pio-buf* 1) 0
          (aref *gd-pio-buf* 2) (wrap 8 tr)
          (aref *gd-pio-buf* 3) (ldb (byte 8 16) fad)
          (aref *gd-pio-buf* 4) (ldb (byte 8 8) fad)
          (aref *gd-pio-buf* 5) (ldb (byte 8 0) fad)))
  (gdrom-start-pio 6))
(definsn gd-spi cd-play "00100000 parameter:8 start:24 ---------------- ---- repeat:4 end:24 --------"
  (:doc "20h CD_PLAY: CDDA from START to END, REPEAT times")
  (setq *cdda-start* start *cdda-fad* start
        *cdda-end* (if (> end start) end *dc-disc-end*)
        *cdda-repeat* repeat
        *cdda-pos* 588
        *cdda-playing* (if (= *dc-disc-open* 1) 1 0))
  (gd-spi-done))
(definsn gd-spi cd-seek "00100001 ---- type:4" (:doc "21h CD_SEEK: 3 pauses, 4 goes on, the others stop")
  (cond ((= type 3) (setq *cdda-playing* 2))
        ((= type 4) (when (= *cdda-playing* 2) (setq *cdda-playing* 1)))
        (t (setq *cdda-playing* 0 *cdda-pos* 588)))
  (gd-spi-done))
(definsn gd-spi cd-read "00110000 parameter:8 fad:24 ------------------------ length:24 --------"
  (:doc "30h CD_READ: LENGTH sectors from FAD, by G1 DMA when the Features register's bit 0 is set, else PIO")
  (setf *gd-dma-fad* fad)
  ;; at least one sector
  (setf *gd-dma-secs* (if (< length 1) 1 length))
  (if (= (logand *gd-features* 1) 1)
      (progn
        (setf *gd-status* #x50)
        (holly-raise-ext +ist-ext-gdrom+))
      (progn
        (gdrom-read-sector fad)
        (gdrom-start-pio 2048))))
(definsn gd-spi get-scd "01000000" (:doc "40h GET_SCD: the 14 bytes of the subchannel Q audio status")
  (dotimes (i 14) (setf (aref *gd-pio-buf* i) 0))
  (setf (aref *gd-pio-buf* 1) (case *cdda-playing* (1 #x11) (2 #x12) (3 #x13) (t #x15))
        (aref *gd-pio-buf* 4) #x01
        (aref *gd-pio-buf* 5) (wrap 8 (max 1 (dc-disc-track-of *cdda-fad*)))
        (aref *gd-pio-buf* 6) 1
        (aref *gd-pio-buf* 8) (ldb (byte 8 16) *cdda-fad*)
        (aref *gd-pio-buf* 9) (ldb (byte 8 8) *cdda-fad*)
        (aref *gd-pio-buf* 10) (ldb (byte 8 0) *cdda-fad*))
  (gdrom-start-pio 14))
(definsn gd-spi check "0111000 -" (:doc "70h, 71h: Sega check commands, taken")
  (gd-spi-done))
(define-commands gd-spi :run gd-spi-command)

;;; ---------------------------------------------------------------------------
;;; The ATA commands, a write of the Command register
;;; ---------------------------------------------------------------------------

(defun gd-ata-done ()
  (setf *gd-status* #x50)
  (setf *gd-ireason* 3)
  (holly-raise-ext +ist-ext-gdrom+))

(defcommands gd-ata
  :width 8
  :unknown ((setf *gd-status* #x50)
            (holly-raise-ext +ist-ext-gdrom+))
  :doc "the ATA commands that the drive takes")

(definsn gd-ata packet "10100000" (:doc "A0h PACKET: the twelve bytes of an SPI command follow on the data port")
  (setf *gd-wait-pkt* 1)
  (setf *gd-pkt-pos* 0)
  (setf *gd-status* #x58)       ; DRDY | DSC | DRQ
  (setf *gd-ireason* 1))        ; CoD=1, IO=0
(definsn gd-ata device-reset "00001000" (:doc "08h DEVICE RESET") (gd-ata-done))
(definsn gd-ata set-features "11101111" (:doc "EFh SET FEATURES") (gd-ata-done))
(definsn gd-ata identify-device "11101100" (:doc "ECh IDENTIFY DEVICE") (gd-ata-done))
(define-commands gd-ata :run gd-ata-command)

;;; ---------------------------------------------------------------------------
;;; gdrom-dma-start - G1 DMA transfer from GD-ROM buffer to Main RAM
;;; ---------------------------------------------------------------------------

(defun gdrom-dma-start ()
  "Perform GD-ROM G1 DMA transfer when *sb-gden* is active."
  (if (= *sb-gden* 1)
      (let* ((raw-len *sb-gdlen*)
             (len (logand raw-len #x00FFFFE0))
             (dst-off (logand *sb-gdstar* #x00FFFFFF))
             (dst-addr (+ +ram+ dst-off)))
        (declare (type u32 raw-len len dst-off dst-addr))
        (if (= *dc-disc-open* 1)
            (let ((secs (floor (+ len 2047) 2048))
                  (done 0))
              (declare (type u32 secs done))
              (dotimes (s secs)
                (dc-disc-read-sector (+ *gd-dma-fad* s) *dc-disc-buf*)
                (let ((take (min 2048 (- len done))))
                  (declare (type u32 take))
                  (dc-note-ram-range (logand (+ dst-off done) #x00FFFFFF) take)
                  (guest-move (+ +ram+ (logand (+ dst-off done) #x00FFFFFF)) *dc-disc-buf* take)
                  (setq done (+ done take)))))
            (let* ((adj-fad (if (>= *gd-dma-fad* 150) (- *gd-dma-fad* 150) *gd-dma-fad*))
                   (src-offset (logand (* adj-fad 2048) #x007FFFFF)))
              (declare (type u32 adj-fad src-offset))
              (dotimes (i len)
                (let* ((cur-src (logand (+ src-offset i) (- +gd-buf-size+ 1))))
                  (mem-write 8 (+ dst-addr i)
                             (mem-read 8 (+ +gd-buf+ cur-src)))))))
        (let ((sectors (ash len -11)))
          (declare (type u32 sectors))
          (setf *gd-sectors-read*
                (+ *gd-sectors-read* (if (< sectors 1) 1 sectors))))
        (setf *sb-gdst* 0)
        (setf *gd-status* #x50)
        (holly-raise-nrm +ist-gdrom-dma+))
      nil))

(defun gdrom-read32 (pa)
  "Read a 32-bit value from GD-ROM registers at physical address PA."
  (declare (type u32 pa))
  (let ((reg (logand pa #xFF)))
    (declare (type u32 reg))
    (cond
      ;; Status register at offset #x18
      ((= reg #x18)
       *gd-status*)

      ;; Data port at offset #x80 - pop 16-bit LE word from PIO buffer
      ((= reg #x80)
       (let* ((pos *gd-pio-pos*)
              (lo-byte (if (< pos 2048) (aref *gd-pio-buf* pos) 0))
              (hi-byte (if (and (< (+ pos 1) *gd-pio-len*) (< (+ pos 1) 2048))
                           (aref *gd-pio-buf* (+ pos 1))
                           0)))
         (declare (type u32 pos) (type u8 lo-byte hi-byte))
         ;; Advance position by 2
         (setf *gd-pio-pos* (+ pos 2))
         ;; If we've consumed all data, signal completion
         (if (>= *gd-pio-pos* *gd-pio-len*)
             (progn
               (setf *gd-status* #x50)
               (setf *gd-ireason* 3)
               (holly-raise-ext +ist-ext-gdrom+)))
         ;; Return 16-bit LE word
         (logior lo-byte (ash hi-byte 8))))

      ;; Error register at #x84
      ((= reg #x84)
       *gd-error*)

      ;; Interrupt reason at #x88
      ((= reg #x88)
       *gd-ireason*)

      ;; Sector number at #x8C
      ((= reg #x8C)
       *gd-sectnum*)

      ;; BYCTL low byte at #x90
      ((= reg #x90)
       (logand *gd-byctl* #xFF))

      ;; BYCTL high byte at #x94
      ((= reg #x94)
       (logand (ash *gd-byctl* -8) #xFF))

      ;; Drive selector at #x98
      ((= reg #x98)
       *gd-drvsel*)

      ;; Command/status read at #x9C - clear interrupt and return status
      ((= reg #x9C)
       (progn
         (holly-clear-ext +ist-ext-gdrom+)
         *gd-status*))

      ;; Default: return 0
      (t 0))))

;;; ---------------------------------------------------------------------------
;;; gdrom-write32 - handle 32-bit writes to GD-ROM register space
;;; ---------------------------------------------------------------------------

(defun gdrom-write32 (pa v)
  "Write a 32-bit value V to GD-ROM registers at physical address PA."
  (declare (type u32 pa v))
  (let ((reg (logand pa #xFF)))
    (declare (type u32 reg))
    (cond
      ;; Device control at offset #x18 - bit 2 = SRST
      ((= reg #x18)
       (if (logbitp 2 v)
           (gdrom-reset))
       nil)

      ;; Data port write at #x80 - assemble SPI packet words
      ((= reg #x80)
       (if (= *gd-wait-pkt* 1)
           (let ((pos *gd-pkt-pos*))
             ;; Store 16-bit LE word into packet array
             (setf (aref *gd-pkt* pos) (logand v #xFFFF))
             ;; Increment packet position
             (setf *gd-pkt-pos* (+ pos 1))
             ;; When all 6 words received, execute the SPI command
             (if (= *gd-pkt-pos* 6)
                 (progn
                   (setf *gd-wait-pkt* 0)
                   (gd-spi-command))))
           nil)
       nil)

      ;; Features register at #x84
      ((= reg #x84)
       (setf *gd-features* (logand v #xFF))
       nil)

      ;; Sector count at #x88
      ((= reg #x88)
       (setf *gd-sectcnt* (logand v #xFF))
       nil)

      ;; Sector number at #x8C
      ((= reg #x8C)
       (setf *gd-sectnum* (logand v #xFF))
       nil)

      ;; BYCTL low byte at #x90
      ((= reg #x90)
       (setf *gd-byctl* (logior (logand *gd-byctl* #xFF00) (logand v #xFF)))
       nil)

      ;; BYCTL high byte at #x94
      ((= reg #x94)
       (setf *gd-byctl* (logior (logand *gd-byctl* #x00FF)
                                (ash (logand v #xFF) 8)))
       nil)

      ;; Drive selector at #x98
      ((= reg #x98)
       (setf *gd-drvsel* (logand v #xFF))
       nil)

      ;; GD_COMMAND at #x9C - the ATA command
      ((= reg #x9C)
       (gd-ata-command (wrap 8 v))
       nil)

      ;; Default: ignore write
      (t nil))))
