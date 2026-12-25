;;;; simhdisk.lisp - S-100 (88-DCDD/88-HDSK/Tarbell), Intel iSBC 201/202, and DEC RK8E/RF08/RH20 controllers.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Modelled from [SIMH] (AltairZ80/altairz80_dsk.c, altairz80_hdsk.c,
;;;; Intel-Systems/isbc202.c, PDP8/pdp8_rk.c, pdp8_rf.c, PDP10/pdp10_rp.c)
;;;; and MITS / Tarbell / Intel / DEC hardware references *(unverified:
;;;; bit positions checked from memory and SIMH conventions)*.

(in-package :dev.storage.simhdisk)

;; Controller modes
(defconstant +simhdisk-88dcdd+ 0)       ; MITS Altair 88-DCDD 8" floppy
(defconstant +simhdisk-88hdsk+ 1)       ; MITS Altair 88-HDSK hard disk
(defconstant +simhdisk-tarbell+ 2)      ; Tarbell WD1771/1791 S-100 FDC
(defconstant +simhdisk-isbc202+ 3)      ; Intel iSBC 201 / 202 IOPB FDC
(defconstant +simhdisk-rk8e+ 4)         ; DEC PDP-8 RK8E RK05 disk
(defconstant +simhdisk-rf08+ 5)         ; DEC PDP-8 RF08 / DF32 fixed-head
(defconstant +simhdisk-rh20+ 6)         ; DEC PDP-10 RP10 / RH20 Massbus

;; PDP-8 RK8E IOT sub-opcodes (6741..6747 octal)
(defconstant +rk8e-dskp+ 1)             ; Skip on transfer/seek done
(defconstant +rk8e-dclr+ 2)             ; Clear status/controller
(defconstant +rk8e-dlag+ 3)             ; Load disk address & go
(defconstant +rk8e-dlca+ 4)             ; Load current memory address
(defconstant +rk8e-drst+ 5)             ; Read status
(defconstant +rk8e-dldc+ 6)             ; Load command register
(defconstant +rk8e-dman+ 7)             ; Maintenance

;; Staging storage: 32 sectors x 512 bytes = 16384 bytes
(defconstant +sd-sec-bytes+ 512)
(defconstant +sd-slots+ 32)
(defconstant +altair-sec-bytes+ 137)

(defmacro sd-arr (type n init)
  `(make-array ,n :element-type ',type :initial-element ,init))

(defstruct (simhdisk (:include dev))
  ;; Declared 32-bit register backing slots
  (mode 0 :type u32)
  (unit 0 :type u32)
  (cmd 0 :type u32)
  (cyl 0 :type u32)
  (head 0 :type u32)
  (sector 0 :type u32)
  (wc 0 :type u32)
  (dma-addr 0 :type u32)
  (aux 0 :type u32)                     ; IOPB addr / RK8E cmd / RH20 CS2
  (ctrl 1 :type u32)                    ; bit 0: IRQ enable, bit 1: DMA enable
  (buf-idx 0 :type u32)
  ;; Controller status / error / drive state
  (status 0 :type u32)
  (error-reg 0 :type u32)
  (done 0 :type u8)
  (busy 0 :type u8)
  (drq 0 :type u8)
  (head-loaded 0 :type u8)
  (write-en 0 :type u8)
  (wp-mask 0 :type u8)
  ;; Per-sector transfer position (Altair 137B / Tarbell 128-512B)
  (sec-pos 0 :type u32)
  (sec-len 512 :type u32)
  (iopb-lo 0 :type u8)
  (isbc-res-type 0 :type u8)
  (isbc-res-byte 0 :type u8)
  ;; Staging disk storage (32 sectors x 512 bytes = 16384 bytes) + working sector buffer
  (disk-mem (sd-arr u8 16384 0) :type (simple-array u8 (16384)))
  (sec-buf (sd-arr u8 512 0) :type (simple-array u8 (512))))

(defun sd-slot (d)
  (declare (type simhdisk d))
  (let ((lba (+ (* (+ (* (simhdisk-cyl d) 4) (simhdisk-head d)) 32) (simhdisk-sector d))))
    (declare (type u32 lba))
    (logand lba (- +sd-slots+ 1))))

(defun sd-load-sec (d)
  (declare (type simhdisk d))
  (let ((base (* (sd-slot d) +sd-sec-bytes+)))
    (declare (type u32 base))
    (dotimes (i +sd-sec-bytes+)
      (setf (aref (simhdisk-sec-buf d) i) (aref (simhdisk-disk-mem d) (+ base i)))))
  nil)

(defun sd-store-sec (d)
  (declare (type simhdisk d))
  (let ((base (* (sd-slot d) +sd-sec-bytes+)))
    (declare (type u32 base))
    (dotimes (i +sd-sec-bytes+)
      (setf (aref (simhdisk-disk-mem d) (+ base i)) (aref (simhdisk-sec-buf d) i))))
  nil)

(defun sd-raise-done (d)
  (declare (type simhdisk d))
  (setf (simhdisk-busy d) 0 (simhdisk-done d) 1)
  (when (logbitp 0 (simhdisk-ctrl d))
    (setf (dev-irq d) 1))
  nil)

(defun sd-dma-transfer (d write-p nbytes)
  "Transfer NBYTES between SEC-BUF and guest memory at DMA-ADDR when DMA is enabled."
  (declare (type simhdisk d) (type u32 write-p nbytes))
  (let ((n (min nbytes +sd-sec-bytes+))
        (pa (simhdisk-dma-addr d)))
    (declare (type u32 n) (type u64 pa))
    (if (= write-p 0)
        (progn
          (sd-load-sec d)
          (when (logbitp 1 (simhdisk-ctrl d))
            (dotimes (i n) (dev-dma-write8 (+ pa i) (aref (simhdisk-sec-buf d) i)))))
        (progn
          (when (logbitp 1 (simhdisk-ctrl d))
            (dotimes (i n) (setf (aref (simhdisk-sec-buf d) i) (dev-dma-read8 (+ pa i)))))
          (sd-store-sec d))))
  nil)

;;; ---- MITS Altair 88-DCDD (ports 0x08, 0x09, 0x0A -> reg 0, 1, 2) ----------

(defun simhdisk-88dcdd-read (d reg)
  "Read Altair 88-DCDD port REG (0=status, 1=sector pos, 2=data byte)."
  (declare (type simhdisk d) (type u32 reg))
  (let ((r (logand reg 3)))
    (declare (type u32 r))
    (cond
      ((= r 0)
       ;; Active-low status bits: bit 7 NRDA, bit 6 track0, bit 5 IE, bit 2 head-loaded, bit 1 move-head, bit 0 ENWD
       (let ((st #xFF))
         (declare (type u32 st))
         (when (/= (simhdisk-head-loaded d) 0)
           (setq st (logand st #xFB))    ; clear bit 2 (head loaded)
           (setq st (logand st #x7F)))   ; clear bit 7 (read data available)
         (when (= (simhdisk-cyl d) 0)
           (setq st (logand st #xBF)))   ; clear bit 6 (track 0)
         (when (/= (simhdisk-write-en d) 0)
           (setq st (logand st #xFE)))   ; clear bit 0 (enter new write data)
         (setq st (logand st #xFD))      ; clear bit 1 (head movement allowed)
         st))
      ((= r 1)
       ;; Sector register: bits 5:1 = sector (0..31), bit 0 = sector true (0 when at start)
       (logior (ash (logand (simhdisk-sector d) #x1F) 1)
               (if (= (simhdisk-sec-pos d) 0) 0 1)))
      ((= r 2)
       (let* ((pos (simhdisk-sec-pos d))
              (b (if (< pos +altair-sec-bytes+) (aref (simhdisk-sec-buf d) pos) 0)))
         (declare (type u32 pos b))
         (if (< (+ pos 1) +altair-sec-bytes+)
             (setf (simhdisk-sec-pos d) (+ pos 1))
             (progn
               (setf (simhdisk-sec-pos d) 0
                     (simhdisk-sector d) (mod (+ (simhdisk-sector d) 1) 32))
               (sd-load-sec d)))
         b))
      (t #xFF))))

(defun simhdisk-88dcdd-write (d reg val)
  "Write Altair 88-DCDD port REG (0=select drive, 1=control, 2=write data byte)."
  (declare (type simhdisk d) (type u32 reg val))
  (let ((r (logand reg 3))
        (v (logand val #xFF)))
    (declare (type u32 r v))
    (cond
      ((= r 0)
       (setf (simhdisk-unit d) (logand v #x0F)
             (simhdisk-head-loaded d) (if (logbitp 7 v) 0 1)
             (simhdisk-sec-pos d) 0)
       (sd-load-sec d))
      ((= r 1)
       (when (and (logbitp 0 v) (< (simhdisk-cyl d) 76))
         (setf (simhdisk-cyl d) (+ (simhdisk-cyl d) 1)))
       (when (and (logbitp 1 v) (> (simhdisk-cyl d) 0))
         (setf (simhdisk-cyl d) (- (simhdisk-cyl d) 1)))
       (when (logbitp 2 v) (setf (simhdisk-head-loaded d) 1))
       (when (logbitp 3 v) (setf (simhdisk-head-loaded d) 0 (simhdisk-write-en d) 0))
       (when (logbitp 4 v) (setf (simhdisk-ctrl d) (logior (simhdisk-ctrl d) 1)))
       (when (logbitp 5 v) (setf (simhdisk-ctrl d) (logand (simhdisk-ctrl d) #xFFFFFFFE)))
       (when (logbitp 7 v) (setf (simhdisk-write-en d) 1 (simhdisk-sec-pos d) 0))
       (sd-load-sec d))
      ((= r 2)
       (when (/= (simhdisk-write-en d) 0)
         (let ((pos (simhdisk-sec-pos d)))
           (declare (type u32 pos))
           (when (< pos +altair-sec-bytes+)
             (setf (aref (simhdisk-sec-buf d) pos) (wrap 8 v)))
           (if (< (+ pos 1) +altair-sec-bytes+)
               (setf (simhdisk-sec-pos d) (+ pos 1))
               (progn
                 (sd-store-sec d)
                 (setf (simhdisk-sec-pos d) 0
                       (simhdisk-write-en d) 0))))))))
  nil)

;;; ---- Tarbell S-100 FDC (WD1771 / WD1791: reg 0..4) ------------------------

(defun simhdisk-tarbell-read (d reg)
  "Read Tarbell FDC port REG (0=status, 1=track, 2=sector, 3=data, 4=wait/intrq)."
  (declare (type simhdisk d) (type u32 reg))
  (let ((r (logand reg 7)))
    (declare (type u32 r))
    (cond
      ((= r 0)
       (setf (dev-irq d) 0)
       (logand (simhdisk-status d) #xFF))
      ((= r 1) (logand (simhdisk-cyl d) #xFF))
      ((= r 2) (logand (simhdisk-sector d) #xFF))
      ((= r 3)
       (let* ((pos (simhdisk-sec-pos d))
              (b (if (< pos 128) (aref (simhdisk-sec-buf d) pos) 0)))
         (declare (type u32 pos b))
         (if (< (+ pos 1) 128)
             (setf (simhdisk-sec-pos d) (+ pos 1))
             (progn
               (setf (simhdisk-drq d) 0
                     (simhdisk-status d) (logand (simhdisk-status d) #xFC))
               (sd-raise-done d)))
         b))
      ((= r 4)
       ;; Wait port: bit 7 = INTRQ, bit 6 = DRQ
       (logior (if (/= (simhdisk-done d) 0) #x80 0)
               (if (/= (simhdisk-drq d) 0) #x40 0)))
      (t #xFF))))

(defun simhdisk-tarbell-write (d reg val)
  "Write Tarbell FDC port REG (0=command, 1=track, 2=sector, 3=data, 4=ext/drive)."
  (declare (type simhdisk d) (type u32 reg val))
  (let ((r (logand reg 7))
        (v (logand val #xFF)))
    (declare (type u32 r v))
    (cond
      ((= r 0)
       (let ((hi (logand v #xF0)))
         (declare (type u32 hi))
         (setf (simhdisk-cmd d) v (simhdisk-done d) 0)
         (cond
           ((= hi #x00)                 ; Restore (Track 0)
            (setf (simhdisk-cyl d) 0 (simhdisk-status d) #x24) ; head loaded + track0
            (sd-raise-done d))
           ((= hi #x10)                 ; Seek to data register (aux)
            (setf (simhdisk-cyl d) (logand (simhdisk-aux d) #x7F)
                  (simhdisk-status d) (if (= (simhdisk-cyl d) 0) #x24 #x20))
            (sd-raise-done d))
           ((or (= hi #x80) (= hi #x90)) ; Read Sector
            (sd-load-sec d)
            (setf (simhdisk-sec-pos d) 0 (simhdisk-drq d) 1 (simhdisk-status d) #x03))
           ((or (= hi #xA0) (= hi #xB0)) ; Write Sector
            (if (logbitp (logand (simhdisk-unit d) 7) (simhdisk-wp-mask d))
                (progn (setf (simhdisk-status d) #x40) (sd-raise-done d))
                (setf (simhdisk-sec-pos d) 0 (simhdisk-drq d) 1 (simhdisk-status d) #x03)))
           ((= hi #xD0)                 ; Force Interrupt
            (setf (simhdisk-drq d) 0 (simhdisk-status d) 0)
            (sd-raise-done d))
           (t (setf (simhdisk-status d) 0) (sd-raise-done d)))))
      ((= r 1) (setf (simhdisk-cyl d) v))
      ((= r 2) (setf (simhdisk-sector d) v))
      ((= r 3)
       (if (/= (simhdisk-drq d) 0)
           (let ((pos (simhdisk-sec-pos d)))
             (declare (type u32 pos))
             (when (< pos 128) (setf (aref (simhdisk-sec-buf d) pos) (wrap 8 v)))
             (if (< (+ pos 1) 128)
                 (setf (simhdisk-sec-pos d) (+ pos 1))
                 (progn
                   (sd-store-sec d)
                   (setf (simhdisk-drq d) 0 (simhdisk-status d) 0)
                   (sd-raise-done d))))
           (setf (simhdisk-aux d) v)))  ; target track for Seek
      ((= r 4)
       (setf (simhdisk-unit d) (logand (ash v -4) 3)
             (simhdisk-head d) (logand (ash v -6) 1)))))
  nil)

;;; ---- Intel iSBC 201 / 202 Multibus/MDS IOPB Floppy Controller -------------

(defun simhdisk-isbc-read (d reg)
  "Read Intel iSBC 201/202 port REG (0=status, 1=result type, 3=result byte)."
  (declare (type simhdisk d) (type u32 reg))
  (let ((r (logand reg 3)))
    (declare (type u32 r))
    (cond
      ((= r 0) (logior #x01 (if (/= (simhdisk-done d) 0) #x04 0))) ; bit 0 ready, bit 2 int pending
      ((= r 1) (simhdisk-isbc-res-type d))
      ((= r 3) (setf (simhdisk-done d) 0 (dev-irq d) 0) (simhdisk-isbc-res-byte d))
      (t 0))))

(defun simhdisk-isbc-write (d reg val)
  "Write Intel iSBC 201/202 port REG (1=IOPB low, 2=IOPB high -> executes 7-byte IOPB via DMA)."
  (declare (type simhdisk d) (type u32 reg val))
  (let ((r (logand reg 3))
        (v (logand val #xFF)))
    (declare (type u32 r v))
    (cond
      ((= r 1) (setf (simhdisk-iopb-lo d) (wrap 8 v)))
      ((= r 2)
       (let ((iopb (logior (simhdisk-iopb-lo d) (ash v 8))))
         (declare (type u32 iopb))
         (setf (simhdisk-aux d) iopb)
         ;; Read 7-byte IOPB from guest memory if DMA enabled: cw, insn, nsec, trk, sec, buf-lo, buf-hi
         (when (logbitp 1 (simhdisk-ctrl d))
           (let* ((insn (dev-dma-read8 (+ iopb 1)))
                  (nsec (dev-dma-read8 (+ iopb 2)))
                  (trk (dev-dma-read8 (+ iopb 3)))
                  (sec (dev-dma-read8 (+ iopb 4)))
                  (ba (logior (dev-dma-read8 (+ iopb 5)) (ash (dev-dma-read8 (+ iopb 6)) 8)))
                  (op (logand insn #x07)))
             (declare (type u32 insn nsec trk sec ba op))
             (setf (simhdisk-cyl d) trk
                   (simhdisk-sector d) (if (> sec 0) (- sec 1) 0)
                   (simhdisk-dma-addr d) ba
                   (simhdisk-wc d) (* (max 1 nsec) 128))
             (cond ((= op 4) (sd-dma-transfer d 0 128))  ; Read Data
                   ((= op 6) (sd-dma-transfer d 1 128))  ; Write Data
                   ((= op 3) (setf (simhdisk-cyl d) 0))) ; Recalibrate
             (setf (simhdisk-isbc-res-type d) 0 (simhdisk-isbc-res-byte d) 0)))
         (sd-raise-done d)))))
  nil)

;;; ---- DEC PDP-8 RK8E IOT interface -----------------------------------------

(defun simhdisk-rk8e-iot (d subop ac)
  "Execute PDP-8 RK8E IOT (SUBOP 1..7) with 12-bit accumulator AC. Returns 12-bit AC (or 1/0 for DSKP)."
  (declare (type simhdisk d) (type u32 subop ac))
  (let ((a (logand ac #xFFF)))
    (declare (type u32 a))
    (cond
      ((= subop +rk8e-dskp+) (if (/= (simhdisk-done d) 0) 1 0))
      ((= subop +rk8e-dclr+)
       (setf (simhdisk-status d) 0 (simhdisk-done d) 0 (dev-irq d) 0)
       (when (= (logand a 3) 2) (setf (simhdisk-cyl d) 0 (simhdisk-head d) 0 (simhdisk-sector d) 0))
       0)
      ((= subop +rk8e-dlca+) (setf (simhdisk-dma-addr d) a) 0)
      ((= subop +rk8e-dldc+) (setf (simhdisk-aux d) a (simhdisk-done d) 0 (dev-irq d) 0) 0)
      ((= subop +rk8e-drst+) (logand (simhdisk-status d) #xFFF))
      ((= subop +rk8e-dlag+)
       ;; Disk address in A (bits 11:4 cyl, bit 3 surf, bits 3:0 sec) + aux command (bits 11:9)
       (let ((fn (logand (ash (simhdisk-aux d) -9) 7)))
         (declare (type u32 fn))
         (setf (simhdisk-cyl d) (logand (ash a -4) #xFF)
               (simhdisk-sector d) (logand a #x0F)
               (simhdisk-head d) (logand (simhdisk-aux d) 1))
         (cond
           ((or (= fn 0) (= fn 1)) (sd-dma-transfer d 0 512)) ; Read Data / Read All
           ((or (= fn 4) (= fn 5)) (sd-dma-transfer d 1 512)) ; Write Data / Write All
           (t nil))
         (setf (simhdisk-status d) #x800) ; Transfer Done bit 11 (octal 4000)
         (sd-raise-done d))
       0)
      (t a))))

;;; ---- DEC PDP-10 RP10 / RH20 Massbus register interface --------------------

(defun simhdisk-rh20-read (d reg)
  "Read RH20/RP06 Massbus register REG (0=CS1, 1=WC, 2=BA, 3=DA, 4=CS2, 5=DS, 6=ER1, 10=DC, 12=DT)."
  (declare (type simhdisk d) (type u32 reg))
  (let ((r (logand reg #x1F)))
    (declare (type u32 r))
    (cond
      ((= r 0) (logior (if (/= (simhdisk-done d) 0) #x0080 0) (logand (simhdisk-cmd d) #x3F)))
      ((= r 1) (logand (simhdisk-wc d) #xFFFF))
      ((= r 2) (logand (simhdisk-dma-addr d) #xFFFF))
      ((= r 3) (logior (ash (logand (simhdisk-head d) #x1F) 8) (logand (simhdisk-sector d) #x3F)))
      ((= r 4) (logand (simhdisk-aux d) #xFFFF))
      ((= r 5) #x1180)                  ; DS: ATA=0, MOL=1, DPR=1, DRY=1, VV=1
      ((= r 6) (logand (simhdisk-error-reg d) #xFFFF))
      ((= r 10) (logand (simhdisk-cyl d) #x3FF))
      ((= r 12) #x0022)                 ; DT: RP06 drive type
      (t 0))))

(defun simhdisk-rh20-write (d reg val)
  "Write RH20/RP06 Massbus register REG with 16-bit VAL."
  (declare (type simhdisk d) (type u32 reg val))
  (let ((r (logand reg #x1F))
        (v (logand val #xFFFF)))
    (declare (type u32 r v))
    (cond
      ((= r 0)
       (setf (simhdisk-cmd d) v)
       (when (logbitp 0 v)              ; GO bit
         (let ((fn (logand (ash v -1) #x1F)))
           (declare (type u32 fn))
           (cond
             ((= fn #x03) (setf (simhdisk-cyl d) 0 (simhdisk-head d) 0 (simhdisk-sector d) 0)) ; Recal
             ((= fn #x18) (sd-dma-transfer d 1 512)) ; Write Data (061 octal)
             ((= fn #x1C) (sd-dma-transfer d 0 512)) ; Read Data (071 octal)
             (t nil))
           (sd-raise-done d))))
      ((= r 1) (setf (simhdisk-wc d) v))
      ((= r 2) (setf (simhdisk-dma-addr d) v))
      ((= r 3) (setf (simhdisk-head d) (logand (ash v -8) #x1F) (simhdisk-sector d) (logand v #x3F)))
      ((= r 4) (setf (simhdisk-aux d) v (simhdisk-unit d) (logand v 7)))
      ((= r 10) (setf (simhdisk-cyl d) (logand v #x3FF)))))
  nil)

(defun simhdisk-set-mode (d mode)
  (declare (type simhdisk d) (type u32 mode))
  (setf (simhdisk-mode d) (min mode +simhdisk-rh20+))
  nil)

(defun simhdisk-set-wp (d mask)
  (declare (type simhdisk d) (type u32 mask))
  (setf (simhdisk-wp-mask d) (wrap 8 mask))
  nil)

(defun simhdisk-buf-get (d idx)
  (declare (type simhdisk d) (type u32 idx))
  (aref (simhdisk-sec-buf d) (logand idx 511)))

(defun simhdisk-buf-set (d idx v)
  (declare (type simhdisk d) (type u32 idx v))
  (setf (aref (simhdisk-sec-buf d) (logand idx 511)) (wrap 8 v))
  nil)

;;; ---- Unified declared 32-bit register window ------------------------------

(defun sd-exec-unified-cmd (d cmd)
  "Unified command trigger: 1=read sector, 2=write sector, 3=recalibrate, 4=clear done/err."
  (declare (type simhdisk d) (type u32 cmd))
  (let ((c (logand cmd #xFF)))
    (declare (type u32 c))
    (cond
      ((= c 1) (sd-dma-transfer d 0 512) (sd-raise-done d))
      ((= c 2)
       (if (logbitp (logand (simhdisk-unit d) 7) (simhdisk-wp-mask d))
           (setf (simhdisk-error-reg d) 1)
           (progn (sd-dma-transfer d 1 512) (sd-raise-done d))))
      ((= c 3) (setf (simhdisk-cyl d) 0 (simhdisk-head d) 0 (simhdisk-sector d) 0) (sd-raise-done d))
      ((= c 4) (setf (simhdisk-done d) 0 (simhdisk-error-reg d) 0 (dev-irq d) 0))))
  nil)

(defun sd-buf-pop (d)
  (declare (type simhdisk d))
  (let* ((idx (logand (simhdisk-buf-idx d) 511))
         (b (aref (simhdisk-sec-buf d) idx)))
    (declare (type u32 idx b))
    (setf (simhdisk-buf-idx d) (logand (+ idx 1) 511))
    b))

(defun sd-buf-push (d v)
  (declare (type simhdisk d) (type u32 v))
  (let ((idx (logand (simhdisk-buf-idx d) 511)))
    (declare (type u32 idx))
    (setf (aref (simhdisk-sec-buf d) idx) (wrap 8 v)
          (simhdisk-buf-idx d) (logand (+ idx 1) 511)))
  nil)

(defdevice simhdisk :size 64 :width 32 :state (simhdisk d :declared t))

(defdevreg simhdisk mode     #x00 :keep #x07)
(defdevreg simhdisk unit     #x04 :keep #x0F)
(defdevreg simhdisk cmd      #x08 :keep #xFF :write ((sd-exec-unified-cmd d v)))
(defdevreg simhdisk status-r #x0C :access :ro
  :read (logior (simhdisk-done d) (ash (simhdisk-busy d) 1) (ash (simhdisk-drq d) 2)
                (ash (logand (simhdisk-status d) #xFFFF) 8)))
(defdevreg simhdisk cyl      #x10 :keep #x3FF)
(defdevreg simhdisk head     #x14 :keep #x3F)
(defdevreg simhdisk sector   #x18 :keep #xFF)
(defdevreg simhdisk wc       #x1C :keep #xFFFF)
(defdevreg simhdisk dma-addr #x20)
(defdevreg simhdisk aux      #x24)
(defdevreg simhdisk err-r    #x28 :access :ro :read (simhdisk-error-reg d))
(defdevreg simhdisk ctrl     #x2C :reset 1 :keep #x03
  :write ((when (not (logbitp 0 v)) (setf (dev-irq d) 0))))
(defdevreg simhdisk buf-idx  #x30 :keep #x1FF)
(defdevreg simhdisk buf-in   #x34 :access :ro :read (sd-buf-pop d) :read-acts t)
(defdevreg simhdisk buf-out  #x34 :access :wo :keep 0 :write ((sd-buf-push d v)))

(define-device-access simhdisk)

(defun simhdisk-reset (d)
  (declare (type simhdisk d))
  (dev-reset d)
  (simhdisk-registers-reset d)
  (setf (simhdisk-status d) 0 (simhdisk-error-reg d) 0
        (simhdisk-done d) 0 (simhdisk-busy d) 0 (simhdisk-drq d) 0
        (simhdisk-head-loaded d) 0 (simhdisk-write-en d) 0
        (simhdisk-sec-pos d) 0 (simhdisk-iopb-lo d) 0
        (simhdisk-isbc-res-type d) 0 (simhdisk-isbc-res-byte d) 0)
  nil)

(defun simhdisk-tick (d cycles)
  (declare (type simhdisk d) (type u32 cycles))
  (declare (ignore d cycles))
  nil)

(defun simhdisk-irq-p (d)
  (declare (type simhdisk d))
  (if (/= (dev-irq d) 0) 1 0))
