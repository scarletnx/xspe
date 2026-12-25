;;;; vdc.lisp - Dual HuC6270 VDCs (VDC-A & VDC-B), HuC6261 VCE (512x16-bit YUV844 palette & priority
;;;;            compositor), HuC6272 KING (512 KiB KRAM & SCSI/BG/ADPCM stubs), HuC6271 RAINBOW & HuC6230 SoundBox.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.pcfx)

;; Forward-declared ICU update (defined in mem.lisp)
(declaim (notinline pcfx-update-irq))

;;; ---- Dual HuC6270 VDC state (idx 0 = VDC-A at 0x400, idx 1 = VDC-B at 0x500) ----------------

(declaim (type u32 *vdc-dmas*)
         (type (simple-array u8 (2)) *vdc-ar* *vdc-sr* *vdc-irq-line*)
         (type (simple-array u16 (2)) *vdc-read-buf* *vdc-write-lo*)
         (type (simple-array u16 (64)) *vdc-regs*)
         (type u8 *vce-ar*)
         (type (simple-array u16 (16)) *vce-regs*)
         (type (simple-array u16 (512)) *vce-pal*)
         (type (simple-array u8 (128)) *vdc0-vram-marks* *vdc1-vram-marks*)
         (type (simple-array u8 (16)) *vce-pal-marks*)
         (type u8 *king-ar* *rainbow-ar* *king-irq* *rainbow-irq*
               *sb-ch* *sb-main-bal* *sb-lfo-freq* *sb-lfo-ctrl*)
         (type u32 *king-kram-ra* *king-kram-wa* *king-kram-mode* *king-status* *king-dma-count*)
         (type u16 *rainbow-status*)
         (type (simple-array u32 (128)) *king-regs*)
         (type (simple-array u16 (16)) *rainbow-regs*)
         (type (simple-array u8 (32)) *soundbox-regs*)
         (type (simple-array u16 (6)) *sb-freq*)
         (type (simple-array u8 (6)) *sb-ctrl* *sb-bal* *sb-widx* *sb-dda* *sb-noise*)
         (type (simple-array u8 (192)) *sb-wave*))

(defparameter *vdc-ar* (make-array 2 :element-type 'u8 :initial-element 0))
(defparameter *vdc-sr* (make-array 2 :element-type 'u8 :initial-element 0))
(defparameter *vdc-irq-line* (make-array 2 :element-type 'u8 :initial-element 0))
(defparameter *vdc-read-buf* (make-array 2 :element-type 'u16 :initial-element 0))
(defparameter *vdc-write-lo* (make-array 2 :element-type 'u16 :initial-element 0))
(defparameter *vdc-regs* (make-array 64 :element-type 'u16 :initial-element 0))
(defparameter *vdc-dmas* 0)

(defparameter *vce-ar* 0)
(defparameter *vce-regs* (make-array 16 :element-type 'u16 :initial-element 0))
(defparameter *vce-pal* (make-array 512 :element-type 'u16 :initial-element 0))
(defvar *vdc0-vram-marks* (make-array 128 :element-type 'u8 :initial-element 0))
(defvar *vdc1-vram-marks* (make-array 128 :element-type 'u8 :initial-element 0))
(defvar *vce-pal-marks* (make-array 16 :element-type 'u8 :initial-element 0))
(define-run-variables *vdc0-vram-marks* *vdc1-vram-marks* *vce-pal-marks*)

(defparameter *king-ar* 0)
(defparameter *king-kram-ra* 0)
(defparameter *king-kram-wa* 0)
(defparameter *king-kram-mode* 0)
(defparameter *king-status* 0)
(defparameter *king-irq* 0)             ; ICU source 4 (KING SCSI/DMA/Subchannel/ADPCM IRQ)
(defparameter *king-dma-count* 0)
(defparameter *king-regs* (make-array 128 :element-type 'u32 :initial-element 0))

(defparameter *rainbow-ar* 0)
(defparameter *rainbow-status* 0)
(defparameter *rainbow-irq* 0)          ; ICU source 0 (RAINBOW HSync/decode IRQ)
(defparameter *rainbow-regs* (make-array 16 :element-type 'u16 :initial-element 0))
(defparameter *soundbox-regs* (make-array 32 :element-type 'u8 :initial-element 0))
(defparameter *sb-ch* 0)
(defparameter *sb-main-bal* 0)
(defparameter *sb-lfo-freq* 0)
(defparameter *sb-lfo-ctrl* 0)
(defparameter *sb-freq* (make-array 6 :element-type 'u16 :initial-element 0))
(defparameter *sb-ctrl* (make-array 6 :element-type 'u8 :initial-element 0))
(defparameter *sb-bal* (make-array 6 :element-type 'u8 :initial-element 0))
(defparameter *sb-widx* (make-array 6 :element-type 'u8 :initial-element 0))
(defparameter *sb-dda* (make-array 6 :element-type 'u8 :initial-element 0))
(defparameter *sb-noise* (make-array 6 :element-type 'u8 :initial-element 0))
(defparameter *sb-wave* (make-array 192 :element-type 'u8 :initial-element 0))

(defun vdc-reset ()
  "Reset both HuC6270 VDCs, HuC6261 VCE, HuC6272 KING, HuC6271 RAINBOW and HuC6230 SoundBox."
  (setq *vdc-dmas* 0 *vce-ar* 0 *king-ar* 0 *king-kram-ra* 0 *king-kram-wa* 0 *king-kram-mode* 0
        *king-status* 0 *king-irq* 0 *king-dma-count* 0
        *rainbow-ar* 0 *rainbow-status* 0 *rainbow-irq* 0
        *sb-ch* 0 *sb-main-bal* 0 *sb-lfo-freq* 0 *sb-lfo-ctrl* 0)
  (dotimes (i 2)
    (setf (aref *vdc-ar* i) 0
          (aref *vdc-sr* i) 0
          (aref *vdc-irq-line* i) 0
          (aref *vdc-read-buf* i) 0
          (aref *vdc-write-lo* i) 0))
  (dotimes (i 64) (setf (aref *vdc-regs* i) 0))
  (dotimes (i 16) (setf (aref *vce-regs* i) 0 (aref *rainbow-regs* i) 0))
  (dotimes (i 512) (setf (aref *vce-pal* i) 0))
  (dotimes (i 128) (setf (aref *king-regs* i) 0))
  (dotimes (i 32) (setf (aref *soundbox-regs* i) 0))
  (dotimes (i 6)
    (setf (aref *sb-freq* i) 0 (aref *sb-ctrl* i) 0 (aref *sb-bal* i) 0
          (aref *sb-widx* i) 0 (aref *sb-dda* i) 0 (aref *sb-noise* i) 0))
  (dotimes (i 192) (setf (aref *sb-wave* i) 0))
  nil)

(defun vdc-reg (idx reg)
  (declare (type u8 idx reg))
  (aref *vdc-regs* (+ (* idx 32) (logand reg #x1F))))

(defun vdc-set-reg (idx reg val)
  (declare (type u8 idx reg) (type u16 val))
  (setf (aref *vdc-regs* (+ (* idx 32) (logand reg #x1F))) val)
  nil)

(defun vram-r16 (idx waddr)
  (declare (type u8 idx) (type u32 waddr))
  (let ((base (if (= idx 0) +vram0-base+ +vram1-base+)))
    (declare (type u32 base))
    (mem-read 16 (+ base (* (logand waddr #x7FFF) 2)) :le)))

(defun vram-w16 (idx waddr val)
  (declare (type u8 idx) (type u32 waddr) (type u16 val))
  (let ((base (if (= idx 0) +vram0-base+ +vram1-base+))
        (a (logand waddr #x7FFF)))
    (declare (type u32 base a))
    (mem-write 16 (+ base (* a 2)) val :le)
    (if (= idx 0)
        (mark-picture-page *vdc0-vram-marks* 256 a)
        (mark-picture-page *vdc1-vram-marks* 256 a)))
  nil)

(defun satb-r16 (idx waddr)
  (declare (type u8 idx) (type u32 waddr))
  (let ((base (if (= idx 0) +satb0-base+ +satb1-base+)))
    (declare (type u32 base))
    (mem-read 16 (+ base (* (logand waddr #xFF) 2)) :le)))

(defun satb-w16 (idx waddr val)
  (declare (type u8 idx) (type u32 waddr) (type u16 val))
  (let ((base (if (= idx 0) +satb0-base+ +satb1-base+)))
    (declare (type u32 base))
    (mem-write 16 (+ base (* (logand waddr #xFF) 2)) val :le))
  nil)

(defun kram-r16 (waddr)
  (declare (type u32 waddr))
  (mem-read 16 (+ +kram-base+ (* (logand waddr #x3FFFF) 2)) :le))

(defun kram-w16 (waddr val)
  (declare (type u32 waddr) (type u16 val))
  (mem-write 16 (+ +kram-base+ (* (logand waddr #x3FFFF) 2)) val :le)
  nil)

(defun vdc-inc-step (idx)
  "VRAM address auto-increment from CR (R05) bits 12..11: 1, 32, 64 or 128."
  (declare (type u8 idx))
  (case (ldb (byte 2 11) (vdc-reg idx #x05))
    (0 1) (1 32) (2 64) (t 128)))

(defun vdc-raise (idx sr-bit cr-bit)
  (declare (type u8 idx sr-bit cr-bit))
  (setf (aref *vdc-sr* idx) (logior (aref *vdc-sr* idx) sr-bit))
  (when (/= (logand (vdc-reg idx #x05) cr-bit) 0)
    (setf (aref *vdc-irq-line* idx) 1)
    (pcfx-update-irq))
  nil)

(defun vdc-run-vram-dma (idx)
  "Execute synchronous VRAM-to-VRAM DMA (R10 SOUR -> R11 DESR, R12 LENR+1 words)."
  (declare (type u8 idx))
  (let* ((dcr (vdc-reg idx #x0F))
         (sstep (if (/= (logand dcr 4) 0) -1 1))
         (dstep (if (/= (logand dcr 8) 0) -1 1))
         (src (vdc-reg idx #x10))
         (dst (vdc-reg idx #x11))
         (cnt (+ (vdc-reg idx #x12) 1)))
    (declare (type u16 dcr src dst) (type (signed-byte 32) sstep dstep) (type u32 cnt))
    (dotimes (i cnt)
      (vram-w16 idx dst (vram-r16 idx src))
      (setq src (logand (+ src sstep) #x7FFF)
            dst (logand (+ dst dstep) #x7FFF)))
    (vdc-set-reg idx #x10 src)
    (vdc-set-reg idx #x11 dst)
    (vdc-set-reg idx #x12 0)
    (setq *vdc-dmas* (+ *vdc-dmas* 1))
    (setf (aref *vdc-sr* idx) (logior (aref *vdc-sr* idx) #x10))
    (when (/= (logand dcr 2) 0)
      (setf (aref *vdc-irq-line* idx) 1)
      (pcfx-update-irq)))
  nil)

(defun vdc-run-satb-dma (idx)
  "Copy 256 words (64 sprites) from VRAM[DVSSR] into SATB."
  (declare (type u8 idx))
  (let ((src (vdc-reg idx #x13))
        (dcr (vdc-reg idx #x0F)))
    (declare (type u16 src dcr))
    (dotimes (i 256)
      (satb-w16 idx i (vram-r16 idx (+ src i))))
    (setq *vdc-dmas* (+ *vdc-dmas* 1))
    (setf (aref *vdc-sr* idx) (logior (aref *vdc-sr* idx) #x08))
    (when (/= (logand dcr 1) 0)
      (setf (aref *vdc-irq-line* idx) 1)
      (pcfx-update-irq)))
  nil)

;;; HuC6270: the registers that AR selects, at 64 * VDC + 2 * AR (I the VDC). An AR with no name keeps its word.
(defdevice huc6270 :size #x80 :width 16
  :rest (aref *vdc-regs* (ash off -1)) :rest-write ((setf (aref *vdc-regs* (ash off -1)) (wrap 16 v))))
(defdevreg huc6270 mawr   (#x00 :count 2 :stride #x40) :place (aref *vdc-regs* (+ (* i 32) #x00)))
(defdevreg huc6270 marr (#x02 :count 2 :stride #x40) :place (aref *vdc-regs* (+ (* i 32) #x01))
  :write ((setf (aref *vdc-read-buf* i) (vram-r16 i v))))
;; VRR / VWR: the data port of VRAM, at MARR for a read and MAWR for a write
(defdevreg huc6270 vrr (#x04 :count 2 :stride #x40) :access :ro :read-acts t
  :read (let ((val (aref *vdc-read-buf* i))
              (marr (logand (+ (vdc-reg i 1) (vdc-inc-step i)) #x7FFF)))
          (declare (type u16 val marr))
          (vdc-set-reg i 1 marr)
          (setf (aref *vdc-read-buf* i) (vram-r16 i marr))
          val))
(defdevreg huc6270 vwr (#x04 :count 2 :stride #x40) :access :wo :keep 0
  :write ((let ((mawr (vdc-reg i 0)))
            (declare (type u16 mawr))
            (vram-w16 i mawr v)
            (vdc-set-reg i 0 (logand (+ mawr (vdc-inc-step i)) #x7FFF)))))
(defdevreg huc6270 cr     (#x0A :count 2 :stride #x40) :place (aref *vdc-regs* (+ (* i 32) #x05)))
(defdevreg huc6270 rcr    (#x0C :count 2 :stride #x40) :place (aref *vdc-regs* (+ (* i 32) #x06)))
(defdevreg huc6270 bxr    (#x0E :count 2 :stride #x40) :place (aref *vdc-regs* (+ (* i 32) #x07)))
(defdevreg huc6270 byr    (#x10 :count 2 :stride #x40) :place (aref *vdc-regs* (+ (* i 32) #x08)))
(defdevreg huc6270 mwr    (#x12 :count 2 :stride #x40) :place (aref *vdc-regs* (+ (* i 32) #x09)))
(defdevreg huc6270 hsr    (#x14 :count 2 :stride #x40) :place (aref *vdc-regs* (+ (* i 32) #x0A)))
(defdevreg huc6270 hdr    (#x16 :count 2 :stride #x40) :place (aref *vdc-regs* (+ (* i 32) #x0B)))
(defdevreg huc6270 vpr    (#x18 :count 2 :stride #x40) :place (aref *vdc-regs* (+ (* i 32) #x0C)))
(defdevreg huc6270 vdw    (#x1A :count 2 :stride #x40) :place (aref *vdc-regs* (+ (* i 32) #x0D)))
(defdevreg huc6270 vcr    (#x1C :count 2 :stride #x40) :place (aref *vdc-regs* (+ (* i 32) #x0E)))
(defdevreg huc6270 dcr    (#x1E :count 2 :stride #x40) :place (aref *vdc-regs* (+ (* i 32) #x0F)))
(defdevreg huc6270 sour   (#x20 :count 2 :stride #x40) :place (aref *vdc-regs* (+ (* i 32) #x10)))
(defdevreg huc6270 desr   (#x22 :count 2 :stride #x40) :place (aref *vdc-regs* (+ (* i 32) #x11)))
(defdevreg huc6270 lenr (#x24 :count 2 :stride #x40) :place (aref *vdc-regs* (+ (* i 32) #x12))
  :write ((vdc-run-vram-dma i)))
(defdevreg huc6270 dvssr (#x26 :count 2 :stride #x40) :place (aref *vdc-regs* (+ (* i 32) #x13))
  :write ((vdc-run-satb-dma i)))
(define-device-access huc6270 :read huc6270-read :write huc6270-write)

;;; The two ports of each VDC, at 8 * VDC: the status when read and AR when written, and the data
(defdevice vdc-port :size #x10)
(defdevreg vdc-port status (#x0 :count 2 :stride 8) :access :ro :read-acts t
  :read (let ((sr (aref *vdc-sr* i)))
          (declare (type u8 sr))
          (setf (aref *vdc-sr* i) 0
                (aref *vdc-irq-line* i) 0)
          (pcfx-update-irq)
          sr))
(defdevreg vdc-port ar   (#x0 :count 2 :stride 8) :access :wo :place (aref *vdc-ar* i) :keep #x1F)
(defdevreg vdc-port data (#x4 :count 2 :stride 8) :keep 0 :read-acts t
  :read (huc6270-read (+ (* i 64) (* 2 (logand (aref *vdc-ar* i) #x1F))))
  :write ((huc6270-write (+ (* i 64) (* 2 (logand (aref *vdc-ar* i) #x1F))) (wrap 16 v))))
(define-device-access vdc-port :read vdc-port-read :write vdc-port-write)

(defun vdc-read16 (idx off)
  "16-bit HuC6270 VDC read (off 0 = SR, off 4 = Data)."
  (declare (type u8 idx) (type u32 off))
  (vdc-port-read (+ (* idx 8) (logand off 4))))

(defun vdc-write16 (idx off val)
  "16-bit HuC6270 VDC write (off 0 = AR, off 4 = Data)."
  (declare (type u8 idx) (type u32 off) (type u16 val))
  (vdc-port-write (+ (* idx 8) (logand off 4)) val)
  nil)

;;; ---- HuC6261 VCE (512 x 16-bit YUV844 palette & priority compositor) ------------------------

(defun clamp-u8 (v)
  (declare (type (signed-byte 32) v))
  (cond ((< v 0) 0)
        ((> v 255) 255)
        (t v)))

(defun yuv844-to-rgb888 (yuv)
  "Convert HuC6261 16-bit YUV844 (YYYYYYYY UUUU VVVV, U/V biased by 8) to #x00RRGGBB."
  (declare (type u16 yuv))
  (let* ((y (ldb (byte 8 8) yuv))
         (u (- (ldb (byte 4 4) yuv) 8))
         (v (- (ldb (byte 4 0) yuv) 8))
         (r (clamp-u8 (+ y (ash (* 2871 v) -7))))
         (g (clamp-u8 (- y (ash (+ (* 704 u) (* 1464 v)) -7))))
         (b (clamp-u8 (+ y (ash (* 3632 u) -7)))))
    (declare (type (signed-byte 32) y u v) (type u8 r g b))
    (logior (ash r 16) (ash g 8) b)))

;;; HuC6261: the registers that AR selects, at 2 * AR: the colour table's address, and its data
(defdevice huc6261 :size #x20 :width 16
  :rest (aref *vce-regs* (ash off -1)) :rest-write ((setf (aref *vce-regs* (ash off -1)) (wrap 16 v))))
(defdevreg huc6261 cta #x02 :place (aref *vce-regs* 1) :keep #x1FF)
(defdevreg huc6261 ctw #x04 :access :ro :read (aref *vce-pal* (logand (aref *vce-regs* 1) #x1FF)))
(defdevreg huc6261 ctw-write #x04 :access :wo :keep 0
  :write ((let ((idx (logand (aref *vce-regs* 1) #x1FF)))
            (declare (type u16 idx))
            (setf (aref *vce-pal* idx) (wrap 16 v)
                  (aref *vce-regs* 1) (logand (+ idx 1) #x1FF))
            (mark-picture-page *vce-pal-marks* 32 idx))))
(defdevreg huc6261 ctr #x06 :place (aref *vce-regs* 3) :read-acts t
  :read (let* ((idx (logand (aref *vce-regs* 1) #x1FF))
               (val (aref *vce-pal* idx)))
          (declare (type u16 idx val))
          (setf (aref *vce-regs* 1) (logand (+ idx 1) #x1FF))
          val))
(define-device-access huc6261 :read huc6261-read :write huc6261-write)

(defdevice vce-port :size 8)
(defdevreg vce-port status #x0 :access :ro
  :read (logior (logand *scanline* #x1FF)
                (if (>= *scanline* +screen-h+) #x4000 0)))
(defdevreg vce-port ar   #x0 :access :wo :place *vce-ar* :keep #x0F)
(defdevreg vce-port data #x4 :keep 0 :read-acts t
  :read (huc6261-read (* 2 (logand *vce-ar* #x0F)))
  :write ((huc6261-write (* 2 (logand *vce-ar* #x0F)) (wrap 16 v))))
(define-device-access vce-port :read vce-port-read :write vce-port-write)

(defun vce-read16 (off)
  "16-bit HuC6261 VCE read (off 0 = scanline/status, off 4 = selected register)."
  (declare (type u32 off))
  (vce-port-read off))

(defun vce-write16 (off val)
  "16-bit HuC6261 VCE write (off 0 = AR, off 4 = Data)."
  (declare (type u32 off) (type u16 val))
  (vce-port-write off val)
  nil)

;;; ---- HuC6272 KING (512 KiB KRAM, SCSI/CD-ROM & BG/ADPCM register bank) ----------------------

(defun king-kram-step (addr-reg)
  "Extract signed/unsigned auto-increment step from KING KRAM address register bits 27..18."
  (declare (type u32 addr-reg))
  (ldb (byte 10 18) addr-reg))

;;; HuC6272: the registers that AR selects, at 4 * AR; KRAM mode/addresses/data (08h..0Bh),
;;; DMA control/address/size (0Dh..0Fh), SCSI (00h..07h), BG0-3 (10h..4Fh), ADPCM (50h..5Fh)
;;; [MAME src/devices/video/huc6272.cpp].
(defun king-run-dma ()
  "Execute synchronous KING DMA between Main RAM (reg 0Eh) and KRAM (reg 0Dh trigger, reg 0Fh byte count)."
  (let* ((ctrl (aref *king-regs* #x0D))
         (ram-addr (logand (aref *king-regs* #x0E) #x1FFFFE))
         (nbytes (logand (aref *king-regs* #x0F) #x7FFFE))
         (words (ash nbytes -1))
         (step (king-kram-step *king-kram-wa*))
         (waddr (logand *king-kram-wa* #x3FFFF)))
    (declare (type u32 ctrl ram-addr nbytes words step waddr))
    (dotimes (i words)
      (kram-w16 waddr (mem-read 16 (+ +ram-base+ (logand (+ ram-addr (* i 2)) #x1FFFFE)) :le))
      (setq waddr (logand (+ waddr (if (= step 0) 1 step)) #x3FFFF)))
    (setq *king-kram-wa* (logior (logand *king-kram-wa* #xFFFC0000) waddr)
          *king-dma-count* (+ *king-dma-count* 1)
          *king-status* (logior *king-status* #x02))
    (setf (aref *king-regs* #x0D) (logand ctrl #xFFFFFFFE))
    (when (logbitp 1 ctrl)
      (setq *king-irq* 1)
      (pcfx-update-irq)))
  nil)

(defdevice huc6272 :size #x200
  :rest (aref *king-regs* (ash off -2)) :rest-write ((setf (aref *king-regs* (ash off -2)) v)))
(defdevreg huc6272 kram-mode          #x20 :place *king-kram-mode*)
(defdevreg huc6272 kram-read-address  #x24 :place *king-kram-ra*)
(defdevreg huc6272 kram-write-address #x28 :place *king-kram-wa*)
(defdevreg huc6272 kram-read #x2C :access :ro :read-acts t
  :read (let* ((waddr (logand *king-kram-ra* #x3FFFF))
               (step (king-kram-step *king-kram-ra*))
               (lo (kram-r16 waddr))
               (hi (kram-r16 (+ waddr 1))))
          (declare (type u32 waddr step) (type u16 lo hi))
          (setq *king-kram-ra*
                (logior (logand *king-kram-ra* #xFFFC0000)
                        (logand (+ waddr (if (= step 0) 0 step)) #x3FFFF)))
          (logior lo (ash hi 16))))
(defdevreg huc6272 kram-write #x2C :access :wo :keep 0
  :write ((let ((waddr (logand *king-kram-wa* #x3FFFF))
                (step (king-kram-step *king-kram-wa*)))
            (declare (type u32 waddr step))
            (kram-w16 waddr (logand v #xFFFF))
            (setq *king-kram-wa*
                  (logior (logand *king-kram-wa* #xFFFC0000)
                          (logand (+ waddr step) #x3FFFF))))))
(defdevreg huc6272 dma-ctrl           #x34 :place (aref *king-regs* #x0D)
  :write ((when (logbitp 0 v) (king-run-dma))))
(defdevreg huc6272 dma-addr           #x38 :place (aref *king-regs* #x0E))
(defdevreg huc6272 dma-size           #x3C :place (aref *king-regs* #x0F))
(define-device-access huc6272 :read huc6272-read :write huc6272-write)

(defdevice king-port :size 8)
(defdevreg king-port status #x0 :access :ro :read-acts t
  :read (let ((s *king-status*))
          (declare (type u32 s))
          (setq *king-status* (logand *king-status* #xFFFFFFFC)
                *king-irq* 0)
          (pcfx-update-irq)
          s))
(defdevreg king-port ar     #x0 :access :wo :place *king-ar* :keep #x7F)
(defdevreg king-port data   #x4 :keep 0 :read-acts t
  :read (huc6272-read (* 4 (logand *king-ar* #x7F)))
  :write ((huc6272-write (* 4 (logand *king-ar* #x7F)) v)))
(define-device-access king-port :read king-port-read :write king-port-write)

(defun king-read32 (off)
  "32-bit HuC6272 KING read (off 0 = status, off 4 = data)."
  (declare (type u32 off))
  (king-port-read off))

(defun king-write32 (off val)
  "32-bit HuC6272 KING write (off 0 = AR, off 4 = data)."
  (declare (type u32 off) (type u32 val))
  (king-port-write off val)
  nil)

;;; ---- HuC6271 RAINBOW (FX-GA) & HuC6230 SoundBox (6-ch PSG + dual ADPCM) ---------------------

(defdevice rainbow-port :size 8)
(defdevreg rainbow-port status #x0 :access :ro :read-acts t
  :read (let ((s *rainbow-status*))
          (declare (type u16 s))
          (setq *rainbow-status* 0 *rainbow-irq* 0)
          (pcfx-update-irq)
          s))
(defdevreg rainbow-port ar     #x0 :access :wo :place *rainbow-ar* :keep #x0F)
(defdevreg rainbow-port data   #x4 :keep 0
  :read (aref *rainbow-regs* *rainbow-ar*)
  :write ((setf (aref *rainbow-regs* *rainbow-ar*) (wrap 16 v))))
(define-device-access rainbow-port :read rainbow-port-read :write rainbow-port-write)

(defdevice soundbox :size #x20 :width 8)
(defdevreg soundbox reg (#x00 :count 32) :place (aref *soundbox-regs* i))
(define-device-access soundbox :read soundbox-reg-read :write soundbox-reg-write)

(defun rainbow-read16 (off)
  (declare (type u32 off))
  (rainbow-port-read off))

(defun rainbow-write16 (off val)
  (declare (type u32 off) (type u16 val))
  (rainbow-port-write off val)
  nil)

(defun soundbox-read8 (off)
  (declare (type u32 off))
  (soundbox-reg-read off))

(defun soundbox-write8 (off val)
  "HuC6230 SoundBox write: 6-ch HuC6280-derived PSG (00h..09h) + dual ADPCM (0Ah..1Fh) [MAME huc6230.cpp]."
  (declare (type u32 off) (type u8 val))
  (let ((r (logand off #x1F))
        (ch *sb-ch*))
    (declare (type u8 r ch))
    (soundbox-reg-write r val)
    (case r
      (0 (setq *sb-ch* (logand val 7)))
      (1 (setq *sb-main-bal* val))
      (2 (when (< ch 6)
           (setf (aref *sb-freq* ch) (logior (logand (aref *sb-freq* ch) #xF00) val))))
      (3 (when (< ch 6)
           (setf (aref *sb-freq* ch) (logior (logand (aref *sb-freq* ch) #x0FF) (ash (logand val #x0F) 8)))))
      (4 (when (< ch 6)
           (setf (aref *sb-ctrl* ch) val)
           (when (= (logand val #xC0) #x40)
             (setf (aref *sb-widx* ch) 0))))
      (5 (when (< ch 6) (setf (aref *sb-bal* ch) val)))
      (6 (when (< ch 6)
           (let ((s (logand val #x1F))
                 (ctrl (aref *sb-ctrl* ch)))
             (declare (type u8 s ctrl))
             (cond ((= (logand ctrl #xC0) #xC0) (setf (aref *sb-dda* ch) s))
                   ((= (logand ctrl #xC0) #x00)
                    (let ((idx (aref *sb-widx* ch)))
                      (declare (type u8 idx))
                      (setf (aref *sb-wave* (+ (* ch 32) idx)) s
                            (aref *sb-widx* ch) (logand (+ idx 1) #x1F))))
                   (t nil)))))
      (7 (when (or (= ch 4) (= ch 5)) (setf (aref *sb-noise* ch) val)))
      (8 (setq *sb-lfo-freq* val))
      (9 (setq *sb-lfo-ctrl* val))
      (t nil)))
  nil)

;;; ---- Per-scanline Dual-VDC + HuC6261 Priority Compositor (256x240) --------------------------

;; the picture is ISA.HUC6261:PICTURE (src/isa/huc6261); a line is what both VDCs and the VCE have as it begins
(define-layer-rows vce isa.huc6261:picture
  (vram0 i (vram-r16 0 i) :page 256 :marks *vdc0-vram-marks*)
  (vram1 i (vram-r16 1 i) :page 256 :marks *vdc1-vram-marks*)
  (satb0 i (satb-r16 0 i))
  (satb1 i (satb-r16 1 i))
  (r i (aref *vdc-regs* i))
  (vce i (aref *vce-regs* i))
  (colours i (yuv844-to-rgb888 (aref *vce-pal* i)) :page 32 :marks *vce-pal-marks*))

(defun vce-render-line (y)
  "Composite one visible NTSC scanline (Y = 0..239) from VDC-A & VDC-B via ISA.HUC6261:PICTURE."
  (declare (type u32 y))
  (vce-line y)
  nil)
