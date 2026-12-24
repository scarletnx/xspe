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
         (type (simple-array u16 (512)) *vce-pal* *vce-seen*)
         (type (simple-array u8 (64)) *vdc-vram0-marks* *vdc-vram1-marks*)
         (type (simple-array u8 (16)) *vce-marks*)
         (type u8 *king-ar* *rainbow-ar*)
         (type u32 *king-kram-ra* *king-kram-wa* *king-kram-mode*)
         (type (simple-array u32 (128)) *king-regs*)
         (type (simple-array u16 (16)) *rainbow-regs*)
         (type (simple-array u8 (32)) *soundbox-regs*))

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
(defparameter *vce-seen* (make-array 512 :element-type 'u16 :initial-element 0) "the colours as the last line saw them")
(defparameter *vdc-vram0-marks* (make-array 64 :element-type 'u8 :initial-element 1) "1: these 512 words were written since a line saw them")
(defparameter *vdc-vram1-marks* (make-array 64 :element-type 'u8 :initial-element 1) "the same of VDC-B")
(defparameter *vce-marks* (make-array 16 :element-type 'u8 :initial-element 1) "1: these 32 colours changed since a line saw them")

(defparameter *king-ar* 0)
(defparameter *king-kram-ra* 0)
(defparameter *king-kram-wa* 0)
(defparameter *king-kram-mode* 0)
(defparameter *king-regs* (make-array 128 :element-type 'u32 :initial-element 0))

(defparameter *rainbow-ar* 0)
(defparameter *rainbow-regs* (make-array 16 :element-type 'u16 :initial-element 0))
(defparameter *soundbox-regs* (make-array 32 :element-type 'u8 :initial-element 0))

(defun vdc-reset ()
  "Reset both HuC6270 VDCs, HuC6261 VCE, HuC6272 KING, HuC6271 RAINBOW and HuC6230 SoundBox."
  (setq *vdc-dmas* 0 *vce-ar* 0 *king-ar* 0 *king-kram-ra* 0 *king-kram-wa* 0 *king-kram-mode* 0
        *rainbow-ar* 0)
  (dotimes (i 2)
    (setf (aref *vdc-ar* i) 0
          (aref *vdc-sr* i) 0
          (aref *vdc-irq-line* i) 0
          (aref *vdc-read-buf* i) 0
          (aref *vdc-write-lo* i) 0))
  (dotimes (i 64) (setf (aref *vdc-regs* i) 0))
  (dotimes (i 16) (setf (aref *vce-regs* i) 0 (aref *rainbow-regs* i) 0))
  (dotimes (i 512) (setf (aref *vce-pal* i) 0 (aref *vce-seen* i) 0))
  (dotimes (i 64) (setf (aref *vdc-vram0-marks* i) 1 (aref *vdc-vram1-marks* i) 1))
  (dotimes (i 16) (setf (aref *vce-marks* i) 1))
  (dotimes (i 128) (setf (aref *king-regs* i) 0))
  (dotimes (i 32) (setf (aref *soundbox-regs* i) 0))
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
  (let ((base (if (= idx 0) +vram0-base+ +vram1-base+)))
    (declare (type u32 base))
    (mem-write 16 (+ base (* (logand waddr #x7FFF) 2)) val :le))
  (mark-picture-page (if (= idx 0) *vdc-vram0-marks* *vdc-vram1-marks*) 512 (logand waddr #x7FFF))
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

(defun vdc-read16 (idx off)
  "16-bit HuC6270 VDC read (off 0 = SR, off 4 = Data)."
  (declare (type u8 idx) (type u32 off))
  (case (logand off 4)
    (0 (let ((sr (aref *vdc-sr* idx)))
         (declare (type u8 sr))
         (setf (aref *vdc-sr* idx) 0
               (aref *vdc-irq-line* idx) 0)
         (pcfx-update-irq)
         sr))
    (t (let ((ar (aref *vdc-ar* idx)))
         (declare (type u8 ar))
         (if (= ar 2)
             (let ((val (aref *vdc-read-buf* idx))
                   (marr (logand (+ (vdc-reg idx 1) (vdc-inc-step idx)) #x7FFF)))
               (declare (type u16 val marr))
               (vdc-set-reg idx 1 marr)
               (setf (aref *vdc-read-buf* idx) (vram-r16 idx marr))
               val)
             (vdc-reg idx ar))))))

(defun vdc-write16 (idx off val)
  "16-bit HuC6270 VDC write (off 0 = AR, off 4 = Data)."
  (declare (type u8 idx) (type u32 off) (type u16 val))
  (case (logand off 4)
    (0 (setf (aref *vdc-ar* idx) (logand val #x1F)))
    (t (let ((ar (aref *vdc-ar* idx)))
         (declare (type u8 ar))
         (if (= ar 2)
             (let ((mawr (vdc-reg idx 0)))
               (declare (type u16 mawr))
               (vram-w16 idx mawr val)
               (vdc-set-reg idx 0 (logand (+ mawr (vdc-inc-step idx)) #x7FFF)))
             (progn
               (vdc-set-reg idx ar val)
               (cond ((= ar #x01) (setf (aref *vdc-read-buf* idx) (vram-r16 idx val)))
                     ((= ar #x12) (vdc-run-vram-dma idx))
                     ((= ar #x13) (vdc-run-satb-dma idx))))))))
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

(defun vce-read16 (off)
  "16-bit HuC6261 VCE read (off 0 = scanline/status, off 4 = selected register)."
  (declare (type u32 off))
  (case (logand off 4)
    (0 (logior (logand *scanline* #x1FF)
               (if (>= *scanline* +screen-h+) #x4000 0)))
    (t (let ((ar *vce-ar*))
         (declare (type u8 ar))
         (cond ((= ar #x02)
                (aref *vce-pal* (logand (aref *vce-regs* 1) #x1FF)))
               ((= ar #x03)
                (let* ((idx (logand (aref *vce-regs* 1) #x1FF))
                       (val (aref *vce-pal* idx)))
                  (declare (type u16 idx val))
                  (setf (aref *vce-regs* 1) (logand (+ idx 1) #x1FF))
                  val))
               (t (aref *vce-regs* ar)))))))

(defun vce-write16 (off val)
  "16-bit HuC6261 VCE write (off 0 = AR, off 4 = Data)."
  (declare (type u32 off) (type u16 val))
  (case (logand off 4)
    (0 (setq *vce-ar* (logand val #x0F)))
    (t (let ((ar *vce-ar*))
         (declare (type u8 ar))
         (cond ((= ar #x01)
                (setf (aref *vce-regs* 1) (logand val #x1FF)))
               ((= ar #x02)
                (let ((idx (logand (aref *vce-regs* 1) #x1FF)))
                  (declare (type u16 idx))
                  (setf (aref *vce-pal* idx) val
                        (aref *vce-regs* 1) (logand (+ idx 1) #x1FF))))
               (t (setf (aref *vce-regs* ar) val))))))
  nil)

;;; ---- HuC6272 KING (512 KiB KRAM, SCSI/CD-ROM & BG/ADPCM register bank) ----------------------

(defun king-kram-step (addr-reg)
  "Extract signed/unsigned auto-increment step from KING KRAM address register bits 27..18."
  (declare (type u32 addr-reg))
  (ldb (byte 10 18) addr-reg))

(defun king-read32 (off)
  "32-bit HuC6272 KING read (off 0 = status, off 4 = data)."
  (declare (type u32 off))
  (case (logand off 4)
    (0 #x00000000)                      ; idle status (no pending SCSI/DMA error)
    (t (let ((ar *king-ar*))
         (declare (type u8 ar))
         (cond ((= ar #x08) *king-kram-mode*)
               ((= ar #x09) *king-kram-ra*)
               ((= ar #x0A) *king-kram-wa*)
               ((= ar #x0B)
                (let* ((waddr (logand *king-kram-ra* #x3FFFF))
                       (step (king-kram-step *king-kram-ra*))
                       (lo (kram-r16 waddr))
                       (hi (kram-r16 (+ waddr 1))))
                  (declare (type u32 waddr step) (type u16 lo hi))
                  (setq *king-kram-ra*
                        (logior (logand *king-kram-ra* #xFFFC0000)
                                (logand (+ waddr (if (= step 0) 0 step)) #x3FFFF)))
                  (logior lo (ash hi 16))))
               (t (aref *king-regs* ar)))))))

(defun king-write32 (off val)
  "32-bit HuC6272 KING write (off 0 = AR, off 4 = data)."
  (declare (type u32 off) (type u32 val))
  (case (logand off 4)
    (0 (setq *king-ar* (logand val #x7F)))
    (t (let ((ar *king-ar*))
         (declare (type u8 ar))
         (cond ((= ar #x08) (setq *king-kram-mode* val))
               ((= ar #x09) (setq *king-kram-ra* val))
               ((= ar #x0A) (setq *king-kram-wa* val))
               ((= ar #x0B)
                (let ((waddr (logand *king-kram-wa* #x3FFFF))
                      (step (king-kram-step *king-kram-wa*)))
                  (declare (type u32 waddr step))
                  (kram-w16 waddr (logand val #xFFFF))
                  (setq *king-kram-wa*
                        (logior (logand *king-kram-wa* #xFFFC0000)
                                (logand (+ waddr step) #x3FFFF)))))
               (t (setf (aref *king-regs* ar) val))))))
  nil)

;;; ---- HuC6271 RAINBOW & HuC6230 SoundBox register stubs --------------------------------------

(defun rainbow-read16 (off)
  (declare (type u32 off))
  (case (logand off 4)
    (0 #x0000)
    (t (aref *rainbow-regs* *rainbow-ar*))))

(defun rainbow-write16 (off val)
  (declare (type u32 off) (type u16 val))
  (case (logand off 4)
    (0 (setq *rainbow-ar* (logand val #x0F)))
    (t (setf (aref *rainbow-regs* *rainbow-ar*) val)))
  nil)

(defun soundbox-read8 (off)
  (declare (type u32 off))
  (aref *soundbox-regs* (logand off #x1F)))

(defun soundbox-write8 (off val)
  (declare (type u32 off) (type u8 val))
  (setf (aref *soundbox-regs* (logand off #x1F)) val)
  nil)

;;; ---- the picture ----------------------------------------------------------------------------

;; the picture is ISA.HUC6270:VDC-PAIR (src/isa/huc6270); a line is what the registers and the memories have as it begins
(define-layer-rows vce isa.huc6270:vdc-pair
  (vram0 i (vram-r16 0 i) :page 512 :marks *vdc-vram0-marks*)
  (vram1 i (vram-r16 1 i) :page 512 :marks *vdc-vram1-marks*)
  (r i (aref *vdc-regs* i))
  (satb0 i (satb-r16 0 i))
  (satb1 i (satb-r16 1 i))
  (vce i (aref *vce-regs* i))
  (colours i (yuv844-to-rgb888 (aref *vce-pal* i)) :page 32 :marks *vce-marks*))

(defun vce-scanline (y)
  "Line Y (0..239) of the picture begins."
  (declare (type u32 y))
  ;; the colour table's ports keep no marks: what changed since the last line is found here
  (dotimes (i 512)
    (let ((c (aref *vce-pal* i)))
      (declare (type u16 c))
      (unless (= c (aref *vce-seen* i))
        (setf (aref *vce-seen* i) c)
        (mark-picture-page *vce-marks* 32 i))))
  (vce-line y))
