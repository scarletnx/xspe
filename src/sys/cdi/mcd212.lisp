;;;; mcd212.lisp - Philips MCD212 VDSC dual-plane video display & system controller.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Described from [MAME] (src/mame/philips/mcd212.cpp) *(unverified)*:
;;;;   - Memory-mapped registers at 004FFFE0h..004FFFFFh (CSR1/2, DCR1/2, DDR1/2,
;;;;     VSR1/2, ICA1/2, DCA1/2)
;;;;   - ICA (Image Control Area, VBlank) and DCA (Display Control Area, per-line)
;;;;     32-bit display control program interpreter
;;;;   - Dual display planes (Plane A in Bank 1 000000h, Plane B in Bank 2 200000h)
;;;;   - Image Coding Methods (ICM): Off, CLUT8, CLUT7, CLUT7+7, DYUV, CLUT4,
;;;;     RGB555 (Plane A high + Plane B low), QHY, RL3 and RL7 run-length decoding
;;;;   - 256-entry CLUT (4 banks x 64 RGB888), matte registers (MCR0..7),
;;;;     transparency (always / colour key / bit / matte / region), backdrop,
;;;;     mosaic hold, weight-factor mixing, and 16x16 cursor overlay
;;;;   - Output: 384x280 (normal) or 768x560 (high-res / interlaced) XRGB8888

(in-package :sys.cdi)

;; Image Coding Methods (ICM register bits 3..0 Plane A, bits 11..8 Plane B)
(defconstant +icm-off+     0)
(defconstant +icm-clut8+   1)
(defconstant +icm-rgb555+  2)
(defconstant +icm-clut7+   3)
(defconstant +icm-clut77+  4)
(defconstant +icm-dyuv+    5)
(defconstant +icm-clut4+   #x0B)
(defconstant +icm-qhy+     #x0D)

;; Green Book DYUV 4-bit delta quantization table [MAME] *(unverified)*
(declaim (type (simple-array u8 (16)) *dyuv-delta*)
         (type (simple-array u32 (256)) *vdsc-clut*)
         (type (simple-array u32 (8)) *vdsc-mcr*)
         (type (simple-array u16 (16)) *vdsc-cursor-pat*)
         (type (simple-array u32 (768)) *line-a* *line-b*)
         (type (simple-array u8 (768)) *line-a-tr* *line-b-tr*))

(defparameter *dyuv-delta*
  (make-array 16 :element-type 'u8
              :initial-contents '(0 1 4 9 16 27 44 79 128 177 212 229 240 247 252 255)))

;; MCD212 host-visible registers (4FFFE0h..4FFFFFh)
(declaim (type u16 *vdsc-csr1r* *vdsc-csr1w* *vdsc-csr2r* *vdsc-csr2w*
               *vdsc-dcr1* *vdsc-dcr2* *vdsc-ddr1* *vdsc-ddr2*)
         (type u32 *vdsc-ica1* *vdsc-ica2* *vdsc-dca1* *vdsc-dca2*
               *vdsc-vsr1* *vdsc-vsr2* *vdsc-icm* *vdsc-tcr* *vdsc-tck-a* *vdsc-tck-b*
               *vdsc-mc-a* *vdsc-mc-b* *vdsc-dyuv-a* *vdsc-dyuv-b*
               *vdsc-backdrop* *vdsc-cursor-pos* *vdsc-cursor-ctrl* *vdsc-cursor-col*
               *vdsc-mf-a* *vdsc-mf-b* *vdsc-wf-a* *vdsc-wf-b*
               *vdsc-lines-drawn*)
         (type u8 *vdsc-rom-ovl* *vdsc-clut-bank* *vdsc-plane-order* *vdsc-hires*
               *vdsc-rl-a* *vdsc-rl-b* *vdsc-reg-da* *vdsc-reg-db*))

(defparameter *vdsc-csr1r* 0)
(defparameter *vdsc-csr1w* 0)
(defparameter *vdsc-csr2r* 0)
(defparameter *vdsc-csr2w* 0)
(defparameter *vdsc-dcr1* 0)
(defparameter *vdsc-dcr2* 0)
(defparameter *vdsc-ddr1* 0)
(defparameter *vdsc-ddr2* 0)
(defparameter *vdsc-ica1* #x00000400)
(defparameter *vdsc-ica2* #x00200400)
(defparameter *vdsc-dca1* #x00000400)
(defparameter *vdsc-dca2* #x00200400)
(defparameter *vdsc-vsr1* 0)
(defparameter *vdsc-vsr2* #x00200000)
(defparameter *vdsc-icm* 0)
(defparameter *vdsc-tcr* 0)
(defparameter *vdsc-tck-a* 0)
(defparameter *vdsc-tck-b* 0)
(defparameter *vdsc-mc-a* #xFFFFFF)
(defparameter *vdsc-mc-b* #xFFFFFF)
(defparameter *vdsc-dyuv-a* #x00108080)
(defparameter *vdsc-dyuv-b* #x00108080)
(defparameter *vdsc-backdrop* 0)
(defparameter *vdsc-cursor-pos* 0)
(defparameter *vdsc-cursor-ctrl* 0)
(defparameter *vdsc-cursor-col* #xFFFFFF)
(defparameter *vdsc-mf-a* 0)
(defparameter *vdsc-mf-b* 0)
(defparameter *vdsc-wf-a* 63)
(defparameter *vdsc-wf-b* 63)
(defparameter *vdsc-rom-ovl* 4)         ; First 4 bus cycles map System ROM at 000000h
(defparameter *vdsc-clut-bank* 0)
(defparameter *vdsc-plane-order* 0)     ; 0: A over B, 1: B over A
(defparameter *vdsc-hires* 0)           ; 0: 384x280, 1: 768x560
(defparameter *vdsc-rl-a* 0)            ; 1: RL3/RL7 active on Plane A
(defparameter *vdsc-rl-b* 0)            ; 1: RL3/RL7 active on Plane B
(defparameter *vdsc-reg-da* 0)
(defparameter *vdsc-reg-db* 0)
(defparameter *vdsc-lines-drawn* 0)
(defparameter *vdsc-clut* (make-array 256 :element-type 'u32 :initial-element 0))
(defparameter *vdsc-mcr* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *vdsc-cursor-pat* (make-array 16 :element-type 'u16 :initial-element 0))
(defparameter *line-a* (make-array 768 :element-type 'u32 :initial-element 0))
(defparameter *line-b* (make-array 768 :element-type 'u32 :initial-element 0))
(defparameter *line-a-tr* (make-array 768 :element-type 'u8 :initial-element 1))
(defparameter *line-b-tr* (make-array 768 :element-type 'u8 :initial-element 1))

(defun mcd212-reset ()
  (setq *vdsc-csr1r* 0 *vdsc-csr1w* 0 *vdsc-csr2r* 0 *vdsc-csr2w* 0
        *vdsc-dcr1* 0 *vdsc-dcr2* 0 *vdsc-ddr1* 0 *vdsc-ddr2* 0
        *vdsc-ica1* #x00000400 *vdsc-ica2* #x00200400
        *vdsc-dca1* #x00000400 *vdsc-dca2* #x00200400
        *vdsc-vsr1* 0 *vdsc-vsr2* #x00200000
        *vdsc-icm* 0 *vdsc-tcr* 0 *vdsc-tck-a* 0 *vdsc-tck-b* 0
        *vdsc-mc-a* #xFFFFFF *vdsc-mc-b* #xFFFFFF
        *vdsc-dyuv-a* #x00108080 *vdsc-dyuv-b* #x00108080
        *vdsc-backdrop* 0 *vdsc-cursor-pos* 0 *vdsc-cursor-ctrl* 0 *vdsc-cursor-col* #xFFFFFF
        *vdsc-mf-a* 0 *vdsc-mf-b* 0 *vdsc-wf-a* 63 *vdsc-wf-b* 63
        *vdsc-rom-ovl* 4 *vdsc-clut-bank* 0 *vdsc-plane-order* 0 *vdsc-hires* 0
        *vdsc-rl-a* 0 *vdsc-rl-b* 0 *vdsc-reg-da* 0 *vdsc-reg-db* 0
        *vdsc-lines-drawn* 0)
  (dotimes (i 256) (setf (aref *vdsc-clut* i) 0))
  (dotimes (i 8) (setf (aref *vdsc-mcr* i) 0))
  (dotimes (i 16) (setf (aref *vdsc-cursor-pat* i) 0))
  nil)

(defun mcd212-width () (if (= *vdsc-hires* 1) 768 384))
(defun mcd212-height ()
  (with-machine-model (cdi)
    (let ((h (model-value :vdisp-lines)))
      (declare (type u32 h))
      (if (= *vdsc-hires* 1) (* h 2) h))))

;;; ---- VRAM Byte Access (Bank 1 = Plane A, Bank 2 = Plane B) -----------------

(defun vdsc-vram-read8 (bank addr)
  (declare (type u8 bank) (type u32 addr))
  (let ((base (if (= bank 0) +ram-a-base+ +ram-b-base+)))
    (declare (type u32 base))
    (mem-read 8 (+ base (logand addr #x7FFFF)))))

(defun vdsc-vram-read32 (bank addr)
  (declare (type u8 bank) (type u32 addr))
  (let ((base (if (= bank 0) +ram-a-base+ +ram-b-base+)))
    (declare (type u32 base))
    (mem-read 32 (+ base (logand addr #x7FFFC)) :be)))

;;; ---- MCD212 Host Registers (004FFFE0h..004FFFFFh) --------------------------

(defun mcd212-read (off bytes)
  (declare (type u32 off bytes))
  (let* ((reg (logand off #x1E))
         (w (case reg
              (#x00 (prog1 *vdsc-csr2r*
                      (setq *vdsc-csr2r* (logandc2 *vdsc-csr2r* #x0003))
                      (scc-irq-clear +scc-irq-ext1+)))
              (#x02 *vdsc-dcr2*)
              (#x04 (ldb (byte 16 0) *vdsc-vsr2*))
              (#x06 *vdsc-ddr2*)
              (#x08 (ldb (byte 16 16) *vdsc-dca2*))
              (#x0A (ldb (byte 16 0) *vdsc-dca2*))
              (#x10 (prog1 *vdsc-csr1r*
                      (setq *vdsc-csr1r* (logandc2 *vdsc-csr1r* #x0003))
                      (scc-irq-clear +scc-irq-ext1+)))
              (#x12 *vdsc-dcr1*)
              (#x14 (ldb (byte 16 0) *vdsc-vsr1*))
              (#x16 *vdsc-ddr1*)
              (#x18 (ldb (byte 16 16) *vdsc-dca1*))
              (#x1A (ldb (byte 16 0) *vdsc-dca1*))
              (#x1C *vdsc-csr2r*)
              (#x1E *vdsc-csr1r*)
              (t 0))))
    (declare (type u32 reg) (type u16 w))
    (if (= bytes 1)
        (if (= (logand off 1) 0) (ldb (byte 8 8) w) (ldb (byte 8 0) w))
        w)))

(defun mcd212-write (off bytes v)
  (declare (type u32 off bytes v))
  (let ((reg (logand off #x1E))
        (w (if (= bytes 1)
               (if (= (logand off 1) 0) (ash (logand v #xFF) 8) (logand v #xFF))
               (logand v #xFFFF))))
    (declare (type u32 reg) (type u16 w))
    (case reg
      (#x00 (setq *vdsc-csr2w* w))
      (#x02 (setq *vdsc-dcr2* w
                  *vdsc-vsr2* (dpb (ldb (byte 6 0) w) (byte 6 16) *vdsc-vsr2*)))
      (#x04 (setq *vdsc-vsr2* (dpb w (byte 16 0) *vdsc-vsr2*)))
      (#x06 (setq *vdsc-ddr2* w
                  *vdsc-rl-b* (if (= (ldb (byte 2 8) w) 3) 1 0)))
      (#x08 (setq *vdsc-dca2* (dpb (logand w #x3F) (byte 16 16) *vdsc-dca2*)))
      (#x0A (setq *vdsc-dca2* (dpb w (byte 16 0) *vdsc-dca2*)))
      (#x10 (setq *vdsc-csr1w* w))
      (#x12 (setq *vdsc-dcr1* w
                  *vdsc-vsr1* (dpb (ldb (byte 6 0) w) (byte 6 16) *vdsc-vsr1*)
                  *vdsc-hires* (if (or (logbitp 9 w) (logbitp 10 w)) 1 0)))
      (#x14 (setq *vdsc-vsr1* (dpb w (byte 16 0) *vdsc-vsr1*)))
      (#x16 (setq *vdsc-ddr1* w
                  *vdsc-rl-a* (if (= (ldb (byte 2 8) w) 3) 1 0)))
      (#x18 (setq *vdsc-dca1* (dpb (logand w #x3F) (byte 16 16) *vdsc-dca1*)))
      (#x1A (setq *vdsc-dca1* (dpb w (byte 16 0) *vdsc-dca1*)))
      (#x1C (setq *vdsc-csr2w* w))
      (#x1E (setq *vdsc-csr1w* w))
      (t nil)))
  nil)

;;; ---- Internal Control Registers (written by ICA / DCA instructions 80h..FFh)

(defun vdsc-set-ctrl-reg (reg val)
  "Apply MCD212 internal display control register write (REG 00h..7Fh, VAL 24-bit)."
  (declare (type u8 reg) (type u32 val))
  (cond
    ;; CLUT entries 00h..3Fh (banked by *vdsc-clut-bank*, 4 banks x 64)
    ((< reg #x40)
     (let ((idx (+ (ash (logand *vdsc-clut-bank* 3) 6) reg)))
       (declare (type u32 idx))
       (setf (aref *vdsc-clut* idx) (logand val #xFFFFFF))))
    ((= reg #x40) (setq *vdsc-icm* val))
    ((= reg #x41) (setq *vdsc-tcr* val))
    ((= reg #x42) (setq *vdsc-plane-order* (ldb (byte 1 0) val)))
    ((= reg #x43) (setq *vdsc-clut-bank* (ldb (byte 2 0) val)))
    ((= reg #x44) (setq *vdsc-tck-a* (logand val #xFFFFFF)))
    ((= reg #x45) (setq *vdsc-tck-b* (logand val #xFFFFFF)))
    ((= reg #x46) (setq *vdsc-mc-a* (logand val #xFFFFFF)))
    ((= reg #x47) (setq *vdsc-mc-b* (logand val #xFFFFFF)))
    ((= reg #x48) (setq *vdsc-dyuv-a* (logand val #xFFFFFF)))
    ((= reg #x49) (setq *vdsc-dyuv-b* (logand val #xFFFFFF)))
    ((= reg #x4B) (setq *vdsc-cursor-pos* val))
    ((= reg #x4C) (setq *vdsc-cursor-ctrl* val))
    ((= reg #x4D)
     ;; Cursor pattern write: high 4 bits select row 0..15, low 16 bits pattern
     (setf (aref *vdsc-cursor-pat* (ldb (byte 4 16) val)) (ldb (byte 16 0) val)))
    ((= reg #x4E) (setq *vdsc-backdrop* (logand val #xFFFFFF)))
    ((= reg #x4F) (setq *vdsc-mf-a* val))
    ((= reg #x50) (setq *vdsc-mf-b* val))
    ((= reg #x51) (setq *vdsc-wf-a* (ldb (byte 6 0) val)))
    ((= reg #x52) (setq *vdsc-wf-b* (ldb (byte 6 0) val)))
    ((and (>= reg #x58) (< reg #x60))
     (setf (aref *vdsc-mcr* (- reg #x58)) val))
    (t nil))
  nil)

;;; ---- ICA / DCA Display Control Program Interpreter -------------------------

(defun vdsc-run-dcp (bank start-addr max-steps dca-p)
  "Execute MCD212 ICA (DCA-P=0) or DCA (DCA-P=1) program for BANK (0=A, 1=B).
   Returns updated DCP address. Instructions [MAME] mcd212.cpp *(unverified)*:
     00xxxxxx STOP; 10xxxxxx NOP; 20xxxxxx RELOAD DCP; 30xxxxxx RELOAD DCP+STOP;
     40xxxxxx RELOAD VSR; 50xxxxxx RELOAD VSR+STOP; 60xxxxxx INTERRUPT;
     70xxxxxx RELOAD DISPLAY PARAMS; 80..FFxxxxxx LOAD CONTROL REGISTER."
  (declare (type u8 bank dca-p) (type u32 start-addr max-steps))
  (let ((pc (logand start-addr #x7FFFC))
        (steps 0))
    (declare (type u32 pc steps))
    (loop while (< steps max-steps) do
      (let* ((cmd (vdsc-vram-read32 bank pc))
             (op (ldb (byte 8 24) cmd))
             (arg (ldb (byte 24 0) cmd)))
        (declare (type u32 cmd arg) (type u8 op))
        (setq pc (logand (+ pc 4) #x7FFFC)
              steps (+ steps 1))
        (cond
          ((>= op #x80)
           (vdsc-set-ctrl-reg (logand op #x7F) arg))
          ((= (logand op #xF0) #x00) (return))               ; STOP
          ((= (logand op #xF0) #x10) nil)                    ; NOP
          ((= (logand op #xF0) #x20)                         ; RELOAD DCP
           (setq pc (logand arg #x7FFFC)))
          ((= (logand op #xF0) #x30)                         ; RELOAD DCP & STOP
           (setq pc (logand arg #x7FFFC))
           (return))
          ((= (logand op #xF0) #x40)                         ; RELOAD VSR
           (if (= bank 0) (setq *vdsc-vsr1* arg) (setq *vdsc-vsr2* arg)))
          ((= (logand op #xF0) #x50)                         ; RELOAD VSR & STOP
           (if (= bank 0) (setq *vdsc-vsr1* arg) (setq *vdsc-vsr2* arg))
           (return))
          ((= (logand op #xF0) #x60)                         ; INTERRUPT
           (if (= bank 0)
               (setq *vdsc-csr1r* (logior *vdsc-csr1r* #x0002))
               (setq *vdsc-csr2r* (logior *vdsc-csr2r* #x0002)))
           (scc-irq-raise +scc-irq-ext1+))
          ((= (logand op #xF0) #x70)                         ; RELOAD DISPLAY PARAMS
           (let ((ddr (ldb (byte 16 0) arg)))
             (if (= bank 0)
                 (setq *vdsc-ddr1* ddr *vdsc-rl-a* (if (= (ldb (byte 2 8) ddr) 3) 1 0))
                 (setq *vdsc-ddr2* ddr *vdsc-rl-b* (if (= (ldb (byte 2 8) ddr) 3) 1 0)))))
          (t (when (= dca-p 1) (return))))))
    pc))

(defun mcd212-vblank-start ()
  "Start vertical blank: execute ICA1 and ICA2 if enabled in DCR1/DCR2."
  (setq *vdsc-csr1r* (logior *vdsc-csr1r* #x0001)
        *vdsc-csr2r* (logior *vdsc-csr2r* #x0001))
  (when (logbitp 9 *vdsc-dcr1*)
    (setq *vdsc-ica1* (vdsc-run-dcp 0 #x00000400 128 0)))
  (when (logbitp 9 *vdsc-dcr2*)
    (setq *vdsc-ica2* (vdsc-run-dcp 1 #x00000400 128 0)))
  nil)

;;; ---- Pixel Decoders: DYUV, CLUT4/7/8, RGB555, QHY, RL3/RL7 ----------------

(defun clamp-u8 (v)
  (declare (type s32 v))
  (cond ((< v 0) 0) ((> v 255) 255) (t (wrap 8 v))))

(defun yuv-to-rgb888 (y u v)
  "Convert CD-i Green Book Y, U, V (0..255, UV bias 128) to #x00RRGGBB."
  (declare (type u8 y u v))
  (let* ((yi (the s32 y))
         (ui (- (the s32 u) 128))
         (vi (- (the s32 v) 128))
         (r (clamp-u8 (+ yi (ash (* 351 vi) -8))))
         (g (clamp-u8 (- yi (ash (+ (* 86 ui) (* 179 vi)) -8))))
         (b (clamp-u8 (+ yi (ash (* 443 ui) -8)))))
    (declare (type s32 yi ui vi) (type u8 r g b))
    (logior (ash r 16) (ash g 8) b)))

(defun vdsc-decode-dyuv (bank vsr width out-buf)
  "Decode DYUV 4:2:2 scanline (2 bytes per 2 pixels) into OUT-BUF."
  (declare (type u8 bank) (type u32 vsr width) (type (simple-array u32 (768)) out-buf))
  (let* ((start (if (= bank 0) *vdsc-dyuv-a* *vdsc-dyuv-b*))
         (y (ldb (byte 8 16) start))
         (u (ldb (byte 8 8) start))
         (v (ldb (byte 8 0) start))
         (ptr vsr)
         (x 0))
    (declare (type u32 start ptr x) (type u8 y u v))
    (loop while (< x width) do
      (let* ((b0 (vdsc-vram-read8 bank ptr))
             (b1 (vdsc-vram-read8 bank (+ ptr 1)))
             (du (aref *dyuv-delta* (ldb (byte 4 4) b0)))
             (dy0 (aref *dyuv-delta* (ldb (byte 4 0) b0)))
             (dv (aref *dyuv-delta* (ldb (byte 4 4) b1)))
             (dy1 (aref *dyuv-delta* (ldb (byte 4 0) b1)))
             (u1 (wrap 8 (+ u du)))
             (v1 (wrap 8 (+ v dv)))
             (y0 (wrap 8 (+ y dy0)))
             (y1 (wrap 8 (+ y0 dy1)))
             (um (ash (+ (the u32 u) (the u32 u1)) -1))
             (vm (ash (+ (the u32 v) (the u32 v1)) -1)))
        (declare (type u8 b0 b1 du dy0 dv dy1 u1 v1 y0 y1) (type u32 um vm))
        (setf (aref out-buf x) (yuv-to-rgb888 y0 (wrap 8 um) (wrap 8 vm)))
        (when (< (+ x 1) width)
          (setf (aref out-buf (+ x 1)) (yuv-to-rgb888 y1 u1 v1)))
        (setq y y1 u u1 v v1 ptr (+ ptr 2) x (+ x 2))))
    ptr))

(defun vdsc-decode-rl7 (bank vsr width clut-off out-buf)
  "Decode RL7 (7-bit run-length) scanline: bit 7 set = run (next byte = count, 0=to EOL)."
  (declare (type u8 bank) (type u32 vsr width clut-off) (type (simple-array u32 (768)) out-buf))
  (let ((ptr vsr) (x 0))
    (declare (type u32 ptr x))
    (loop while (< x width) do
      (let ((b (vdsc-vram-read8 bank ptr)))
        (declare (type u8 b))
        (setq ptr (+ ptr 1))
        (if (logbitp 7 b)
            (let* ((cnt-raw (vdsc-vram-read8 bank ptr))
                   (cnt (if (= cnt-raw 0) (- width x) cnt-raw))
                   (col (aref *vdsc-clut* (logand (+ clut-off (logand b #x7F)) #xFF))))
              (declare (type u8 cnt-raw) (type u32 cnt col))
              (setq ptr (+ ptr 1))
              (dotimes (k cnt)
                (when (>= x width) (return))
                (setf (aref out-buf x) col)
                (setq x (+ x 1))))
            (progn
              (setf (aref out-buf x) (aref *vdsc-clut* (logand (+ clut-off b) #xFF)))
              (setq x (+ x 1))))))
    ptr))

(defun vdsc-decode-rl3 (bank vsr width clut-off out-buf)
  "Decode RL3 (3-bit high-res run-length) scanline into OUT-BUF."
  (declare (type u8 bank) (type u32 vsr width clut-off) (type (simple-array u32 (768)) out-buf))
  (let ((ptr vsr) (x 0))
    (declare (type u32 ptr x))
    (loop while (< x width) do
      (let ((b (vdsc-vram-read8 bank ptr)))
        (declare (type u8 b))
        (setq ptr (+ ptr 1))
        (if (logbitp 7 b)
            (let* ((cnt-raw (vdsc-vram-read8 bank ptr))
                   (cnt (if (= cnt-raw 0) (- width x) (* cnt-raw 2)))
                   (c0 (aref *vdsc-clut* (logand (+ clut-off (ldb (byte 3 4) b)) #xFF)))
                   (c1 (aref *vdsc-clut* (logand (+ clut-off (ldb (byte 3 0) b)) #xFF))))
              (declare (type u8 cnt-raw) (type u32 cnt c0 c1))
              (setq ptr (+ ptr 1))
              (dotimes (k cnt)
                (when (>= x width) (return))
                (setf (aref out-buf x) (if (= (logand k 1) 0) c0 c1))
                (setq x (+ x 1))))
            (let ((c0 (aref *vdsc-clut* (logand (+ clut-off (ldb (byte 3 4) b)) #xFF)))
                  (c1 (aref *vdsc-clut* (logand (+ clut-off (ldb (byte 3 0) b)) #xFF))))
              (declare (type u32 c0 c1))
              (setf (aref out-buf x) c0)
              (setq x (+ x 1))
              (when (< x width)
                (setf (aref out-buf x) c1)
                (setq x (+ x 1)))))))
    ptr))

(defun vdsc-decode-plane (bank icm rl-on vsr width out-buf tr-buf)
  "Decode one MCD212 plane (BANK 0=A, 1=B) according to ICM and RL-ON."
  (declare (type u8 bank icm rl-on) (type u32 vsr width)
           (type (simple-array u32 (768)) out-buf)
           (type (simple-array u8 (768)) tr-buf))
  (let ((clut-off (if (= bank 0) 0 128))
        (ptr vsr))
    (declare (type u32 clut-off ptr))
    (dotimes (x width) (setf (aref tr-buf x) 0))
    (cond
      ((= icm +icm-off+)
       (dotimes (x width) (setf (aref out-buf x) 0 (aref tr-buf x) 1)))
      ((and (= rl-on 1) (or (= icm +icm-clut7+) (= icm +icm-clut77+)))
       (setq ptr (vdsc-decode-rl7 bank vsr width clut-off out-buf)))
      ((and (= rl-on 1) (= icm +icm-clut4+))
       (setq ptr (vdsc-decode-rl3 bank vsr width clut-off out-buf)))
      ((= icm +icm-dyuv+)
       (setq ptr (vdsc-decode-dyuv bank vsr width out-buf)))
      ((= icm +icm-clut8+)
       (dotimes (x width)
         (setf (aref out-buf x) (aref *vdsc-clut* (vdsc-vram-read8 bank ptr)))
         (setq ptr (+ ptr 1))))
      ((or (= icm +icm-clut7+) (= icm +icm-clut77+))
       (dotimes (x width)
         (let ((b (vdsc-vram-read8 bank ptr)))
           (setf (aref out-buf x) (aref *vdsc-clut* (logand (+ clut-off (logand b #x7F)) #xFF))
                 (aref tr-buf x) (ldb (byte 1 7) b)))
         (setq ptr (+ ptr 1))))
      ((= icm +icm-clut4+)
       (let ((x 0))
         (declare (type u32 x))
         (loop while (< x width) do
           (let ((b (vdsc-vram-read8 bank ptr)))
             (setf (aref out-buf x) (aref *vdsc-clut* (logand (+ clut-off (ldb (byte 4 4) b)) #xFF)))
             (when (< (+ x 1) width)
               (setf (aref out-buf (+ x 1)) (aref *vdsc-clut* (logand (+ clut-off (ldb (byte 4 0) b)) #xFF)))))
           (setq ptr (+ ptr 1) x (+ x 2)))))
      ((= icm +icm-rgb555+)
       ;; RGB555 splits high byte in Bank 0 and low byte in Bank 1 [MAME] *(unverified)*
       (dotimes (x width)
         (let* ((hi (vdsc-vram-read8 0 ptr))
                (lo (vdsc-vram-read8 1 ptr))
                (w (logior (ash hi 8) lo))
                (r5 (ldb (byte 5 10) w))
                (g5 (ldb (byte 5 5) w))
                (b5 (ldb (byte 5 0) w))
                (r8 (logior (ash r5 3) (ash r5 -2)))
                (g8 (logior (ash g5 3) (ash g5 -2)))
                (b8 (logior (ash b5 3) (ash b5 -2))))
           (declare (type u8 hi lo r5 g5 b5 r8 g8 b8) (type u16 w))
           (setf (aref out-buf x) (logior (ash r8 16) (ash g8 8) b8)
                 (aref tr-buf x) (ldb (byte 1 15) w)))
         (setq ptr (+ ptr 1))))
      ((= icm +icm-qhy+)
       ;; QHY: Plane B provides high-res luminance quantization delta over Plane A
       (dotimes (x width)
         (let* ((q (vdsc-vram-read8 bank ptr))
                (base (aref *line-a* x))
                (d (- (the s32 (logand q #x0F)) 8))
                (r (clamp-u8 (+ (ldb (byte 8 16) base) d)))
                (g (clamp-u8 (+ (ldb (byte 8 8) base) d)))
                (b (clamp-u8 (+ (ldb (byte 8 0) base) d))))
           (declare (type u8 q r g b) (type u32 base) (type s32 d))
           (setf (aref out-buf x) (logior (ash r 16) (ash g 8) b)))
         (setq ptr (+ ptr 1))))
      (t
       (dotimes (x width) (setf (aref out-buf x) 0 (aref tr-buf x) 1))))
    ptr))

;;; ---- Plane Mixing, Transparency, Matte, Backdrop & Hardware Cursor ---------

(defun vdsc-pixel-transparent-p (mode col tr-bit key mask)
  "Evaluate MCD212 transparency control mode (TCR bits 3..0 or 11..8)."
  (declare (type u8 mode tr-bit) (type u32 col key mask))
  (let ((inv (logbitp 3 mode))
        (cond-hit
          (case (logand mode 7)
            (0 nil)                                          ; Always opaque
            (1 (= (logand col mask) (logand key mask)))      ; Colour key
            (2 (= tr-bit 1))                                 ; Transparency bit
            (3 nil)                                          ; Matte flag 0 (default off)
            (4 nil)                                          ; Matte flag 1
            (5 (or (= tr-bit 1) (= (logand col mask) (logand key mask))))
            (t t))))                                         ; Always transparent
    (if inv (not cond-hit) cond-hit)))

(defun vdsc-blend-weight (col wf)
  "Scale RGB888 COL by 6-bit MCD212 weight factor WF (0..63)."
  (declare (type u32 col wf))
  (let* ((r (ash (* (ldb (byte 8 16) col) wf) -6))
         (g (ash (* (ldb (byte 8 8) col) wf) -6))
         (b (ash (* (ldb (byte 8 0) col) wf) -6)))
    (declare (type u32 r g b))
    (logior (ash r 16) (ash g 8) b)))

(defun mcd212-render-line (line)
  "Execute DCA1/DCA2 and composite visible display line LINE into +screen-base+."
  (declare (type u32 line))
  (with-machine-model (cdi)
    (let ((vstart (model-value :vdisp-start))
          (vlines (model-value :vdisp-lines)))
      (declare (type u32 vstart vlines))
      (when (and (>= line vstart) (< line (+ vstart vlines)))
        (let* ((y (- line vstart))
               (w (mcd212-width))
               (icm-a (ldb (byte 4 0) *vdsc-icm*))
               (icm-b (ldb (byte 4 8) *vdsc-icm*))
               (tcr-a (ldb (byte 4 0) *vdsc-tcr*))
               (tcr-b (ldb (byte 4 8) *vdsc-tcr*))
               (mix-on (logbitp 22 *vdsc-tcr*))
               (cur-en (logbitp 23 *vdsc-cursor-ctrl*))
               (cur-x (ldb (byte 10 0) *vdsc-cursor-pos*))
               (cur-y (ldb (byte 10 12) *vdsc-cursor-pos*)))
          (declare (type u32 y w cur-x cur-y) (type u8 icm-a icm-b tcr-a tcr-b))
          ;; Run per-line DCA programs if enabled (DCR bit 8)
          (when (logbitp 8 *vdsc-dcr1*)
            (setq *vdsc-dca1* (vdsc-run-dcp 0 *vdsc-dca1* 8 1)))
          (when (logbitp 8 *vdsc-dcr2*)
            (setq *vdsc-dca2* (vdsc-run-dcp 1 *vdsc-dca2* 8 1)))
          ;; Decode Plane A and Plane B
          (setq *vdsc-vsr1* (vdsc-decode-plane 0 icm-a *vdsc-rl-a* *vdsc-vsr1* w *line-a* *line-a-tr*)
                *vdsc-vsr2* (vdsc-decode-plane 1 icm-b *vdsc-rl-b* *vdsc-vsr2* w *line-b* *line-b-tr*))
          ;; Composite scanline into XRGB8888 framebuffer
          (let ((row-ea (+ +screen-base+ (* y +screen-maxw+ 4))))
            (declare (type u32 row-ea))
            (dotimes (x w)
              (let* ((ca (aref *line-a* x))
                     (cb (aref *line-b* x))
                     (ta (vdsc-pixel-transparent-p tcr-a ca (aref *line-a-tr* x) *vdsc-tck-a* *vdsc-mc-a*))
                     (tb (vdsc-pixel-transparent-p tcr-b cb (aref *line-b-tr* x) *vdsc-tck-b* *vdsc-mc-b*))
                     (out *vdsc-backdrop*))
                (declare (type u32 ca cb out))
                (cond
                  ((and mix-on (not ta) (not tb))
                   (let* ((wa (vdsc-blend-weight ca *vdsc-wf-a*))
                          (wb (vdsc-blend-weight cb *vdsc-wf-b*))
                          (r (min 255 (+ (ldb (byte 8 16) wa) (ldb (byte 8 16) wb))))
                          (g (min 255 (+ (ldb (byte 8 8) wa) (ldb (byte 8 8) wb))))
                          (b (min 255 (+ (ldb (byte 8 0) wa) (ldb (byte 8 0) wb)))))
                     (setq out (logior (ash r 16) (ash g 8) b))))
                  ((= *vdsc-plane-order* 0)
                   (cond ((not ta) (setq out ca))
                         ((not tb) (setq out cb))))
                  (t
                   (cond ((not tb) (setq out cb))
                         ((not ta) (setq out ca)))))
                ;; 16x16 Hardware Cursor Overlay
                (when (and cur-en (>= y cur-y) (< y (+ cur-y 16))
                           (>= x cur-x) (< x (+ cur-x 16)))
                  (let ((pat (aref *vdsc-cursor-pat* (- y cur-y)))
                        (bit (- 15 (- x cur-x))))
                    (declare (type u16 pat) (type u32 bit))
                    (when (logbitp bit pat)
                      (setq out *vdsc-cursor-col*))))
                (mem-write 32 (+ row-ea (* x 4)) out :be))))
          (setq *vdsc-lines-drawn* (wrap 32 (+ *vdsc-lines-drawn* 1)))))))
  nil)
