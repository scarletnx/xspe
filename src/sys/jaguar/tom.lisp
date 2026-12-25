;;;; tom.lisp - Jaguar Tom custom chip ($F00000-$F0FFFF): MEMCON1/2, VMODE, BG, BORD1/2, VI/VC,
;;;;            INT1/2, PIT0/1, CLUT, OLP Object Processor (RGB16 & CRY16 -> 320x240), Blitter,
;;;;            4 KiB GPU SRAM ($F03000-$F03FFF), and clean JRISC GPU execution refusal.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.jaguar)

(declaim (type u32 *olp* *pit-cnt* *op-objects* *blits-run* *vi-irqs*
                   *gpu-flags* *gpu-ctrl* *gpu-pc*
                   *a1-base* *a1-flags* *a1-pixel* *a1-step*
                   *a2-base* *a2-flags* *a2-pixel* *a2-step*
                   *b-cmd* *b-count* *b-patd-hi* *b-patd-lo*
                   *line-obj-n* *line-mode* *line-varmod* *dram-seen-any*)
         (type (simple-array (unsigned-byte 16) (256)) *clut*)
         (type (simple-array (unsigned-byte 8) (4096)) *gpu-sram*)
         (type (simple-array (unsigned-byte 8) (512)) *dram-marks* *dram-seen*)
         (type (simple-array (unsigned-byte 8) (1)) *clut-marks* *objs-marks*)
         (type (simple-array u32 (128)) *line-objs*)
         (type (simple-array u32 (65)) *line-prog*))

(defparameter *pit-cnt* 0)
(defparameter *olp* 0)
(defparameter *op-objects* 0)
(defparameter *blits-run* 0)
(defparameter *vi-irqs* 0)
(defparameter *gpu-flags* 0)
(defparameter *gpu-ctrl* 0)
(defparameter *gpu-pc* 0)
;; Blitter state
(defparameter *a1-base* 0)
(defparameter *a1-flags* 0)
(defparameter *a1-pixel* 0)
(defparameter *a1-step* 0)
(defparameter *a2-base* 0)
(defparameter *a2-flags* 0)
(defparameter *a2-pixel* 0)
(defparameter *a2-step* 0)
(defparameter *b-cmd* 0)
(defparameter *b-count* 0)
(defparameter *b-patd-hi* 0)
(defparameter *b-patd-lo* 0)
(defparameter *clut* (make-array 256 :element-type '(unsigned-byte 16) :initial-element 0))
(defparameter *gpu-sram* (make-array 4096 :element-type '(unsigned-byte 8) :initial-element 0))
(defvar *dram-marks* (make-array 512 :element-type '(unsigned-byte 8) :initial-element 1))
(defvar *dram-seen* (make-array 512 :element-type '(unsigned-byte 8) :initial-element 0))
(defvar *clut-marks* (make-array 1 :element-type '(unsigned-byte 8) :initial-element 1))
(defvar *objs-marks* (make-array 1 :element-type '(unsigned-byte 8) :initial-element 1))
(defvar *line-objs* (make-array 128 :element-type 'u32 :initial-element 0))
(defvar *line-prog* (make-array 65 :element-type 'u32 :initial-element 0))
(defparameter *line-obj-n* 0)
(defparameter *line-mode* 0)
(defparameter *line-varmod* 0)
(defparameter *dram-seen-any* 0)
(define-run-variables *dram-marks* *dram-seen* *clut-marks* *objs-marks*
  *line-objs* *line-prog* *line-obj-n* *line-mode* *line-varmod* *dram-seen-any*)

;;; The registers and the CLUT, 16 bits each. $3000-$3FFF is the GPU's SRAM and no register (the bus map below).
;;; A 32-bit register is two, the high word first (but OLP's).
(defdevice tom :size #x10000 :width 16)
(defdevreg tom memcon1 #x0000 :var *memcon1* :reset #x1861) ; bit 0 ROMHI=1 after boot (0 when Boot ROM overlays $000000)
(defdevreg tom memcon2 #x0002 :var *memcon2* :reset #x35CC)
(defdevreg tom hc      #x0004 :var *hc*)
(defdevreg tom vc      #x0006 :var *vc*)
;; OLP is low-word at $F00020, high-word at $F00022 (68000 swaps words before writing)
(defdevreg tom olp-low  #x0020 :place (ldb (byte 16 0) *olp*) :keep #xFFF8)
(defdevreg tom olp-high #x0022 :place (ldb (byte 16 16) *olp*) :keep #x00FF)
(defdevreg tom obf     #x0026 :var *obf* :access :wo)
(defdevreg tom vmode   #x0028 :var *vmode*)
(defdevreg tom bord1   #x002A :var *bord1*)
(defdevreg tom bord2   #x002C :var *bord2*)
(defdevreg tom vi      #x004E :var *vi* :reset #xFFFF)
(defdevreg tom pit0    #x0050 :var *pit0* :access :wo)
(defdevreg tom pit1    #x0052 :var *pit1* :access :wo :write ((setq *pit-cnt* v)))
(defdevreg tom bg      #x0058 :var *bg*)
;; INT1: a read gives the pending bits; a write stores the enables, and bits 8-12 clear pending ones
(defdevreg tom int1-pending #x00E0 :var *int1-pend* :access :ro)
(defdevreg tom int1-control #x00E0 :var *int1-enable* :access :wo :keep #x001F
  :write ((setq *int1-pend* (logand *int1-pend* (logxor #xFFFF (ldb (byte 5 8) v))))
          (tom-update-irq)))
(defdevreg tom int2    #x00E2 :access :wo :keep 0 :write ((tom-update-irq))) ; interrupt resume acknowledge
(defdevreg tom clut    (#x0400 :count 256 :stride 2) :place (aref *clut* i)
  :write ((setf (aref *clut-marks* 0) 1)))
;; GPU control registers ($F02100-$F0211F); G_CTRL's bit 0 is GO, which nothing runs yet
(defdevreg tom gpu-flags-high #x2100 :place (ldb (byte 16 16) *gpu-flags*))
(defdevreg tom gpu-flags-low  #x2102 :place (ldb (byte 16 0) *gpu-flags*))
(defdevreg tom gpu-pc-high #x2110 :place (ldb (byte 16 16) *gpu-pc*))
(defdevreg tom gpu-pc-low  #x2112 :place (ldb (byte 16 0) *gpu-pc*))
(defdevreg tom gpu-ctrl-high #x2114 :place (ldb (byte 16 16) *gpu-ctrl*))
(defdevreg tom gpu-ctrl-low  #x2116 :place (ldb (byte 16 0) *gpu-ctrl*) :keep #xFFFE
  :write ((when (/= (logand v 1) 0)
            (setq *jrisc-refusals* (+ *jrisc-refusals* 1)
                  *jag-stop* 2)
            (say 0 "jaguar: Tom JRISC GPU execution (G_CTRL GO=1, G_PC 0x"
                 (hex *gpu-pc* 6) ") is not described yet"))))
;; Blitter registers ($F02200-$F0229F)
(defdevreg tom a1-base-high #x2200 :place (ldb (byte 16 16) *a1-base*))
(defdevreg tom a1-base-low  #x2202 :place (ldb (byte 16 0) *a1-base*))
(defdevreg tom a1-flags-high #x2204 :place (ldb (byte 16 16) *a1-flags*) :access :wo)
(defdevreg tom a1-flags-low  #x2206 :place (ldb (byte 16 0) *a1-flags*) :access :wo)
(defdevreg tom a1-pixel-high #x220C :place (ldb (byte 16 16) *a1-pixel*))
(defdevreg tom a1-pixel-low  #x220E :place (ldb (byte 16 0) *a1-pixel*))
(defdevreg tom a1-step-high #x2210 :place (ldb (byte 16 16) *a1-step*) :access :wo)
(defdevreg tom a1-step-low  #x2212 :place (ldb (byte 16 0) *a1-step*) :access :wo)
(defdevreg tom a2-base-high #x2224 :place (ldb (byte 16 16) *a2-base*) :access :wo)
(defdevreg tom a2-base-low  #x2226 :place (ldb (byte 16 0) *a2-base*) :access :wo)
(defdevreg tom a2-flags-high #x2228 :place (ldb (byte 16 16) *a2-flags*) :access :wo)
(defdevreg tom a2-flags-low  #x222A :place (ldb (byte 16 0) *a2-flags*) :access :wo)
(defdevreg tom a2-pixel-high #x2230 :place (ldb (byte 16 16) *a2-pixel*) :access :wo)
(defdevreg tom a2-pixel-low  #x2232 :place (ldb (byte 16 0) *a2-pixel*) :access :wo)
(defdevreg tom a2-step-high #x2234 :place (ldb (byte 16 16) *a2-step*) :access :wo)
(defdevreg tom a2-step-low  #x2236 :place (ldb (byte 16 0) *a2-step*) :access :wo)
(defdevreg tom b-cmd-high #x2238 :place (ldb (byte 16 16) *b-cmd*) :access :wo)
;; B_CMD: a write of the low word runs the blit; read, bit 0 = 1 is idle
(defdevreg tom b-status   #x223A :access :ro :read 1)
(defdevreg tom b-cmd-low  #x223A :access :wo :keep 0 :write ((blitter-run (logior (logand *b-cmd* #xFFFF0000) v))))
(defdevreg tom b-count-high #x223C :place (ldb (byte 16 16) *b-count*) :access :wo)
(defdevreg tom b-count-low  #x223E :place (ldb (byte 16 0) *b-count*) :access :wo)
(defdevreg tom b-patd-hi-high #x2268 :place (ldb (byte 16 16) *b-patd-hi*) :access :wo)
(defdevreg tom b-patd-hi-low  #x226A :place (ldb (byte 16 0) *b-patd-hi*) :access :wo)
(defdevreg tom b-patd-lo-high #x226C :place (ldb (byte 16 16) *b-patd-lo*) :access :wo)
(defdevreg tom b-patd-lo-low  #x226E :place (ldb (byte 16 0) *b-patd-lo*) :access :wo)
(define-device-access tom :read tom-reg-read :write tom-reg-write)

(define-picture-rows tom-rows
  :isa isa.tomvid:screen :step isa.tomvid:screen-step :state (isa.tomvid:make-screen)
  :size (+screen-w+ +screen-h+)
  :x isa.tomvid::x :y isa.tomvid::y :colour isa.tomvid::rgb
  :program (65 k (aref *line-prog* k))
  :idle 0
  :values ((isa.tomvid::bg *bg*)
           (isa.tomvid::mode *line-mode*)
           (isa.tomvid::varmod *line-varmod*))
  :memories ((isa.tomvid::dram 524288 i (mem-read 32 (+ +dram-base+ (ash i 2)) :be)
                               :page 1024 :marks *dram-marks* :copies 768
                               :seen (p (/= (aref *dram-seen* p) 0)))
             (isa.tomvid::clut 256 i (aref *clut* i)
                               :page 256 :marks *clut-marks* :copies 64)
             (isa.tomvid::objs 128 i (aref *line-objs* i)
                               :page 128 :marks *objs-marks* :copies 256
                               :seen (p (> *line-obj-n* 0)))))

(defun tom-reset ()
  (tom-registers-reset)
  (setq *pit-cnt* 0 *olp* 0
        *op-objects* 0 *blits-run* 0 *vi-irqs* 0 *jrisc-refusals* 0
        *gpu-flags* 0 *gpu-ctrl* 0 *gpu-pc* 0
        *a1-base* 0 *a1-flags* 0 *a1-pixel* 0 *a1-step* 0
        *a2-base* 0 *a2-flags* 0 *a2-pixel* 0 *a2-step* 0
        *b-cmd* 0 *b-count* 0 *b-patd-hi* 0 *b-patd-lo* 0
        *line-obj-n* 0 *line-mode* 0 *line-varmod* 0 *dram-seen-any* 0)
  (dotimes (i 256) (setf (aref *clut* i) 0))
  (dotimes (i 4096) (setf (aref *gpu-sram* i) 0))
  (dotimes (i 512) (setf (aref *dram-marks* i) 1 (aref *dram-seen* i) 0))
  (setf (aref *clut-marks* 0) 1 (aref *objs-marks* 0) 1)
  (dotimes (i 128) (setf (aref *line-objs* i) 0))
  (dotimes (i 65) (setf (aref *line-prog* i) 0))
  (setf (aref *line-prog* 0) isa.tomvid:+op-bg-off+)
  (dotimes (y +screen-h+) (tom-rows-line y))
  nil)

;;; ---- Interrupt controller (INT1/INT2 -> MC68000 IPL 2, user vector $40) --------------------

(defun tom-update-irq ()
  "Drive MC68000 IPL level 2 when any enabled Tom/Jerry IRQ source is pending."
  (if (/= (logand *int1-pend* *int1-enable*) 0)
      (setf (m68k-irq *cpu*) 2
            (m68k-ivec *cpu*) +tom-vector+)
      (setf (m68k-irq *cpu*) 0))
  nil)

(defun tom-raise-irq (mask)
  (declare (type u16 mask))
  (setq *int1-pend* (logior *int1-pend* (logand mask #x001F)))
  (tom-update-irq)
  nil)

(defun tom-step-pit ()
  "Tick Tom programmable timer (PIT0/PIT1) once per scanline."
  (when (and (> *pit0* 0) (> *pit1* 0))
    (if (> *pit-cnt* 0)
        (setq *pit-cnt* (- *pit-cnt* 1))
        (progn
          (setq *pit-cnt* *pit1*)
          (tom-raise-irq #x0008))))     ; bit 3: Tom PIT IRQ
  nil)

;;; ---- Jaguar RGB16 (R5-B5-G6) & CRY16 color conversion --------------------------------------

(defun rgb16-to-rgb888 (c)
  "Convert Jaguar 16-bit RGB16 (bits 15..11 R5, 10..6 B5, 5..0 G6) to #x00RRGGBB."
  (declare (type u16 c))
  (let* ((r5 (ldb (byte 5 11) c))
         (b5 (ldb (byte 5 6) c))
         (g6 (ldb (byte 6 0) c))
         (r (logior (ash r5 3) (ash r5 -2)))
         (g (logior (ash g6 2) (ash g6 -4)))
         (b (logior (ash b5 3) (ash b5 -2))))
    (declare (type u8 r5 b5 g6 r g b))
    (logior (ash r 16) (ash g 8) b)))

(defun cry16-to-rgb888 (c)
  "Convert Jaguar 16-bit CRY (bits 15..12 red chroma, 11..8 green chroma, 7..0 Y) to #x00RRGGBB."
  (declare (type u16 c))
  (let* ((cr (ldb (byte 4 12) c))
         (cg (ldb (byte 4 8) c))
         (y  (ldb (byte 8 0) c))
         (cb (if (> cr cg) cr cg))
         (rc (if (>= cr 8) 255 (* cr 34)))
         (gc (if (>= cg 8) 255 (* cg 34)))
         (bc (if (<= cb 8) 255 (* (- 15 cb) 36)))
         (r  (floor (* rc y) 255))
         (g  (floor (* gc y) 255))
         (b  (floor (* bc y) 255)))
    (declare (type u8 cr cg y cb) (type u32 rc gc bc r g b))
    (logior (ash (logand r #xFF) 16) (ash (logand g #xFF) 8) (logand b #xFF))))

;;; ---- Tom Object Processor (bitmap, branch, GPU, stop objects -> 320x240) -------------------

(defun dram-r32 (addr)
  (declare (type u32 addr))
  (mem-read 32 (+ +dram-base+ (logand addr #x1FFFFC))))

(defun dram-w32 (addr v)
  (declare (type u32 addr v))
  (mark-picture-page *dram-marks* 1024 (ash (logand addr #x1FFFFC) -2))
  (mem-write 32 (+ +dram-base+ (logand addr #x1FFFFC)) v)
  nil)

(defun dram-r16 (addr)
  (declare (type u32 addr))
  (mem-read 16 (+ +dram-base+ (logand addr #x1FFFFE))))

(defun dram-w16 (addr v)
  (declare (type u32 addr) (type u16 v))
  (mark-picture-page *dram-marks* 1024 (ash (logand addr #x1FFFFE) -2))
  (mem-write 16 (+ +dram-base+ (logand addr #x1FFFFE)) v)
  nil)

(defun dram-r8 (addr)
  (declare (type u32 addr))
  (mem-read 8 (+ +dram-base+ (logand addr #x1FFFFF))))

(defun dram-w8 (addr v)
  (declare (type u32 addr) (type u8 v))
  (mark-picture-page *dram-marks* 1024 (ash (logand addr #x1FFFFF) -2))
  (mem-write 8 (+ +dram-base+ (logand addr #x1FFFFF)) v)
  nil)

(defun op-latch-bitmap (data-addr xpos depth pitch iwidth trans)
  "record an active Object Processor bitmap span for the current scanline's pixel program"
  (declare (type u32 data-addr iwidth) (type s32 xpos) (type u8 depth pitch trans))
  (let ((base-op (cond ((= depth 3) isa.tomvid:+op-clut8+)
                       ((= depth 4) isa.tomvid:+op-pix16+)
                       ((= depth 5) isa.tomvid:+op-rgb24+)
                       (t 0)))
        (px-per-phr (cond ((= depth 3) 8) ((= depth 4) 4) ((= depth 5) 2) (t 0))))
    (declare (type u32 base-op px-per-phr))
    (when (and (/= base-op 0) (> iwidth 0) (< *line-obj-n* isa.tomvid:+max-objs+)
               (< xpos +screen-w+) (> (+ xpos (* (the s32 iwidth) (the s32 px-per-phr))) 0))
      (let* ((slot *line-obj-n*)
             (p (if (= pitch 0) 1 pitch))
             (step (ash p 3))
             (xbiased (logand (+ xpos 2048) #xFFF))
             (w0 (logior xbiased (ash (logand iwidth #x3FF) 12) (ash p 22) (ash (logand trans 1) 25)))
             (w1 (logand (ash data-addr -3) #x3FFFF))
             (src (logand data-addr #x1FFFF8)))
        (declare (type u32 slot p step xbiased w0 w1 src))
        (setf (aref *line-objs* (ash slot 1)) w0
              (aref *line-objs* (+ (ash slot 1) 1)) w1
              (aref *line-prog* (+ slot 1)) (logior base-op slot)
              (aref *objs-marks* 0) 1
              *line-obj-n* (+ slot 1)
              *dram-seen-any* 1)
        (dotimes (phr iwidth)
          (setf (aref *dram-seen* (ash src -12)) 1)
          (setq src (logand (+ src step) #x1FFFF8))))))
  nil)

(defun tom-walk-op (y)
  "Walk the Tom Object Processor list from *OLP* for visible display line Y."
  (declare (type u32 y))
  (when (or (= (logand *vmode* 1) 0) (= *olp* 0) (>= *olp* +dram-size+))
    (return-from tom-walk-op nil))
  (let ((addr (logand *olp* #x1FFFF8))
        (steps 0))
    (declare (type u32 addr steps))
    (loop
      (when (or (>= steps 256) (>= addr +dram-size+)) (return))
      (setq steps (+ steps 1))
      (let* ((p0-hi (dram-r32 addr))
             (p0-lo (dram-r32 (wrap 32 (+ addr 4))))
             (otype (logand p0-lo 7)))
        (declare (type u32 p0-hi p0-lo) (type u8 otype))
        (cond
          ;; TYPE 4: Stop Object
          ((= otype 4)
           (when (/= (logand p0-lo 8) 0)
             (tom-raise-irq #x0004))    ; bit 2: Object Processor IRQ
           (return))
          ;; TYPE 3: Branch Object
          ((= otype 3)
           (let* ((ypos (ldb (byte 11 3) p0-lo))
                  (cc   (ldb (byte 3 14) p0-lo))
                  (link (ash (logior (ash (logand p0-hi #x7FF) 8) (ldb (byte 8 24) p0-lo)) 3))
                  (take (case cc
                          (0 (or (= ypos #x7FF) (= *vc* ypos)))
                          (1 (> *vc* ypos))
                          (2 (< *vc* ypos))
                          (3 (/= *obf* 0))
                          (t nil))))
             (declare (type u32 ypos link) (type u8 cc))
             (setq addr (if take (logand link #x1FFFF8) (logand (+ addr 8) #x1FFFF8)))))
          ;; TYPE 2: GPU Interrupt Object
          ((= otype 2)
           (tom-raise-irq #x0002)
           (setq addr (logand (+ addr 8) #x1FFFF8)))
          ;; TYPE 0 (Bitmap) or TYPE 1 (Scaled Bitmap)
          ((or (= otype 0) (= otype 1))
           (let* ((ypos   (ldb (byte 11 3) p0-lo))
                  (height (ldb (byte 10 14) p0-lo))
                  (link   (ash (logior (ash (logand p0-hi #x7FF) 8) (ldb (byte 8 24) p0-lo)) 3))
                  (data-p (ldb (byte 21 11) p0-hi))
                  (p1-hi  (dram-r32 (wrap 32 (+ addr 8))))
                  (p1-lo  (dram-r32 (wrap 32 (+ addr 12))))
                  (xr     (ldb (byte 12 0) p1-lo))
                  (xpos   (if (>= xr 2048) (- xr 4096) xr))
                  (depth  (ldb (byte 3 12) p1-lo))
                  (pitch  (ldb (byte 3 15) p1-lo))
                  (dwidth (ldb (byte 10 18) p1-lo))
                  (iwidth (logior (ash (logand p1-hi #x3F) 4) (ldb (byte 4 28) p1-lo)))
                  (trans  (ldb (byte 1 15) p1-hi)))
             (declare (type u32 ypos height link data-p p1-hi p1-lo xr dwidth iwidth)
                      (type s32 xpos) (type u8 depth pitch trans))
             (when (and (> height 0) (>= *vc* ypos))
               (setq *op-objects* (+ *op-objects* 1))
               (op-latch-bitmap (ash data-p 3) xpos depth pitch iwidth trans)
               ;; Hardware OP mutates DATA += DWIDTH and HEIGHT -= 1 in Phrase 0
               (let* ((nh (- height 1))
                      (nd (logand (+ data-p dwidth) #x1FFFFF))
                      (new-hi (logior (ash nd 11) (logand p0-hi #x7FF)))
                      (new-lo (logior (logand p0-lo #xFF003FFF) (ash nh 14))))
                 (declare (type u32 nh nd new-hi new-lo))
                 (dram-w32 addr new-hi)
                 (dram-w32 (wrap 32 (+ addr 4)) new-lo)))
             (if (= link 0)
                 (return)
                 (setq addr (logand link #x1FFFF8)))))
          (t (return))))))
  nil)

(defun tom-render-line (scanline)
  "Update VC, fire VI IRQ if VC == VI, and latch visible scanline for CPU and GPU presentation."
  (declare (type u32 scanline))
  (setq *vc* (logand (* scanline 2) #x7FF))
  (when (and (> *vi* 0) (= *vc* (logand *vi* #x7FF)))
    (setq *vi-irqs* (+ *vi-irqs* 1))
    (tom-raise-irq #x0001))             ; bit 0: Video VI IRQ
  (when (and (>= scanline +vdisp-start+) (< scanline (+ +vdisp-start+ +screen-h+)))
    (let ((y (- scanline +vdisp-start+)))
      (declare (type u32 y))
      (when (/= *dram-seen-any* 0)
        (dotimes (p 512) (setf (aref *dram-seen* p) 0))
        (setq *dram-seen-any* 0))
      (setq *line-obj-n* 0
            *line-mode* (ldb (byte 2 1) *vmode*)
            *line-varmod* (ldb (byte 1 8) *vmode*))
      (setf (aref *line-prog* 0)
            (if (/= (logand *vmode* 1) 0) isa.tomvid:+op-bg-on+ isa.tomvid:+op-bg-off+))
      (tom-walk-op y)
      (loop for k from (+ *line-obj-n* 1) below isa.tomvid:+screen-steps+ do
        (setf (aref *line-prog* k) isa.tomvid:+op-idle+))
      (tom-rows-line y)))
  nil)

;;; ---- Tom Blitter ($F02200-$F0229F): basic A1/A2/B_CMD fill & copy --------------------------

(defun blitter-decode-width (flags)
  "Decode Jaguar Blitter floating-point width field (bits 14..9: 4-bit exp, 2-bit mantissa)."
  (declare (type u32 flags))
  (let ((wfield (ldb (byte 6 9) flags)))
    (declare (type u32 wfield))
    (if (= wfield 0)
        320
        (let ((exp (ldb (byte 4 2) wfield))
              (man (ldb (byte 2 0) wfield)))
          (declare (type u32 exp man))
          (ash (logior 4 man) (if (>= exp 2) (- exp 2) 0))))))

(defun blitter-run (cmd)
  "Execute basic synchronous Tom Blitter fill (PATDSEL) or copy (SRCEN) on A1/A2."
  (declare (type u32 cmd))
  (setq *b-cmd* cmd
        *blits-run* (+ *blits-run* 1))
  (let* ((inner (ldb (byte 16 0) *b-count*))
         (outer (ldb (byte 16 16) *b-count*))
         (lines (if (= outer 0) 1 outer))
         (a1-depth (ldb (byte 3 3) *a1-flags*))
         (a1-bpp (cond ((= a1-depth 3) 1) ((= a1-depth 5) 4) (t 2)))
         (a1-w (blitter-decode-width *a1-flags*))
         (a2-w (blitter-decode-width *a2-flags*))
         (a1x (sext 16 (ldb (byte 16 0) *a1-pixel*)))
         (a1y (sext 16 (ldb (byte 16 16) *a1-pixel*)))
         (a2x (sext 16 (ldb (byte 16 0) *a2-pixel*)))
         (a2y (sext 16 (ldb (byte 16 16) *a2-pixel*)))
         (a1sx (sext 16 (ldb (byte 16 0) *a1-step*)))
         (a1sy (sext 16 (ldb (byte 16 16) *a1-step*)))
         (a2sx (sext 16 (ldb (byte 16 0) *a2-step*)))
         (a2sy (sext 16 (ldb (byte 16 16) *a2-step*)))
         (srcen (/= (logand cmd #x00000001) 0))
         (upda1 (/= (logand cmd #x00000200) 0))
         (upda2 (/= (logand cmd #x00000400) 0))
         (pat16 (logand *b-patd-lo* #xFFFF))
         (pat32 *b-patd-lo*))
    (declare (type u32 inner outer lines a1-bpp a1-w a2-w pat32)
             (type u16 pat16) (type u8 a1-depth)
             (type s32 a1x a1y a2x a2y a1sx a1sy a2sx a2sy))
    (dotimes (row lines)
      (dotimes (col inner)
        (let ((dst (wrap 32 (+ *a1-base* (* (+ a1x (* a1y a1-w)) a1-bpp))))
              (src (wrap 32 (+ *a2-base* (* (+ a2x (* a2y a2-w)) a1-bpp)))))
          (declare (type u32 dst src))
          (cond
            ((= a1-bpp 1)
             (let ((v (if srcen (dram-r8 src) (logand pat16 #xFF))))
               (declare (type u8 v))
               (dram-w8 dst v)))
            ((= a1-bpp 4)
             (let ((v (if srcen (dram-r32 src) pat32)))
               (declare (type u32 v))
               (dram-w32 dst v)))
            (t
             (let ((v (if srcen (dram-r16 src) pat16)))
               (declare (type u16 v))
               (dram-w16 dst v)))))
        (setq a1x (+ a1x 1) a2x (+ a2x 1)))
      (if upda1
          (setq a1x (+ a1x a1sx) a1y (+ a1y a1sy))
          (setq a1x (- a1x inner) a1y (+ a1y 1)))
      (if upda2
          (setq a2x (+ a2x a2sx) a2y (+ a2y a2sy))
          (setq a2x (- a2x inner) a2y (+ a2y 1))))
    (setq *a1-pixel* (logior (ash (logand a1y #xFFFF) 16) (logand a1x #xFFFF))
          *a2-pixel* (logior (ash (logand a2y #xFFFF) 16) (logand a2x #xFFFF))))
  nil)

;;; ---- Tom MMIO register & GPU SRAM access ($F00000-$F0FFFF) ---------------------------------

(defun gpu-sram-w8 (off v)
  (declare (type u32 off) (type u8 v))
  (setf (aref *gpu-sram* (logand off #xFFF)) v)
  nil)

(defun gpu-sram-r16 (off)
  (declare (type u32 off))
  (logior (ash (aref *gpu-sram* off) 8) (aref *gpu-sram* (+ off 1))))

(defun gpu-sram-w16 (off v)
  (declare (type u32 off) (type u16 v))
  (setf (aref *gpu-sram* off) (ldb (byte 8 8) v)
        (aref *gpu-sram* (+ off 1)) (ldb (byte 8 0) v))
  nil)

;; The GPU's SRAM lies in the middle of the registers, as Jerry's does (jerry.lisp): TOM-READ16 and TOM-WRITE16 take the
;; offset from $F00000, the bytes are the board's.
(defbusmap tom (:bits 16 :sizes (8 16) :order :be :aligned :even :open 0)
  (gpu-sram  #x3000 #x1000  :read (gpu-sram-r16 off) :write (gpu-sram-w16 off v) :sizes (16))
  (registers #x0000 #x10000 :read (tom-reg-read off) :write (tom-reg-write off v) :sizes (16)))

(defun tom-read32 (off)
  (declare (type u32 off))
  (logior (ash (tom-read16 off) 16) (tom-read16 (+ off 2))))

(defun tom-write32 (off v)
  (declare (type u32 off v))
  (tom-write16 off (ldb (byte 16 16) v))
  (tom-write16 (+ off 2) (ldb (byte 16 0) v))
  nil)
