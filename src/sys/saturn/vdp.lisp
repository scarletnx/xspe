;;;; vdp.lisp - Saturn VDP1 (command processor & sprite/polygon framebuffer) and VDP2 (registers; its picture is src/isa/satvdp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; BY HAND (#4131): a device's registers decoded by a case. Wanted: DEFDEVREG (src/core/devreg.lisp).

(in-package :sys.saturn)

(declaim (type u32 *screen-w* *screen-h* *vdp1-cmds-run*)
         (type u16 *vdp1-tvmr* *vdp1-fbcr* *vdp1-ptmr* *vdp1-ewdr* *vdp1-ewlr* *vdp1-ewrr*
               *vdp1-edsr* *vdp1-lopr* *vdp1-copr* *vdp2-tvmd*)
         (type (signed-byte 32) *vdp1-local-x* *vdp1-local-y* *vdp1-clip-x2* *vdp1-clip-y2*)
         (type (simple-array (unsigned-byte 16) (256)) *vdp2-regs*))

(defparameter *screen-w* 320)
(defparameter *screen-h* 224)
(defparameter *vdp1-cmds-run* 0)

(defparameter *vdp1-tvmr* 0)
(defparameter *vdp1-fbcr* 0)
(defparameter *vdp1-ptmr* 0)
(defparameter *vdp1-ewdr* 0)
(defparameter *vdp1-ewlr* 0)
(defparameter *vdp1-ewrr* #x50DF)
(defparameter *vdp1-edsr* 0)
(defparameter *vdp1-lopr* 0)
(defparameter *vdp1-copr* 0)
(defparameter *vdp1-local-x* 0)
(defparameter *vdp1-local-y* 0)
(defparameter *vdp1-clip-x2* 319)
(defparameter *vdp1-clip-y2* 223)

(defparameter *vdp2-tvmd* 0)
(defparameter *vdp2-regs* (make-array 256 :element-type '(unsigned-byte 16) :initial-element 0))

(defun vdp-reset ()
  (setq *screen-w* 320 *screen-h* 224 *vdp1-cmds-run* 0
        *vdp1-tvmr* 0 *vdp1-fbcr* 0 *vdp1-ptmr* 0 *vdp1-ewdr* 0 *vdp1-ewlr* 0 *vdp1-ewrr* #x50DF
        *vdp1-edsr* 0 *vdp1-lopr* 0 *vdp1-copr* 0
        *vdp1-local-x* 0 *vdp1-local-y* 0 *vdp1-clip-x2* 319 *vdp1-clip-y2* 223
        *vdp2-tvmd* 0)
  (dotimes (i 256) (setf (aref *vdp2-regs* i) 0))
  nil)

(defun bgr555-to-rgb888 (c)
  "Convert Saturn 15-bit BGR555 colour to 24-bit #x00RRGGBB."
  (declare (type u16 c))
  (let* ((r5 (ldb (byte 5 0) c))
         (g5 (ldb (byte 5 5) c))
         (b5 (ldb (byte 5 10) c))
         (r (logior (ash r5 3) (ash r5 -2)))
         (g (logior (ash g5 3) (ash g5 -2)))
         (b (logior (ash b5 3) (ash b5 -2))))
    (declare (type u8 r5 g5 b5 r g b))
    (logior (ash r 16) (ash g 8) b)))

;;; what a command draws is VDP1-SETUP, VDP1-ROW and VDP1-PIXEL's (src/isa/satvdp/vdp1.lisp)
(declaim (type vdp1 *vdp1*))
(defparameter *vdp1* (make-vdp1))

(defun vdp1-now ()
  "the drawing with the local coordinates and the clip rectangle that the command table has set so far"
  (declare (values vdp1))
  (setf (vdp1-local-x *vdp1*) (wrap 32 *vdp1-local-x*) (vdp1-local-y *vdp1*) (wrap 32 *vdp1-local-y*)
        (vdp1-clip-x *vdp1*) (wrap 32 *vdp1-clip-x2*) (vdp1-clip-y *vdp1*) (wrap 32 *vdp1-clip-y2*))
  *vdp1*)

(defun vdp1-exec ()
  "Execute VDP1 command table starting at VRAM offset 0."
  (vdp1-erase (vdp1-now) (wrap 16 *screen-w*) (wrap 16 *screen-h*) *vdp1-ewdr*)
  (setq *vdp1-edsr* (logand *vdp1-edsr* #xFFFD))
  (let ((off 0) (steps 0))
    (declare (type u32 off steps))
    (loop while (< steps 512) do
      (let* ((a (+ +vdp1-vram+ (logand off #x7FFE0)))
             (ctrl (mem-read 16 a))
             (link (mem-read 16 (+ a 2)))
             (cmd  (logand ctrl #xF))
             (jp   (logand (ash ctrl -12) 3)))
        (declare (type u32 a) (type u16 ctrl link cmd jp))
        (setq *vdp1-lopr* *vdp1-copr*
              *vdp1-copr* (wrap 16 (ash (logand off #x7FFE0) -3)))
        (when (/= (logand ctrl #x8000) 0) (return))
        (setq *vdp1-cmds-run* (+ *vdp1-cmds-run* 1))
        (cond ((= cmd #x0) (vdp1-sprite (vdp1-now) a))
              ((= cmd #x4) (vdp1-polygon (vdp1-now) a))
              ((or (= cmd #x8) (= cmd #x9))
               (setq *vdp1-clip-x2* (min 511 (sext 16 (mem-read 16 (+ a #x14))))
                     *vdp1-clip-y2* (min 255 (sext 16 (mem-read 16 (+ a #x16))))))
              ((= cmd #xA)
               (setq *vdp1-local-x* (sext 16 (mem-read 16 (+ a #x0C)))
                     *vdp1-local-y* (sext 16 (mem-read 16 (+ a #x0E))))))
        (setq off (if (= jp 1) (* link 8) (+ off 32))
              steps (+ steps 1)))))
  (setq *vdp1-edsr* (logior *vdp1-edsr* 2))
  (scu-raise-irq +scu-irq-vdp1+)
  nil)

(defun vdp1-read16 (off)
  (declare (type u32 off))
  (case (logand off #x1E)
    (#x00 *vdp1-tvmr*)
    (#x02 *vdp1-fbcr*)
    (#x04 *vdp1-ptmr*)
    (#x06 *vdp1-ewdr*)
    (#x08 *vdp1-ewlr*)
    (#x0A *vdp1-ewrr*)
    (#x10 *vdp1-edsr*)
    (#x12 *vdp1-lopr*)
    (#x14 *vdp1-copr*)
    (#x16 #x1000)                       ; MODR: VDP1 rev 1
    (t 0)))

(defun vdp1-write16 (off v)
  (declare (type u32 off) (type u16 v))
  (case (logand off #x1E)
    (#x00 (setq *vdp1-tvmr* v))
    (#x02 (setq *vdp1-fbcr* v))
    (#x04 (setq *vdp1-ptmr* v)
          (when (/= (logand v 3) 0) (vdp1-exec)))
    (#x06 (setq *vdp1-ewdr* v))
    (#x08 (setq *vdp1-ewlr* v))
    (#x0A (setq *vdp1-ewrr* v))
    (#x0C (setq *vdp1-edsr* (logior *vdp1-edsr* 2))))
  nil)

;;; ---- VDP2 (05F80000h..05F801FFh) -----------------------------------------------------------

(defun vdp2-read16 (off)
  (declare (type u32 off))
  (let ((a (logand off #x1FE)))
    (declare (type u32 a))
    (cond ((= a #x004)
           (if (>= *scanline* +vblank-start+) #x0008 #x0000))
          ((= a #x00A) (wrap 16 *scanline*))
          (t (aref *vdp2-regs* (ash a -1))))))

(defun vdp2-write16 (off v)
  (declare (type u32 off) (type u16 v))
  (let ((a (logand off #x1FE)))
    (declare (type u32 a))
    (setf (aref *vdp2-regs* (ash a -1)) v)
    (when (= a #x000)
      (setq *vdp2-tvmd* v)
      (let ((hreso (logand v 7)))
        (declare (type u16 hreso))
        (setq *screen-w* (case hreso (1 352) (2 640) (3 704) (t 320))
              *screen-h* (if (/= (logand v #x10) 0) 240 224)))))
  nil)

;; the picture is ISA.SATVDP:VDP2 (src/isa/satvdp/vdp2.lisp), and all lines are what the registers and the memories have as the
;; vertical blank begins. The program goes on then: what the lines read is kept
(define-layer-rows vdp2-picture vdp2
  (:now *screen-w* *screen-h*)
  (vram i (mem-read 16 (+ +vdp2-vram+ (* 2 i))) :page 512 :seen (p (vdp2-page-seen-p p)))
  (cram i (mem-read 16 (+ +vdp2-cram+ (* 2 i))) :page 256)
  (frame i (mem-read 16 (+ +vdp1-fb+ (* 2 i))) :page 512 :seen (p (<= p *screen-h*)))      ; a row a page, and dots 512 on are the next row's
  (r i (aref *vdp2-regs* i))
  (colours i (bgr555-to-rgb888 i) :still 0))

(defun vdp2-page-seen-p (p)
  "may the picture read the 512 words P of video memory? The back colour's, and the bitmap's rows, a byte or a word a dot"
  (declare (type u32 p))
  (let ((row (logand (- p (ash (logand (aref *vdp2-regs* #x1E) 7) 7)) 511)))
    (declare (type u32 row))
    (or (= p (ash (logior (ash (logand (aref *vdp2-regs* #x56) 3) 16) (aref *vdp2-regs* #x57)) -9))
        (<= row (if (logbitp 5 (aref *vdp2-regs* #x14)) *screen-h* (ash (+ *screen-h* 1) -1))))))

(defun vdp2-render-frame ()
  "the picture of the back colour, NBG0's bitmap and the VDP1's frame buffer"
  (dotimes (y *screen-h*) (vdp2-picture-line y))
  nil)
