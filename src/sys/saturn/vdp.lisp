;;;; vdp.lisp - Saturn VDP1 (command processor & sprite/polygon framebuffer) and VDP2 (CRAM, NBG0, compositor).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.saturn)

(declaim (type u32 *screen-w* *screen-h* *vdp1-cmds-run*)
         (type (signed-byte 32) *vdp1-local-x* *vdp1-local-y* *vdp1-clip-x2* *vdp1-clip-y2*)
         (type (simple-array (unsigned-byte 16) (256)) *vdp2-regs*))

(defparameter *screen-w* 320)
(defparameter *screen-h* 224)
(defparameter *vdp1-cmds-run* 0)

(defparameter *vdp1-local-x* 0)
(defparameter *vdp1-local-y* 0)
(defparameter *vdp1-clip-x2* 319)
(defparameter *vdp1-clip-y2* 223)

(defparameter *vdp2-regs* (make-array 256 :element-type '(unsigned-byte 16) :initial-element 0))

;; VDP1's registers (05D00000h): PTMR's low bits start the drawing, a write of ENDR sets EDSR's end bit
(defdevice vdp1 :size #x20 :width 16)
(defdevreg vdp1 tvmr #x00 :var *vdp1-tvmr*)
(defdevreg vdp1 fbcr #x02 :var *vdp1-fbcr*)
(defdevreg vdp1 ptmr #x04 :var *vdp1-ptmr* :write ((when (/= (logand v 3) 0) (vdp1-exec))))
(defdevreg vdp1 ewdr #x06 :var *vdp1-ewdr*)
(defdevreg vdp1 ewlr #x08 :var *vdp1-ewlr*)
(defdevreg vdp1 ewrr #x0A :var *vdp1-ewrr* :reset #x50DF)
(defdevreg vdp1 endr #x0C :access :wo :write ((setq *vdp1-edsr* (logior *vdp1-edsr* 2))))
(defdevreg vdp1 edsr #x10 :var *vdp1-edsr* :access :ro)
(defdevreg vdp1 lopr #x12 :var *vdp1-lopr* :access :ro)
(defdevreg vdp1 copr #x14 :var *vdp1-copr* :access :ro)
(defdevreg vdp1 modr #x16 :access :ro :read #x1000)     ; VDP1 rev 1
(define-device-access vdp1 :read vdp1-read16 :write vdp1-write16)

;; VDP2's registers (05F80000h): all 256 words are kept in *VDP2-REGS*; the ones below do more than that
(defdevice vdp2 :size #x200 :width 16
  :rest (aref *vdp2-regs* (logand (ash off -1) 255))
  :rest-write ((setf (aref *vdp2-regs* (logand (ash off -1) 255)) v)))
(defdevreg vdp2 tvmd #x000 :var *vdp2-tvmd*
  :read (aref *vdp2-regs* 0)
  :write ((setf (aref *vdp2-regs* 0) v)
          (setq *screen-w* (case (logand v 7) (1 352) (2 640) (3 704) (t 320))
                *screen-h* (if (/= (logand v #x10) 0) 240 224))))
;; TVSTAT and VCNT read the scan; a write is kept in the array, where no read sees it
(defdevreg vdp2 tvstat #x004 :access :ro :read (if (>= *scanline* +vblank-start+) #x0008 #x0000))
(defdevreg vdp2 tvstat-kept #x004 :access :wo :place (aref *vdp2-regs* 2))
(defdevreg vdp2 vcnt #x00A :access :ro :read (wrap 16 *scanline*))
(defdevreg vdp2 vcnt-kept #x00A :access :wo :place (aref *vdp2-regs* 5))
(define-device-access vdp2 :read vdp2-read16 :write vdp2-write16)

(defun vdp-reset ()
  (setq *screen-w* 320 *screen-h* 224 *vdp1-cmds-run* 0
        *vdp1-local-x* 0 *vdp1-local-y* 0 *vdp1-clip-x2* 319 *vdp1-clip-y2* 223)
  (vdp1-registers-reset)
  (vdp2-registers-reset)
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

;;; VDP1's command table: 16 words a command, CMDCTRL first (bit 15 ends the table, bits 12-13 say where the next is),
;;; then CMDLINK, CMDPMOD, CMDCOLR, CMDSRCA, CMDSIZE and the corners
(defcommands vdp1-table :width 16 :with ((a u32)) :items ((k) (mem-read 16 (+ a (* 2 k))))
  :doc "VDP1's drawing commands, one by CMDCTRL's low four bits")

(definsn vdp1-table normal-sprite "------------0000"
  (:doc "0h: a sprite, drawn by VDP1's rules")
  (vdp1-sprite (vdp1-now) a))
(definsn vdp1-table polygon "------------0100"
  (:doc "4h: a filled polygon, drawn by VDP1's rules")
  (vdp1-polygon (vdp1-now) a))
(definsn vdp1-table user-clip "------------100-" (:doc "8h, 9h: the clip's far corner, words 10 and 11")
  (setq *vdp1-clip-x2* (min 511 (sext 16 (item 10)))
        *vdp1-clip-y2* (min 255 (sext 16 (item 11)))))
(definsn vdp1-table local-coordinate "------------1010" (:doc "Ah: the origin of what follows, words 6 and 7")
  (setq *vdp1-local-x* (sext 16 (item 6))
        *vdp1-local-y* (sext 16 (item 7))))
(define-commands vdp1-table :run vdp1-command)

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
             (jp   (logand (ash ctrl -12) 3)))
        (declare (type u32 a) (type u16 ctrl link jp))
        (setq *vdp1-lopr* *vdp1-copr*
              *vdp1-copr* (wrap 16 (ash (logand off #x7FFE0) -3)))
        (when (/= (logand ctrl #x8000) 0) (return))
        (setq *vdp1-cmds-run* (+ *vdp1-cmds-run* 1))
        (vdp1-command a)
        (setq off (if (= jp 1) (* link 8) (+ off 32))
              steps (+ steps 1)))))
  (setq *vdp1-edsr* (logior *vdp1-edsr* 2))
  (scu-raise-irq +scu-irq-vdp1+)
  nil)

;;; ---- VDP2 (05F80000h..05F801FFh) -----------------------------------------------------------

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
