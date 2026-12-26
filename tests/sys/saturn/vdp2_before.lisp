;;;; vdp2_before.lisp - Saturn compositor and pixel reader from bbdf4a9aab.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;; Share only the input registers, dimensions and memory addresses with the machine.

(defpackage :saturn.before
  (:use :cl :core :lib)
  (:import-from :sys.saturn #:*screen-w* #:*screen-h* #:*vdp2-tvmd* #:*vdp2-regs*
                #:+vdp1-fb+ #:+vdp2-vram+ #:+vdp2-cram+)
  (:export #:vdp2-render-frame #:screen-pixel))

(in-package :saturn.before)

(defconstant +screen+     #x07100000)   ; Rendered 32-bit XRGB8888 output framebuffer (up to 704x240)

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

(defun vdp2-cram-rgb (idx)
  (declare (type u32 idx))
  (bgr555-to-rgb888 (mem-read 16 (+ +vdp2-cram+ (logand (* idx 2) #xFFE)))))

(defun vdp2-render-frame ()
  "Composite VDP2 Back Screen + NBG0 bitmap + VDP1 framebuffer into +screen+."
  (let* ((disp (/= (logand *vdp2-tvmd* #x8000) 0))
         (bgon (aref *vdp2-regs* #x10))        ; 0x020 BGON
         (chctla (aref *vdp2-regs* #x14))      ; 0x028 CHCTLA
         (mpofn (aref *vdp2-regs* #x1E))       ; 0x03C MPOFN
         (bktau (aref *vdp2-regs* #x56))       ; 0x0AC BKTAU
         (bktal (aref *vdp2-regs* #x57))       ; 0x0AE BKTAL
         (bk-off (logand (* (logior (ash (logand bktau 7) 16) bktal) 2) #x7FFFE))
         (bk-rgb (if disp (bgr555-to-rgb888 (mem-read 16 (+ +vdp2-vram+ bk-off))) 0))
         (nbg0-bm (and disp (/= (logand bgon 1) 0) (/= (logand chctla 2) 0)))
         (nbg0-fmt (logand (ash chctla -4) 7))
         (nbg0-base (* (logand mpofn 7) #x20000))
         (w *screen-w*)
         (h *screen-h*))
    (declare (type u16 bgon chctla mpofn bktau bktal nbg0-fmt)
             (type u32 bk-off bk-rgb nbg0-base w h))
    (dotimes (y h)
      (let ((srow (+ +screen+ (* y w 4)))
            (v1row (+ +vdp1-fb+ (* y 1024))))
        (declare (type u32 srow v1row))
        (dotimes (x w)
          (let ((rgb bk-rgb))
            (declare (type u32 rgb))
            ;; NBG0 bitmap layer (512px stride)
            (when nbg0-bm
              (cond ((= nbg0-fmt 1) ; 256-colour paletted bitmap
                     (let ((idx (mem-read 8 (+ +vdp2-vram+ (logand (+ nbg0-base x (* y 512)) #x7FFFF)))))
                       (declare (type u8 idx))
                       (when (/= idx 0) (setq rgb (vdp2-cram-rgb idx)))))
                    ((= nbg0-fmt 3) ; 15-bit RGB555 direct bitmap
                     (let ((c (mem-read 16 (+ +vdp2-vram+ (logand (+ nbg0-base (* 2 (+ x (* y 512)))) #x7FFFE)))))
                       (declare (type u16 c))
                       (when (/= c 0) (setq rgb (bgr555-to-rgb888 c)))))))
            ;; VDP1 sprite/polygon overlay
            (when disp
              (let ((sp (mem-read 16 (+ v1row (* x 2)))))
                (declare (type u16 sp))
                (when (/= sp 0)
                  (setq rgb (if (/= (logand sp #x8000) 0)
                                (bgr555-to-rgb888 sp)
                                (vdp2-cram-rgb (logand sp #x7FF)))))))
            (mem-write 32 (+ srow (* x 4)) rgb :le))))))
  nil)

(defun screen-pixel (x y)
  "Rendered Saturn pixel at (X, Y) as #x00RRGGBB."
  (declare (type u32 x y))
  (mem-read 32 (+ +screen+ (* 4 (+ x (* y *screen-w*)))) :le))
