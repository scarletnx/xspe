;;;; vdp2_before.lisp - how src/sys/saturn/vdp.lisp composited VDP2 before src/isa/satvdp/vdp2.lisp: the text that vdp2.lisp compares with.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.saturn)

(declaim (type (simple-array u32 (168960)) *vdp2-before-screen*))
(defparameter *vdp2-before-screen* (make-array 168960 :element-type 'u32 :initial-element 0))

(defun vdp2-cram-rgb-before (idx)
  (declare (type u32 idx))
  (bgr555-to-rgb888 (mem-read 16 (+ +vdp2-cram+ (logand (* idx 2) #xFFE)))))

(defun vdp2-render-frame-before ()
  "Composite VDP2 Back Screen + NBG0 bitmap + VDP1 framebuffer into *vdp2-before-screen* (lines 180-224 of vdp.lisp before vdp2.lisp)."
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
      (let ((srow (* y w))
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
                       (when (/= idx 0) (setq rgb (vdp2-cram-rgb-before idx)))))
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
                                (vdp2-cram-rgb-before (logand sp #x7FF)))))))
            (setf (aref *vdp2-before-screen* (+ srow x)) rgb))))))
  nil)
