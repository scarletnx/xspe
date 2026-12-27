;;;; picture.lisp - random states of the Saturn's picture (tests/grv/picstates.lisp), written where the bus writes them.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;; given: *screen-w* FC1F: a line has 320, 352, 640 or 704 dots
;; given: *screen-h* EF: a picture has 224 or 240 lines

(in-package :sys.saturn)

(defun picture-fill (at words)
  "WORDS words of 64 bits from AT on: any, or with bytes of 0 among them, or none but 0"
  (declare (type u32 at words))
  (let ((how 0))
    (declare (type u32 how))
    (dotimes (i words)
      (when (= (logand i 15) 0) (setq how (random-below 4)))
      (let ((v (logior (ash (the u64 (random-bits)) 32) (random-bits))))
        (declare (type u64 v))
        (mem-write 64 (+ at (* 8 i)) (case how (0 0) (1 (logand v #xFF00FFFF0000FF00)) (t v))))))
  nil)

(defun picture-any (k i)
  "16 bits for register I of picture K: every second picture has them the other way round than the one before it"
  (declare (type u32 k i))
  (let ((v (wrap 32 (* (+ (* 256 (ash k -1)) i 1) #x9E3779B1))))
    (declare (type u32 v))
    (logxor (ash v -16) (if (logbitp 0 k) #xFFFF 0))))

(defun saturn-picture-state (k)
  "set up Saturn VDP2 registers, VRAM, CRAM and VDP1 framebuffer for picture state K"
  (declare (type u32 k))
  (when (= k 0) (vdp-reset))
  (picture-fill +vdp2-cram+ 512)
  (picture-fill +vdp1-fb-disp+ 32768)
  (dotimes (i 256) (vdp2-write16 (* 2 i) (picture-any k i)))
  ;; TVMD: shown but in the seventh, 224 or 240 lines of 320, 352, 640 or 704 dots
  (vdp2-write16 #x000 (logior (if (= (logand k 7) 6) 0 #x8000) (logand (picture-any k 0) #x7FF8) (case (logand k 7) (0 0) (1 3) (2 1) (3 2) (4 5) (5 3) (6 2) (t 0))))
  ;; BGON and CHCTLA: NBG0 is a bitmap but in the sixth and the eighth, of 256 or of 32768 colours but in the fifth
  (vdp2-write16 #x020 (logior (logand (picture-any k #x10) #xFFFE) (if (= (logand k 7) 5) 0 1)))
  (vdp2-write16 #x028 (logior (logand (picture-any k #x14) #xFF8D) (if (= (logand k 7) 7) 0 2) (case (logand k 7) (4 #x40) ((0 3 5) #x10) (t #x30))))
  (picture-fill +vdp2-vram+ 65536)
  ;; BKTAU = 4, BKTAL = 0: word 0x40000 wraps to word 0 (non-zero marker there, NBG0/RBG1 off)
  (when (= (logand k 7) 7)
    (vdp2-write16 #x020 (logand (aref *vdp2-regs* #x10) #xFFDF))
    (vdp2-write16 #x0AC 4)
    (vdp2-write16 #x0AE 0)
    (mem-write 16 +vdp2-vram+ #x7C1F))
  nil)

(define-picture-states saturn-picture
  :size (704 240) :states 8
  :state ((k) (saturn-picture-state k))
  :line ((y)
         (when (= y 0)
           (vdp2-render-frame)
           ;; what is written after that is the next picture's
           (vdp2-write16 #x028 (wrap 16 (random-bits)))
           (picture-fill +vdp2-vram+ 4096) (picture-fill +vdp2-cram+ 64) (picture-fill +vdp1-fb-disp+ 4096)))
  :pixel ((x y) (if (and (< x *screen-w*) (< y *screen-h*)) (screen-pixel x y) 0)))
