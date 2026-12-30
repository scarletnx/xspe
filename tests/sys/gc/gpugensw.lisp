;;;; gpugensw.lisp - compiled parallel full-screen draw with indirect texturing vs isa.gx reference.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.gc)

(declaim (type (simple-array u32 (337920)) *gpugensw-ref* *gpugensw-noind*)
         (type u32 *gpugensw-bad*))
(defvar *gpugensw-ref* (make-array 337920 :element-type 'u32 :initial-element 0))
(defvar *gpugensw-noind* (make-array 337920 :element-type 'u32 :initial-element 0))
(defparameter *gpugensw-bad* 0)

(defun gpugensw-check (label got want)
  (declare (type string label) (type u64 got want))
  (if (= got want)
      (progn
        (host-write-string "ok ")
        (host-write-string label)
        (host-newline))
      (progn
        (setq *gpugensw-bad* (+ *gpugensw-bad* 1))
        (host-write-string "FAIL ")
        (host-write-string label)
        (host-write-string ": got ")
        (host-write-udec got)
        (host-write-string ", want ")
        (host-write-udec want)
        (host-newline)))
  nil)

(defun gpugensw-bp (g reg val)
  (declare (type isa.gx:flipper g) (type u32 reg val))
  (isa.gx:gx-fifo-push g 1 #x61)
  (isa.gx:gx-fifo-push g 4 (logior (ash reg 24) (logand val #xFFFFFF)))
  nil)

(defun gpugensw-put-rgba8 (g base x y r gv b a)
  "Write one texel (X, Y) of an 8x8 GX RGBA8 texture at physical address BASE in MEM1."
  (declare (type isa.gx:flipper g) (type u32 base x y r gv b a))
  (let* ((tile (+ (* (ash y -2) 2) (ash x -2)))
         (p (+ (* (logand y 3) 4) (logand x 3)))
         (tbase (+ base (* 64 tile))))
    (declare (type u32 tile p tbase))
    (isa.gx:gx-write8 g (+ tbase (* 2 p)) (logand a 255))
    (isa.gx:gx-write8 g (+ tbase (* 2 p) 1) (logand r 255))
    (isa.gx:gx-write8 g (+ tbase 32 (* 2 p)) (logand gv 255))
    (isa.gx:gx-write8 g (+ tbase 32 (* 2 p) 1) (logand b 255)))
  nil)

(defun gpugensw-set-vtx (g slot x y r gv b s tt)
  (declare (type isa.gx:flipper g) (type (unsigned-byte 2) slot)
           (type single-float x y s tt) (type u32 r gv b))
  (setf (aref (isa.gx:fl-vx g) slot) x
        (aref (isa.gx:fl-vy g) slot) y
        (aref (isa.gx:fl-vz g) slot) 8388608.0
        (aref (isa.gx:fl-vw g) slot) 1.0
        (aref (isa.gx:fl-vc0 g) slot) (logior (ash r 24) (ash gv 16) (ash b 8) 255)
        (aref (isa.gx:fl-vc1 g) slot) #xFFFFFFFF
        (aref (isa.gx:fl-vt g) (* 24 slot)) s
        (aref (isa.gx:fl-vt g) (+ (* 24 slot) 1)) tt
        (aref (isa.gx:fl-vt g) (+ (* 24 slot) 2)) 1.0)
  nil)

(defun gpugensw-draw-fullscreen (g)
  "Draw a full-screen 640x528 quad (340 tiles -> parallel worker threads) via GX-HOST-TRIANGLE."
  (declare (type isa.gx:flipper g))
  ;; Colours step by 0.25/pixel (R: 0..160 over 640, G: 0..132 over 528), never landing on 0.5 rounding boundaries
  (gpugensw-set-vtx g 0 0.0   0.0   0   0   40 0.0 0.0)
  (gpugensw-set-vtx g 1 640.0 0.0   160 0   40 1.0 0.0)
  (gpugensw-set-vtx g 2 640.0 528.0 160 132 40 1.0 1.0)
  (gpugensw-set-vtx g 3 0.0   528.0 0   132 40 0.0 1.0)
  (isa.gx:gx-host-triangle g 0 1 2)
  (isa.gx:gx-host-triangle g 0 2 3)
  (isa.gx:gx-host-flush g)
  nil)

(defun gpugensw-setup-state (g ind-on)
  (declare (type isa.gx:flipper g) (type u8 ind-on))
  ;; Scissor 0..639 x 0..527, offset 0 (342 = 0x156, 342/2 = 171 = 0xAB)
  (gpugensw-bp g #x20 (logior 342 (ash 342 12)))
  (gpugensw-bp g #x21 (logior (+ 342 527) (ash (+ 342 639) 12)))
  (gpugensw-bp g #x59 (logior 171 (ash 171 10)))
  ;; Blend off, colour + alpha updates on, depth off, RGB8_Z24 EFB
  (gpugensw-bp g #x40 0)
  (gpugensw-bp g #x41 #x18)
  (gpugensw-bp g #x42 0)
  (gpugensw-bp g #x43 0)
  ;; Alpha test: ALWAYS AND ALWAYS
  (gpugensw-bp g #xF3 (logior (ash 7 16) (ash 7 19)))
  ;; Identity swap table 0
  (gpugensw-bp g #xF6 (logior 0 (ash 1 2)))
  (gpugensw-bp g #xF7 (logior 2 (ash 3 2)))
  ;; GEN_MODE: 2 TEV stages (stages=1), cull=0, indirect=1
  (gpugensw-bp g #x00 (logior (ash 1 10) (ash 1 16)))
  ;; COORD 0 size 8x8 (7, 7)
  (gpugensw-bp g #x30 7)
  (gpugensw-bp g #x31 7)
  ;; Texture 0 at #x100000: 8x8 RGBA8 (fmt=6), repeat S/T (1,1), nearest (mag=0)
  (gpugensw-bp g #x80 (logior 1 (ash 1 2)))
  (gpugensw-bp g #x88 (logior 7 (ash 7 10) (ash 6 20)))
  (gpugensw-bp g #x94 (ash #x100000 -5))
  ;; Texture 1 (indirect map) at #x101000: 8x8 RGBA8 (fmt=6), repeat S/T (1,1), nearest (mag=0)
  (gpugensw-bp g #x81 (logior 1 (ash 1 2)))
  (gpugensw-bp g #x89 (logior 7 (ash 7 10) (ash 6 20)))
  (gpugensw-bp g #x95 (ash #x101000 -5))
  ;; Indirect stage 0: map 1, coord 0, scale 0/0; matrix 1: expn=17 (sa=1,sb=0,sc=1), ma=128, md=128
  (gpugensw-bp g #x25 0)
  (gpugensw-bp g #x27 (logior 1 (ash 0 3)))
  (gpugensw-bp g #x06 (logior 128 (ash 1 22)))
  (gpugensw-bp g #x07 (logior (ash 128 11) (ash 0 22)))
  (gpugensw-bp g #x08 (ash 1 22))
  ;; TEV_INDIRECT 0: stage=0, fmt=0, bias=3 (A & B biased by -128), matrix=1 when ind-on=1 else 0
  (gpugensw-bp g #x10 (if (= ind-on 1) (logior (ash 3 4) (ash 1 9)) 0))
  (gpugensw-bp g #x11 0)
  ;; TEV_ORDER 0: stage 0 uses map 0, coord 0, tex on, ras0=0 (col0); stage 1 uses tex off, ras1=0 (col0)
  (gpugensw-bp g #x28 (logior 0 (ash 0 3) (ash 1 6) (ash 0 7) (ash 0 18) (ash 0 19)))
  ;; Initial PREV register = (24, 16, 8, 255) so stage 1 depends on PREV loaded per pixel
  (gpugensw-bp g #xE0 (logior 24 (ash 255 12)))
  (gpugensw-bp g #xE1 (logior 8 (ash 16 12)))
  ;; Stage 0 -> dest C0 (1): D=ZERO(15), A=TEXC(8), B=RASC(10), C=HALF(13), clamp=1
  (gpugensw-bp g #xC0 (logior 15 (ash 13 4) (ash 10 8) (ash 8 12) (ash 1 19) (ash 1 22)))
  (gpugensw-bp g #xC1 (logior (ash 4 4) (ash 7 7) (ash 7 10) (ash 7 13) (ash 1 19) (ash 1 22)))
  ;; Stage 1 -> dest PREV (0): D=PREV(0), A=C0(2), B=RASC(10), C=HALF(13), clamp=1
  ;; Reads both C0 (written by stage 0) and PREV (loaded by tev-load), amplifying any worker TEV-reg race.
  (gpugensw-bp g #xC2 (logior 0 (ash 13 4) (ash 10 8) (ash 2 12) (ash 1 19) (ash 0 22)))
  (gpugensw-bp g #xC3 (logior (ash 1 4) (ash 7 7) (ash 7 10) (ash 7 13) (ash 1 19) (ash 0 22)))
  nil)

(defun test-gc-gpugensw ()
  (gc-reset)
  (let ((g *gx*))
    ;; Populate 8x8 base texture (unit 0) and 8x8 indirect offset texture (unit 1)
    (dotimes (ty 8)
      (dotimes (tx 8)
        (gpugensw-put-rgba8 g #x100000 tx ty
                            (+ 16 (* 31 tx))
                            (+ 20 (* 29 ty))
                            (logand (+ (* 37 tx) (* 19 ty) 11) 255)
                            255)
        ;; A = 128 + 8*ks, B = 128 + 8*kt -> exact integer texel shift (ks, kt) in [-2..+2]
        (let ((ks (- (mod (+ tx (* 3 ty)) 5) 2))
              (kt (- (mod (+ (* 2 tx) ty) 5) 2)))
          (declare (type (signed-byte 32) ks kt))
          (gpugensw-put-rgba8 g #x101000 tx ty
                              0 128
                              (the u32 (+ 128 (* 8 kt)))
                              (the u32 (+ 128 (* 8 ks)))))))
    ;; 1. Reference draw WITHOUT indirect stage on isa.gx (to confirm indirect stage actually changes pixels)
    (setf (present:pr-open present:*present*) 0)
    (dotimes (i 337920) (setf (aref (isa.gx:fl-color g) i) 0))
    (gpugensw-setup-state g 0)
    (gpugensw-draw-fullscreen g)
    (dotimes (i 337920) (setf (aref *gpugensw-noind* i) (aref (isa.gx:fl-color g) i)))
    ;; 2. Reference draw WITH indirect stage on isa.gx
    (dotimes (i 337920) (setf (aref (isa.gx:fl-color g) i) 0))
    (gpugensw-setup-state g 1)
    (gpugensw-draw-fullscreen g)
    (let ((ind-diff 0))
      (declare (type u32 ind-diff))
      (dotimes (i 337920)
        (let ((c (aref (isa.gx:fl-color g) i)))
          (declare (type u32 c))
          (setf (aref *gpugensw-ref* i) c)
          (when (/= c (aref *gpugensw-noind* i))
            (setq ind-diff (+ ind-diff 1)))))
      (gpugensw-check "indirect-changes-pixels" (if (> ind-diff 100000) 1 0) 1))
    ;; 3. Compiled parallel swraster draws via gpugen.lisp (4 full-screen passes across worker threads)
    (setf (present:pr-open present:*present*) 1)
    (let ((total-diff 0))
      (declare (type u32 total-diff))
      (dotimes (pass 4)
        (dotimes (i 337920) (setf (aref (isa.gx:fl-color g) i) 0))
        (setq *gxs-efb-cpu-newer* 1 *gxs-efb-dirty* 0)
        (gpugensw-draw-fullscreen g)
        (isa.gx:gx-host-sync g)
        (let ((diff 0))
          (declare (type u32 diff))
          (dotimes (i 337920)
            (when (/= (aref (isa.gx:fl-color g) i) (aref *gpugensw-ref* i))
              (setq diff (+ diff 1))))
          (setq total-diff (+ total-diff diff))))
      (gpugensw-check "parallel-indirect-matches-isa-gx" total-diff 0))
    (gpugensw-check "sw-draws-count" *gxs-draws* 4)
    (gpugensw-check "sw-syncs-count" *gxs-syncs* 4)
    ;; 4. the same XFB copy kept three times counts its memory once, and its write-back frees it
    (gpugensw-bp g #x49 0)
    (gpugensw-bp g #x4A (logior 639 (ash 479 10)))
    (gpugensw-bp g #x4B (ash #x100000 -5))
    (gpugensw-bp g #x4D (ash 1280 -5))
    (gpugensw-bp g #x4E 256)
    (dotimes (k 3) (gpugensw-bp g #x52 (ash 1 14)))
    (gpugensw-check "xfb-kept-counted-once" (aref (isa.gx:fl-host-pages g) (isa.gx::gx-page-idx #x100000)) 1)
    (isa.gx:gx-host-write-back g #x100000 4)
    (gpugensw-check "xfb-written-back-free" (aref (isa.gx:fl-host-pages g) (isa.gx::gx-page-idx #x100000)) 0)
    (when (> *gpugensw-bad* 0)
      (host-write-string "FAIL gc_gpugensw")
      (host-newline)))
  nil)

(define-entry main "main" ()
  (test-gc-gpugensw))
