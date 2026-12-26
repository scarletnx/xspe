;;;; draw.lisp - what the Saturn's VDP1 draws on random states: its three programs (src/isa/satvdp/vdp1.lisp) against how it was drawn before (before.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Each state is an erase, a polygon or a sprite whose command lies anywhere in the VDP1's video memory: its vertices in and
;;;; around the frame buffer or as far away as 16 bits can say, local coordinates and a clip rectangle likewise, any colour,
;;;; colour mode, place and size of the texture. Both memories begin as numbers of their own at each place, 0 among them.
;;;;
;;;; The old text draws it, then the programs from the same start, and the whole frame buffer is compared. Then each
;;;; instruction is left out of the drawings that have it, until one of them comes out otherwise.

(defpackage :satvdp-draw-test
  (:use :cl :core :isa.satvdp :satvdp-before)
  (:import-from :isa.satvdp #:vdp1-setup #:vdp1-row #:vdp1-pixel #:*vdp1-setup* #:*vdp1-row* #:*vdp1-pixel* #:*vdp1-setup-n* #:*vdp1-row-n* #:*vdp1-pixel-n*
                #:vdp1-program #:vdp1-draw #:vdp1-erase-programs #:vdp1-polygon-programs #:vdp1-sprite-programs #:+vdp1-vram-at+ #:+vdp1-fb-at+))
(in-package :satvdp-draw-test)

(defconstant +states+ (if (boundp 'cl-user::*satvdp-states*) (symbol-value 'cl-user::*satvdp-states*) 3000))
(defconstant +words+ 32768)            ; the frame buffer in 8 bytes
(declaim (type vdp1 *p*) (type u64 *seed*) (type u32 *kind* *command* *apart* *drawn* *out-isa* *out-stage*) (type (simple-array u64 (32768)) *start* *want*))
(defvar *p* (make-vdp1))
(defparameter *seed* 88172645463325252)
(defparameter *kind* 0) (defparameter *command* 0) (defparameter *apart* 0) (defparameter *drawn* 0)
(defparameter *out-isa* 9) (defparameter *out-stage* 0)          ; the instruction left out
(defvar *start* (make-array 32768 :element-type 'u64 :initial-element 0))     ; the frame buffer's
(defvar *want* (make-array 32768 :element-type 'u64 :initial-element 0))

(defun random-64 ()
  (let ((s *seed*))
    (declare (type u64 s))
    (setq s (logxor s (wrap 64 (ash s 13))) s (logxor s (ash s -7)) s (logxor s (wrap 64 (ash s 17))) *seed* s)
    s))
(defun below (n) (declare (type u32 n)) (wrap 32 (mod (ash (random-64) -20) n)))
(defun chance (n) "true once in N" (declare (type u32 n)) (= (below n) 0))
(defun scramble (i) "the start of the memories' 8 bytes I: one byte in four is 0" (declare (type u32 i))
  (let ((v (wrap 64 (* (+ (the u64 i) 1) #x9E3779B97F4A7C15))))
    (declare (type u64 v))
    (setq v (logxor v (ash v -29)))
    (dotimes (k 8) (when (= (ldb (byte 2 (+ 3 (* 5 k))) v) 0) (setq v (logand v (logxor #xFFFFFFFFFFFFFFFF (ash 255 (* 8 k)))))))
    v))
(defmacro say (&rest things) `(progn ,@(loop for x in things collect (if (stringp x) `(host-write-string ,x) `(host-write-udec ,x)))))

(defun a-place (size)
  "a place across or down a frame buffer of SIZE, near it or far off"
  (declare (type u32 size))
  (case (below 12) (0 (- (the s32 (below 65536)) 32768)) (1 (- (the s32 (below 2048)) 1024)) (t (- (the s32 (below (+ size 40))) 20))))

(defun random-state ()
  (setq *kind* (case (below 8) (0 0) ((1 2 3) 1) (t 2)) *command* (+ +vdp1-vram-at+ (* 32 (below 16384))))
  (dotimes (i 4) (mem-write 64 (+ *command* (* 8 i)) (random-64)))
  (let ((lx (if (chance 2) 0 (a-place 512))) (ly (if (chance 2) 0 (a-place 256)))
        (cx (if (chance 3) 511 (min 511 (a-place 512)))) (cy (if (chance 3) 255 (min 255 (a-place 256))))
        (ax (a-place 512)) (ay (a-place 256)) (small (not (chance 6))))
    (declare (type (signed-byte 32) lx ly cx cy ax ay))
    (setq *vdp1-local-x* lx *vdp1-local-y* ly *vdp1-clip-x2* cx *vdp1-clip-y2* cy)
    (setf (vdp1-local-x *p*) (wrap 32 lx) (vdp1-local-y *p*) (wrap 32 ly) (vdp1-clip-x *p*) (wrap 32 cx) (vdp1-clip-y *p*) (wrap 32 cy))
    (setq *screen-w* (case (below 4) (0 352) (1 640) (2 704) (t 320)) *screen-h* (if (chance 2) 240 224) *vdp1-ewdr* (wrap 16 (random-64)))
    (dotimes (k 4)
      (let ((x (if (or (= k 0) (not small)) (a-place 512) (+ ax (- (the s32 (below 48)) 24)))) (y (if (or (= k 0) (not small)) (a-place 256) (+ ay (- (the s32 (below 48)) 24)))))
        (declare (type (signed-byte 32) x y))
        (when (= k 0) (setq x ax y ay))
        (mem-write 16 (+ *command* #x0C (* 4 k)) (wrap 16 (- x (if (chance 9) 0 lx))))
        (mem-write 16 (+ *command* #x0E (* 4 k)) (wrap 16 (- y (if (chance 9) 0 ly))))))
    (when small (mem-write 16 (+ *command* #x0A) (logior (ash (below 7) 8) (below 48) (logand (wrap 16 (random-64)) #xC000))))
    (when (chance 3) (mem-write 16 (+ *command* #x04) (logior #x28 (logand (wrap 16 (random-64)) #xFFC7)))))
  nil)

(defun by-hand ()
  (case *kind*
    (0 (vdp1-clear-fb))
    (1 (vdp1-draw-poly *command* (mem-read 16 (+ *command* 6))))
    (t (vdp1-draw-sprite *command* (mem-read 16 (+ *command* 4)) (mem-read 16 (+ *command* 6)))))
  (dotimes (i +words+)
    (let ((v (mem-read 64 (+ +vdp1-fb-at+ (* 8 i)))) (was (aref *start* i)))
      (declare (type u64 v was))
      (setf (aref *want* i) v)
      (unless (= v was) (setq *drawn* (+ *drawn* 1)) (mem-write 64 (+ +vdp1-fb-at+ (* 8 i)) was))))
  nil)

(defun kept (program n isa)
  "the first N words of PROGRAM without the one left out -> how many"
  (declare (type vdp1-program program) (type u32 n isa))
  (let ((m 0))
    (declare (type u32 m))
    (dotimes (k n)
      (let ((w (aref program k)))
        (declare (type u64 w))
        (unless (and (= isa *out-isa*) (= (ash w -32) *out-stage*)) (setf (aref program m) w) (setq m (+ m 1)))))
    m))

(defun by-rules ()
  "-> how many of the frame buffer's 8 bytes are not the old text's"
  (declare (values u32))
  (if (= *out-isa* 9)
      (case *kind*
        (0 (vdp1-erase *p* (wrap 16 *screen-w*) (wrap 16 *screen-h*) *vdp1-ewdr*))
        (1 (vdp1-polygon *p* *command*))
        (t (vdp1-sprite *p* *command*)))
      (progn
        (case *kind*
          (0 (vdp1-erase-programs (wrap 16 *screen-w*) (wrap 16 *screen-h*) *vdp1-ewdr*))
          (1 (vdp1-polygon-programs *command*))
          (t (vdp1-sprite-programs *command*)))
        (setq *vdp1-setup-n* (kept *vdp1-setup* *vdp1-setup-n* 0) *vdp1-row-n* (kept *vdp1-row* *vdp1-row-n* 1) *vdp1-pixel-n* (kept *vdp1-pixel* *vdp1-pixel-n* 2))
        (vdp1-draw *p*)))
  (let ((n 0))
    (declare (type u32 n))
    (dotimes (i +words+)
      (let ((v (mem-read 64 (+ +vdp1-fb-at+ (* 8 i)))) (was (aref *start* i)))
        (declare (type u64 v was))
        (unless (= v (aref *want* i)) (setq n (+ n 1)))
        (unless (= v was) (mem-write 64 (+ +vdp1-fb-at+ (* 8 i)) was))))
    n))

(defun say-state ()
  (case *kind* (0 (say "differs: the erase")) (1 (say "differs: a polygon")) (t (say "differs: a sprite")))
  (say ", command")
  (dotimes (i 8) (host-write-string " ") (host-write-hex (mem-read 32 (+ *command* (* 4 i))) 8))
  (say ", local and clip")
  (host-write-string " ") (host-write-hex (vdp1-local-x *p*) 8) (host-write-string " ") (host-write-hex (vdp1-local-y *p*) 8)
  (host-write-string " ") (host-write-hex (vdp1-clip-x *p*) 8) (host-write-string " ") (host-write-hex (vdp1-clip-y *p*) 8)
  (host-newline)
  nil)

;;; the instructions, each left out in turn
(defmacro define-left-out (name &rest isas)
  "(NAME) leaves each instruction of ISAS out until a drawing comes out otherwise -> how many never did, and says which"
  (let ((all (loop for isa in isas for number from 0
                   append (loop for insn in (isa-insn-list isa) collect (list number (ash (insn-match insn) -32) (string-downcase (symbol-name (insn-name insn))))))))
    `(defun ,name ()
       (declare (values u32))
       (let ((missed 0))
         (declare (type u32 missed))
         ,@(loop for (isa stage what) in all collect `(unless (left-out-seen ,isa ,stage) (say "  not seen without it: " ,what) (host-newline) (setq missed (+ missed 1))))
         (say ,(length all) " instructions left out, " missed " not missed")
         (host-newline)
         missed))))
(defun left-out-seen (isa stage)
  (declare (type u32 isa stage))
  (let ((seen nil))
    (loop repeat 200 until seen do
      (random-state)
      (by-hand)
      (setq *out-isa* isa *out-stage* stage)
      (setq seen (> (by-rules) 0))
      (setq *out-isa* 9))
    seen))
(define-left-out leave-out vdp1-setup vdp1-row vdp1-pixel)

(defmacro check-two-lines ()
  ;; Only lower_satvdp_lines loads the pixel loops. The scalar path leaves the sentinel in place.
  (when (macro-function 'isa.satvdp::vdp1-loops-at)
    '(progn
       (setf (isa.satvdp::vdp1-loops-at 0 x) 0)
       (mem-write 16 +vdp1-fb-at+ 0)
       (mem-write 16 (+ +vdp1-fb-at+ 254) 0)
       (vdp1-erase *p* 128 1 #x801F)
       (unless (and (= (isa.satvdp::vdp1-loops-at 0 x) 64)
                    (= (mem-read 16 +vdp1-fb-at+) #x801F)
                    (= (mem-read 16 (+ +vdp1-fb-at+ 254)) #x801F))
         (setq *apart* (+ *apart* 1)))
       (say "VDP1 second line starts at x=" (isa.satvdp::vdp1-loops-at 0 x))
       (host-newline))))

(define-entry main "main" ()
  (check-two-lines)
  (dotimes (i 65536) (mem-write 64 (+ +vdp1-vram-at+ (* 8 i)) (scramble (+ i +words+))))
  (dotimes (i +words+) (let ((v (scramble i))) (declare (type u64 v)) (setf (aref *start* i) v) (mem-write 64 (+ +vdp1-fb-at+ (* 8 i)) v)))
  (dotimes (k +states+)
    (random-state)
    (by-hand)
    (let ((n (by-rules)))
      (declare (type u32 n))
      (when (> n 0) (setq *apart* (+ *apart* n)) (when (<= *apart* 4) (say-state)))))
  (say +states+ " drawings, " *drawn* " times 8 bytes of the frame buffer changed; differ " *apart*)
  (host-newline)
  (let ((missed (leave-out)))
    (declare (type u32 missed))
    (if (= (+ *apart* missed) 0) 0 1)))
#-ctil (main)
