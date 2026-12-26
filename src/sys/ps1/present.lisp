;;;; present.lisp - the PS1's picture: the display area of VRAM, hashed and handed to whoever shows it, once a vblank.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; At each vblank the display area (GP1(05h) start, GP1(08h) resolution,
;;;; 15- or 24-bit, [PSXSPX] "GPU Display Control Commands (GP1)") is the
;;;; picture: hashed every *HASH-EVERY* frames (what the tests compare: it
;;;; needs no GPU), and shown one frame in *PRESENT-EVERY* by PS1-SHOW, which
;;;; the binary defines again over the presenter (show.lisp); the machine
;;;; alone (its tests) shows nothing. A display turned off (GP1(03h)) shows
;;;; black. VRAM itself stays the machine's, exact for the CPU's reads and
;;;; the GPU's copies.

(in-package :sys.ps1)

(declaim (type u64 *hash-every* *present-every*) (type u8 *show-vram*))
(defparameter *hash-every* 0)
(defparameter *present-every* 1)        ; --present-every N: a frame in N is shown (headless dumps)
(defparameter *show-vram* 0)            ; 1: all of VRAM is shown (15-bit), for debugging

;; the binary defines it again (show.lisp): no direct calls
(declaim (notinline ps1-show ps1-pass-frame))
(defun ps1-show ()
  "show the picture: nothing without a presenter"
  nil)

(defun ps1-pass-frame (pixels readback-bytes)
  "frame-boundary hook for PS1-GPU pass-planner re-evaluation on real (PIXELS, READBACK-BYTES);
   defined again by main.lisp when the emulator binary is active"
  (declare (type u64 pixels readback-bytes) (ignore pixels readback-bytes))
  nil)

(defun display-size ()
  "the display area's width and height, clipped to VRAM -> width + 65536 * height"
  (let* ((w (gpu-display-width *gpu*)) (h (gpu-display-height *gpu*))
         (x (gpu-disp-x *gpu*)) (y (gpu-disp-y *gpu*)))
    (when (> (+ y h) 512) (setq h (- 512 y)))
    (if (gpu-24bit-p *gpu*)
        (when (> (+ (* 2 x) (* 3 w)) 2048) (setq w (floor (- 2048 (* 2 x)) 3)))
        (when (> (+ x w) 1024) (setq w (- 1024 x))))
    (+ w (* 65536 h))))

;; a 64-bit FNV-1a hash of the displayed picture's RGB (src/lib/picture.lisp)
(define-picture-hash ps1-frame-hash (display-size) (x y) (display-rgb *gpu* x y))

(defun ps1-vblank ()
  "a frame: changed cards written, picture shown and hashed when asked"
  (setq *frames* (+ *frames* 1))
  (card-flush)
  (ps1-gpu-sync-all)
  (ps1-spu-flush)
  (host-ps1-gpu-record 2 *frames*)
  (when (= (mod *frames* *present-every*) 0)
    (ps1-show))
  (when (and (/= *hash-every* 0) (= (mod *frames* *hash-every*) 0))
    (let* ((s (display-size)) (w (logand s #xFFFF)) (h (ash s -16))
           (hw (if (gpu-24bit-p *gpu*) (ash (+ (* w 3) 1) -1) w)))
      (declare (type u32 s w h hw))
      (ps1-vram-readback (gpu-disp-x *gpu*) (gpu-disp-y *gpu*) hw h +ps1-rb-hash+))
    (say 0 "frame " (udec *frames*) " hash " (hex (ps1-frame-hash) 16) " size "
         (udec (gpu-display-width *gpu*)) "x" (udec (gpu-display-height *gpu*))
         " draws " (udec (gpu-draws *gpu*))))
  (let* ((cur-pix (gpu-pixels *gpu*))
         (cur-rb *ps1-vram-rb-bytes*)
         (cur-arb *ps1-actual-rb-bytes*)
         (dpix (if (>= cur-pix *ps1-pass-prev-pixels*) (- cur-pix *ps1-pass-prev-pixels*) cur-pix))
         (drb-guest (if (>= cur-rb *ps1-pass-prev-rb-bytes*) (- cur-rb *ps1-pass-prev-rb-bytes*) cur-rb))
         (drb-actual (if (>= cur-arb *ps1-pass-prev-actual-rb*) (- cur-arb *ps1-pass-prev-actual-rb*) cur-arb))
         (drb (max drb-guest drb-actual)))
    (declare (type u64 cur-pix cur-rb cur-arb dpix drb-guest drb-actual drb))
    (setq *ps1-pass-prev-pixels* cur-pix
          *ps1-pass-prev-rb-bytes* cur-rb
          *ps1-pass-prev-actual-rb* cur-arb)
    (ps1-pass-frame dpix drb))
  nil)
