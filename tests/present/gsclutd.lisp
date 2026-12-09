;;;; gsclutd.lisp - a CLUT loaded from pages the device drew: loaded there, with no read back
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;; The hooks of the PS2's --gs gpu (src/sys/ps2/show.lisp): the device alone draws (GSVK-DRAW), and the pages
;; it drew are newer there; what the reference reads (GS-READING) comes back first, a read back each time; a
;; CLUT load is made on the device (GS-CLUT-LOADED-ELSEWHERE, GSVK-CLUT-LOAD). Local memory is filled with
;; random words, then 9 rounds: sprites of random colours into the frame's top left (PSMCT32 at block 0,
;; pages 0 to 4 and 10 to 14), a TEX0 whose CLD loads a CLUT from those pixels (in turn: 256 PSMCT32 entries
;; by CSM1 at block 0; 16 PSMCT16 entries by CSM1 at block 4, CSA the round; 256 PSMCT16S entries by CSM2,
;; TEXCLUT's row 3 from pixel 32 of a buffer 640 wide), then a sprite of its indexed texture, texels one to
;; one, into the frame. The CLUT's pixels are the device's: before the CLUT was loaded there, each load read
;; its pages back (9 reads back, a wait for the device each); now none is. Then the reference's CLUT comes
;; back (GS-CLUT-BACK: one read back) and is hashed, and the device's memory is read back and hashed: both
;; hashes are those the loads by the reference gave (the CLUT taken from the pages read back). Lowered with
;; the unix and vulkan resolutes and run on the real device (gpu.cmake); prints SKIP without one or without
;; shaderInt64 and shaderFloat64.

(defpackage :present-gsclutd-test
  (:use :cl :core :isa.gs :present :gsvk))

(in-package :present-gsclutd-test)

(declaim (type gsm *g*) (type u32 *seed*) (type u64 *pulls*)
         (type (simple-array (unsigned-byte 8) (512)) *newer* *older* *want*))
(defvar *g* (make-gsm))
(defparameter *seed* #x1B873593)
(defparameter *pulls* 0)                  ; reads back: pages newer on the device, the CLUT
(defvar *newer* (make-array 512 :element-type '(unsigned-byte 8) :initial-element 0))
(defvar *older* (make-array 512 :element-type '(unsigned-byte 8) :initial-element 0))
(defvar *want* (make-array 512 :element-type '(unsigned-byte 8) :initial-element 0))

(defun rnd (n)
  (declare (type u32 n))
  (setq *seed* (wrap 32 (+ (* *seed* 1664525) 1013904223)))
  (if (= n 0) 0 (mod (ash *seed* -8) n)))

(defun rnd32 () (logior (ash (rnd 65536) 16) (rnd 65536)))

;;; ---- the hooks of --gs gpu: the device draws; its pages come back before the reference reads them ------

(defun gs-written (g bp bw psm x0 y0 x1 y1)
  (declare (type gsm g) (type u32 bp bw x0 y0 x1 y1) (type u8 psm) (ignorable g))
  (gsvk-pages-of *newer* bp bw psm x0 y0 x1 y1 1)
  nil)

(defun gs-transfer-begun (g)
  (declare (type gsm g))
  (let ((bb (aref (gsm-reg g) #x50)) (pos (aref (gsm-reg g) #x51)) (reg (aref (gsm-reg g) #x52)))
    (unless (= (gsvk-xfer-begin bb pos reg) 0)
      (gs-written g (gsf bb 32 14) (gsf bb 48 6) (gsf bb 56 6) 0 0 2047 2047)))
  nil)

(defun gs-transfer-word (g value)
  (declare (type gsm g) (type u64 value) (ignorable g))
  (gsvk-xfer-word value)
  nil)

(defun sync ()
  "the pages newer here onto the device"
  (let ((p 0))
    (declare (type u32 p))
    (loop while (< p 512) do
      (if (= (aref *newer* p) 0)
          (setq p (+ p 1))
          (let ((q p))
            (declare (type u32 q))
            (loop while (and (< q 512) (= (aref *newer* q) 1)) do (setf (aref *newer* q) 0) (setq q (+ q 1)))
            (gsvk-upload-pages *g* p (- q p))
            (setq p q)))))
  nil)

(defun pull ()
  "the pages *WANT* marks that are newer on the device into the reference's memory, in one read back"
  (let ((lo 512) (hi 0))
    (declare (type u32 lo hi))
    (dotimes (p 512)
      (when (and (= (aref *want* p) 1) (= (aref *older* p) 1))
        (setq lo (min lo p) hi (max hi p))))
    (when (<= lo hi)
      (setq *pulls* (+ *pulls* 1))
      (gsvk-read lo (+ 1 (- hi lo)))
      (let ((m (gsm-mem *g*)))
        (loop for p from lo to hi do
          (when (and (= (aref *want* p) 1) (= (aref *older* p) 1))
            (dotimes (i 2048) (setf (aref m (+ (* p 2048) i)) (gsvk-word (+ (* (- p lo) 2048) i))))
            (setf (aref *older* p) 0))))))
  nil)

(defun gs-reading (g bp bw psm x0 y0 x1 y1)
  (declare (type gsm g) (type u32 bp bw x0 y0 x1 y1) (type u8 psm) (ignorable g))
  (dotimes (p 512) (setf (aref *want* p) 0))
  (gsvk-pages-of *want* bp bw psm x0 y0 x1 y1 1)
  (pull)
  nil)

(defun gs-drawn-elsewhere (g)
  (declare (type gsm g))
  (sync)
  (if (= (gsvk-draw g) 1)
      (progn
        (when (<= (gsvk-drawn-x0) (gsvk-drawn-x1))
          (gsvk-pages-of *older* (gsvk-drawn-fbp) (gsvk-drawn-fbw) (gsvk-drawn-fpsm)
                         (gsvk-drawn-x0) (gsvk-drawn-y0) (gsvk-drawn-x1) (gsvk-drawn-y1) 1))
        1)
      (progn
        (dotimes (p 512) (setf (aref *want* p) 0))
        (gsvk-pages-needed *want*)
        (pull)
        0)))

(defun gs-clut-loaded-elsewhere (g csm bp bw psm x y four base)
  (declare (type gsm g) (type u32 bp bw x y base) (type u8 csm psm four) (ignorable g))
  (sync)
  (gsvk-clut-load csm bp bw psm x y four base)
  1)

(defun gs-clut-wanted (g)
  (declare (type gsm g))
  (setq *pulls* (+ *pulls* 1))
  (gsvk-clut-read g)
  nil)

;;; ---- the primitives ------------------------------------------------------------------------------------

(defun context ()
  "context 1: FRAME PSMCT32 at block 0, 640 wide; ZBUF not written; TEST ZTE, ALWAYS; no blending; TEX1
   nearest, CLAMP clamped"
  (gs-write *g* #x1A 1) (gs-write *g* #x18 (logior (ash 2048 4) (ash (ash 2048 4) 32)))
  (gs-write *g* #x40 (logior 0 (ash 639 16) (ash 0 32) (ash 447 48)))
  (gs-write *g* #x42 0) (gs-write *g* #x45 0) (gs-write *g* #x4A 0) (gs-write *g* #x22 0) (gs-write *g* #x49 0)
  (gs-write *g* #x4C (logior 0 (ash 10 16) (ash #x00 24)))
  (gs-write *g* #x4E (logior 140 (ash 1 24) (ash 1 32)))
  (gs-write *g* #x47 (logior (ash 1 16) (ash 1 17)))
  (gs-write *g* #x14 0) (gs-write *g* #x08 (logior 1 (ash 1 2))))

(defun flat (x y w h)
  "an untextured sprite of a random colour, W x H pixels at (X, Y)"
  (declare (type u32 x y w h))
  (gs-write *g* #x00 (logior 6 (ash 1 8)))
  (gs-write *g* #x01 (rnd32))
  (gs-write *g* #x05 (logior (* 16 (+ 2048 x)) (ash (* 16 (+ 2048 y)) 16)))
  (gs-write *g* #x05 (logior (* 16 (+ 2048 x w)) (ash (* 16 (+ 2048 y h)) 16))))

(defun textured ()
  "a sprite of the texture, 8 to 39 pixels a side below the CLUT's pixels, its texels one to one from a
   random texel, UV at their centres"
  (let ((x (+ 64 (rnd 500))) (y (+ 100 (rnd 300))) (w (+ 8 (rnd 32))) (h (+ 8 (rnd 32))) (u (rnd 200)) (v (rnd 200)))
    (gs-write *g* #x00 (logior 6 (ash 1 4) (ash 1 8)))
    (gs-write *g* #x01 (rnd32))
    (gs-write *g* #x03 (logior (+ (* 16 u) 8) (ash (+ (* 16 v) 8) 16)))
    (gs-write *g* #x05 (logior (* 16 (+ 2048 x)) (ash (* 16 (+ 2048 y)) 16)))
    (gs-write *g* #x03 (logior (+ (* 16 (+ u w)) 8) (ash (+ (* 16 (+ v h)) 8) 16)))
    (gs-write *g* #x05 (logior (* 16 (+ 2048 x w)) (ash (* 16 (+ 2048 y h)) 16)))))

(defun load-clut (k)
  "TEX0 of round K, its CLD 1 loading the CLUT from the frame's top left: 256 PSMCT32 entries by CSM1 at block
   0 for a PSMT8 texture at block 8192; 16 PSMCT16 entries by CSM1 at block 4, CSA K, for a PSMT4 texture at
   block 10240; 256 PSMCT16S entries by CSM2 (TEXCLUT: 640 wide, from pixel 32 of row 3) for the PSMT8 one"
  (declare (type u32 k))
  (case (mod k 3)
    (0 (gs-write *g* #x06 (logior 8192 (ash 4 14) (ash #x13 20) (ash 8 26) (ash 8 30) (ash 1 34) (ash 1 35)
                                  (ash 0 37) (ash 0 51) (ash 1 61))))
    (1 (gs-write *g* #x06 (logior 10240 (ash 4 14) (ash #x14 20) (ash 8 26) (ash 8 30) (ash 1 34) (ash 1 35)
                                  (ash 4 37) (ash 2 51) (ash (logand k 31) 56) (ash 1 61))))
    (t (gs-write *g* #x1C (logior 10 (ash 2 6) (ash 3 12)))
       (gs-write *g* #x06 (logior 8192 (ash 4 14) (ash #x13 20) (ash 8 26) (ash 8 30) (ash 1 34) (ash 1 35)
                                  (ash 0 37) (ash 10 51) (ash 1 55) (ash 1 61))))))

;;; ---- the check -----------------------------------------------------------------------------------------

(defun fnv (h d)
  (declare (type u64 h) (type u32 d))
  (wrap 64 (* (logxor h d) #x100000001B3)))

(define-entry main "main" ()
  (cond
    ((/= (present-open 64 32 2) 0)
     (host-write-string "SKIP: no Vulkan device") (host-newline))
    ((or (= (host-vkp-shader-int64) 0) (= (host-vkp-shader-float64) 0))
     (host-write-string "SKIP: the device has no shaderInt64 or no shaderFloat64") (host-newline)
     (present-close))
    ((/= (gsvk-open) 0)
     (host-write-string "the GS's memory on the device was not opened") (host-newline)
     (present-close))
    (t
     (gs-reset *g*)
     ;; random local memory, through one transfer of all of it
     (gs-write *g* #x50 (logior (ash 0 32) (ash 16 48) (ash 0 56)))
     (gs-write *g* #x51 0)
     (gs-write *g* #x52 (logior 1024 (ash 1024 32)))
     (gs-write *g* #x53 0)
     (dotimes (i 524288) (gs-hwreg *g* (logior (ash (rnd32) 32) (rnd32))))
     (sync)
     (context)
     (dotimes (k 9)
       (flat 0 0 320 64)
       (dotimes (i 3) (flat (rnd 300) (rnd 48) (+ 1 (rnd 40)) (+ 1 (rnd 16))))
       (load-clut k)
       (dotimes (i 4) (textured)))
     (host-write-string "drawn there ") (host-write-udec (gsvk-drawn)) (host-write-string ", declined ")
     (host-write-udec (gsvk-declined)) (host-write-string ", CLUT loads there ") (host-write-udec (gsvk-clut-loads))
     (host-write-string ", reads back ") (host-write-udec *pulls*) (host-newline)
     ;; the reference's CLUT, back from the device
     (let ((before *pulls*) (h #xCBF29CE484222325))
       (declare (type u64 before h))
       (gs-clut-back *g*)
       (dotimes (i 256) (setq h (fnv h (aref (gsm-clut *g*) i))))
       (host-write-string "the CLUT back with ") (host-write-udec (- *pulls* before))
       (host-write-string " read back, its entries hash ") (host-write-hex h 16) (host-newline))
     (gsvk-read 0 512)
     (let ((h #xCBF29CE484222325))
       (declare (type u64 h))
       (dotimes (i 1048576) (setq h (fnv h (gsvk-word i))))
       (host-write-string "the device's memory hashes ") (host-write-hex h 16) (host-newline))
     (present-close))))
