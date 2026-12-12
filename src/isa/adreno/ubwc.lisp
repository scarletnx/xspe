;;;; ubwc.lisp - UBWC, the Adreno's compressed layout of a colour buffer: where its flag plane and its colour plane lie.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; One level, one layer, 2D: a window's scanout buffer, as gralloc lays it out when it compresses one and as the
;;;; GPU and the display read it. The facts are Mesa's fd6 layout ([MESAFD], src/freedreno/fdl/fd6_layout.c):
;;;;   - a flag byte for each block of the colour plane: 16 x 4 pixels at 2 and 4 bytes a pixel;
;;;;   - the flag plane first ("the kernel expects UBWC to be at the start of the buffer"): its pitch the blocks
;;;;     of a row aligned to 64 bytes, its rows the block rows aligned to 16, its size aligned to 4096;
;;;;   - then the colour plane, tiled (TILE6_3): its pitch the row's bytes aligned to 256 (2^(cpp's shift + 6),
;;;;     the shift 2 at 2 and 4 bytes a pixel), its rows aligned to 16;
;;;;   - the whole aligned to 4096.
;;;; On the POCO F8 Pro (Adreno 830, Android 16) gralloc's UBWC buffers of RGBA8 have exactly these sizes and this
;;;; pitch at eleven sizes from 100 x 100 to 4096 x 2160 (tests/isa/adreno/ahbprobe.c, src/isa/adreno/README.md
;;;; "UBWC"); a 1 x 1 one it lays out linear.
;;;; Only 2 and 4 bytes a pixel, android_sc's formats (RGB565, RGBX8888, RGBA8888): any other is refused, the value
;;;; 0 then standing for none.

(in-package :isa.adreno)

(defconstant +ubwc-block-w+ 16)          ; pixels a flag byte covers, across
(defconstant +ubwc-block-h+ 4)           ; and down
(defconstant +ubwc-flag-pitch-align+ 64) ; bytes
(defconstant +ubwc-flag-rows-align+ 16)
(defconstant +ubwc-plane-align+ 4096)    ; each plane's size, and the whole
(defconstant +ubwc-pitch-align+ 256)     ; the colour plane's pitch, bytes
(defconstant +ubwc-rows-align+ 16)       ; the colour plane's rows

;; model-derived UBWC and GMEM hardware facts (defmodel: :ubwc-mode, :highest-bank-bit, :gmem-size,
;; :uche-gmem-vaddr, :tile-align-w, :tile-align-h)
(defconstant +ubwc-mode+ (getf (find-model (adreno-model)) :ubwc-mode 0))
(defconstant +ubwc-highest-bank-bit+ (getf (find-model (adreno-model)) :highest-bank-bit 0))
(defconstant +adreno-gmem-size+ (getf (find-model (adreno-model)) :gmem-size 0))
(defconstant +adreno-uche-gmem-vaddr+ (getf (find-model (adreno-model)) :uche-gmem-vaddr 0))
(defconstant +adreno-tile-align-w+ (getf (find-model (adreno-model)) :tile-align-w 32))
(defconstant +adreno-tile-align-h+ (getf (find-model (adreno-model)) :tile-align-h 16))

(defun ubwc-align (v a)
  "V rounded up to a multiple of A (a power of two)"
  (declare (type u32 v a))
  (logand (+ v (- a 1)) (lognot (- a 1))))

(defun ubwc-align-any (v a)
  "V rounded up to a multiple of A (any positive alignment, e.g. 96 on a830)"
  (declare (type u32 v a))
  (if (= a 0) v (* (floor (+ v (- a 1)) a) a)))

(defun ubwc-macrotile-channels (mode)
  "channels per UBWC macrotile for KGSL UBWC MODE (4 for UBWC 1..3, 8 for UBWC 4..6, 0 unknown; Mesa tu_knl_kgsl.cc)"
  (declare (type u32 mode))
  (cond ((and (>= mode 1) (<= mode 3)) 4)
        ((and (>= mode 4) (<= mode 6)) 8)
        (t 0)))

(defun ubwc-bank-swizzle-levels (mode)
  "bank-swizzle level mask for KGSL UBWC MODE (7 for UBWC 1.0, 6 for UBWC 2.0..6.0, 0 unknown; Mesa tu_knl_kgsl.cc)"
  (declare (type u32 mode))
  (cond ((= mode 1) 7)
        ((and (>= mode 2) (<= mode 6)) 6)
        (t 0)))

(defun ubwc-bank-shift (hbb)
  "bank shift for tiled UBWC addressing (highest_bank_bit - 1, Mesa fdl6_get_bank_shift; 0 if HBB < 13)"
  (declare (type u32 hbb))
  (if (>= hbb 13) (- hbb 1) 0))

(defun ubwc-tpl1-nc-mode-cntl (mode hbb)
  "TPL1_NC_MODE_CNTL word derived from UBWC MODE and highest-bank-bit HBB (0 if either is out of range)"
  (declare (type u32 mode hbb))
  (let ((ch (ubwc-macrotile-channels mode)))
    (declare (type u32 ch))
    (if (or (= ch 0) (< hbb 13) (> hbb 20))
        0
        (let ((enc (- hbb 13)))
          (declare (type u32 enc))
          (adreno-reg-value "TPL1_NC_MODE_CNTL"
                            :mode (if (= ch 8) 1 0)
                            :lower_bit (logand enc 3)
                            :upper_bit (logand (ash enc -2) 1))))))

(defun adreno-gmem-tile-bytes (w h cpp)
  "bytes a W x H tile of CPP bytes/pixel occupies in GMEM once aligned to the model's tile alignment"
  (declare (type u32 w h cpp))
  (* (ubwc-align-any w +adreno-tile-align-w+) (ubwc-align-any h +adreno-tile-align-h+) cpp))

(defun adreno-tile-fits-gmem-p (w h cpp)
  "1 when a W x H tile of CPP bytes/pixel (aligned to the model's tile alignment) fits in the model's GMEM, else 0"
  (declare (type u32 w h cpp))
  (if (and (> +adreno-gmem-size+ 0) (<= (adreno-gmem-tile-bytes w h cpp) +adreno-gmem-size+)) 1 0))

(defun adreno-uche-gmem-addr (offset)
  "GPU virtual address of GMEM byte OFFSET through the UCHE GMEM aperture, or 0 when outside the model's GMEM"
  (declare (type u32 offset))
  (if (and (> +adreno-uche-gmem-vaddr+ 0) (< offset +adreno-gmem-size+))
      (+ +adreno-uche-gmem-vaddr+ offset)
      0))

(defun ubwc-cpp-p (cpp)
  "T for the bytes a pixel this layout describes (2 and 4)"
  (declare (type u32 cpp))
  (or (= cpp 2) (= cpp 4)))

(defun ubwc-flag-pitch (width cpp)
  "the flag plane's pitch in bytes for a buffer WIDTH pixels across, 0 for CPP this layout does not describe"
  (declare (type u32 width cpp))
  (if (ubwc-cpp-p cpp)
      (ubwc-align (floor (+ width (- +ubwc-block-w+ 1)) +ubwc-block-w+) +ubwc-flag-pitch-align+)
      0))

(defun ubwc-flag-rows (height cpp)
  "the flag plane's rows for a buffer HEIGHT pixels down, 0 for CPP this layout does not describe"
  (declare (type u32 height cpp))
  (if (ubwc-cpp-p cpp)
      (ubwc-align (floor (+ height (- +ubwc-block-h+ 1)) +ubwc-block-h+) +ubwc-flag-rows-align+)
      0))

(defun ubwc-flag-size (width height cpp)
  "the flag plane's bytes, a multiple of 4096: also where the colour plane begins; 0 for CPP not described"
  (declare (type u32 width height cpp))
  (ubwc-align (* (ubwc-flag-pitch width cpp) (ubwc-flag-rows height cpp)) +ubwc-plane-align+))

(defun ubwc-pitch (width cpp)
  "the colour plane's pitch in bytes, 0 for CPP not described"
  (declare (type u32 width cpp))
  (if (ubwc-cpp-p cpp) (ubwc-align (* width cpp) +ubwc-pitch-align+) 0))

(defun ubwc-rows (height cpp)
  "the colour plane's rows, 0 for CPP not described"
  (declare (type u32 height cpp))
  (if (ubwc-cpp-p cpp) (ubwc-align height +ubwc-rows-align+) 0))

(defun ubwc-size (width height cpp)
  "the buffer's bytes: the flag plane, then the colour plane, aligned to 4096; 0 for CPP not described"
  (declare (type u32 width height cpp))
  (ubwc-align (+ (ubwc-flag-size width height cpp) (* (ubwc-pitch width cpp) (ubwc-rows height cpp)))
              +ubwc-plane-align+))
