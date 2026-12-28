;;;; format.lisp - AMD R700 / Latte colour, depth and texture formats and surface tiling ([R700ISA], [WUT], [MESAADDR]).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Declares AMD R700 / Wii U Latte surface formats via CORE:DEFTEXFMT (codes #x1E000 and up) so
;;;; every GPU presenter (Vulkan, Direct3D 12, Metal, software) plans host formats and block-compression
;;;; decoders automatically with zero hand-written format tables. Also implements R600/R700 1D/2D
;;;; micro- and macro-tile element addressing for Latte's 2-pipe / 4-bank / 256-byte interleave layout
;;;; ([MESAADDR], Mesa R600AddrLib).

(in-package :isa.r700)

(defmacro define-r700-formats (&rest rows)
  "(name code gx2-fmts usage spec...): declare deftexfmt and derive format lookup/size/block helpers."
  `(progn
     ,@(mapcar (lambda (r)
                 (destructuring-bind (name code gx2-fmts usage &rest spec) r
                   (declare (ignore gx2-fmts))
                   (if (eq (car spec) :codec)
                       `(deftexfmt ,name (:code ,code :usage ,usage :codec ,(second spec) :block ,(fourth spec)
                                          :channels ,(or (getf spec :channels) '(r g b a))
                                          :props (:endian :little)))
                       `(deftexfmt ,name (:code ,code :usage ,usage
                                          ,@(when (member :depth usage) '(:channels (d 0 0 1)))
                                          :props (:endian :little))
                          ,@spec))))
               rows)
     (defun r700-gx2-format (gx2-fmt)
       "Map GX2SurfaceFormat to R700 core colour/texture format code (sRGB mapped to unorm), or 0 [WUT]."
       (declare (type u32 gx2-fmt))
       (case gx2-fmt
         ,@(loop for r in rows
                 unless (member :depth (fourth r))
                 when (third r)
                 collect `(,(third r) ,(second r)))
         ((#x011 #x111 #x811) #x1E031)
         (#x81C #x1E033)
         (otherwise 0)))
     (defun r700-gx2-depth-format (gx2-fmt)
       "Map GX2SurfaceFormat to R700 core depth/stencil format code, or 0 [WUT]."
       (declare (type u32 gx2-fmt))
       (case gx2-fmt
         ,@(loop for r in rows
                 when (and (member :depth (fourth r)) (third r))
                 collect `(,(third r) ,(second r)))
         (otherwise 0)))
     (defun r700-format-bytes (code)
       "Bytes per texel (or per 4x4 compressed block) for R700 format CODE."
       (declare (type u32 code))
       (case code
         ,@(loop for r in rows
                 collect `(,(second r) ,(if (eq (nth 4 r) :codec)
                                            (third (getf (nthcdr 4 r) :block))
                                            (floor (reduce #'+ (mapcar #'first (nthcdr 4 r))) 8))))
         (otherwise 4)))
     (defun r700-format-block-side (code)
       "Block side in texels (4 for BC1..BC5, 1 for uncompressed) for R700 format CODE."
       (declare (type u32 code))
       (case code
         ,@(loop for r in rows
                 when (eq (nth 4 r) :codec) collect `(,(second r) 4))
         (otherwise 1)))))

(define-r700-formats
  ;; Colour & texture formats (GX2SurfaceFormat [WUT] enum.h)
  (r700-r8g8b8a8-unorm      #x1E000 (#x01A #x41A) (:color :texture) (32 (a 8 unorm) (b 8 unorm) (g 8 unorm) (r 8 unorm)))
  (r700-r8-unorm            #x1E001 (#x001)       (:color :texture) (8 (r 8 unorm)))
  (r700-r8g8-unorm          #x1E002 (#x007)       (:color :texture) (16 (g 8 unorm) (r 8 unorm)))
  (r700-r16-unorm           #x1E003 (#x005)       (:color :texture) (16 (r 16 unorm)))
  (r700-r16-float           #x1E004 (#x806)       (:color :texture) (16 (r 16 sfloat)))
  (r700-r16g16-unorm        #x1E005 (#x00F)       (:color :texture) (32 (g 16 unorm) (r 16 unorm)))
  (r700-r16g16-float        #x1E006 (#x810)       (:color :texture) (32 (g 16 sfloat) (r 16 sfloat)))
  (r700-r32-float           #x1E007 (#x80E)       (:color :texture) (32 (r 32 sfloat)))
  (r700-r32g32-float        #x1E008 (#x81E)       (:color :texture) (32 (r 32 sfloat)) (32 (g 32 sfloat)))
  (r700-r16g16b16a16-unorm  #x1E009 (#x01F)       (:color :texture) (64 (a 16 unorm) (b 16 unorm) (g 16 unorm) (r 16 unorm)))
  (r700-r16g16b16a16-float  #x1E00A (#x820)       (:color :texture) (64 (a 16 sfloat) (b 16 sfloat) (g 16 sfloat) (r 16 sfloat)))
  (r700-r32g32b32a32-float  #x1E00B (#x823)       (:color :texture) (32 (r 32 sfloat)) (32 (g 32 sfloat)) (32 (b 32 sfloat)) (32 (a 32 sfloat)))
  (r700-r11g11b10-float     #x1E00C (#x816)       (:color :texture) (32 (b 10 ufloat) (g 11 ufloat) (r 11 ufloat)))
  (r700-a2b10g10r10-unorm   #x1E00D (#x019 #x01B) (:color :texture) (32 (a 2 unorm) (b 10 unorm) (g 10 unorm) (r 10 unorm)))
  (r700-r5g6b5-unorm        #x1E00E (#x008)       (:color :texture) (16 (b 5 unorm) (g 6 unorm) (r 5 unorm)))
  (r700-a1b5g5r5-unorm      #x1E00F (#x00A #x00C) (:texture)        (16 (a 1 unorm) (b 5 unorm) (g 5 unorm) (r 5 unorm)))
  (r700-r4g4b4a4-unorm      #x1E010 (#x00B)       (:texture)        (16 (a 4 unorm) (b 4 unorm) (g 4 unorm) (r 4 unorm)))
  (r700-r8g8b8a8-snorm      #x1E011 (#x21A)       (:color :texture) (32 (a 8 snorm) (b 8 snorm) (g 8 snorm) (r 8 snorm)))
  (r700-r8-snorm            #x1E012 (#x201)       (:color :texture) (8 (r 8 snorm)))
  (r700-r8g8-snorm          #x1E013 (#x207)       (:color :texture) (16 (g 8 snorm) (r 8 snorm)))
  (r700-r16g16-snorm        #x1E014 (#x20F)       (:color :texture) (32 (g 16 snorm) (r 16 snorm)))
  (r700-r16g16b16a16-snorm  #x1E015 (#x21F)       (:color :texture) (64 (a 16 snorm) (b 16 snorm) (g 16 snorm) (r 16 snorm)))
  (r700-r8-uint             #x1E016 (#x101)       (:color :texture) (8 (r 8 uint)))
  (r700-r16-uint            #x1E017 (#x105)       (:color :texture) (16 (r 16 uint)))
  (r700-r32-uint            #x1E018 (#x10D)       (:color :texture) (32 (r 32 uint)))
  (r700-r8g8b8a8-uint       #x1E019 (#x11A)       (:color :texture) (32 (a 8 uint) (b 8 uint) (g 8 uint) (r 8 uint)))
  ;; Block-compressed texture formats (BC1..BC5)
  (r700-bc1                 #x1E020 (#x031 #x431) (:texture) :codec "BC1_RGBA" :block (4 4 8))
  (r700-bc2                 #x1E021 (#x032 #x432) (:texture) :codec "BC2"      :block (4 4 16))
  (r700-bc3                 #x1E022 (#x033 #x433) (:texture) :codec "BC3"      :block (4 4 16))
  (r700-bc4                 #x1E023 (#x034 #x234) (:texture) :codec "BC4"      :block (4 4 8)  :channels (r 0 0 1))
  (r700-bc5                 #x1E024 (#x035 #x235) (:texture) :codec "BC5"      :block (4 4 16) :channels (r g 0 1))
  ;; Depth-stencil formats (also sampleable as depth/shadow textures)
  (r700-d16-unorm           #x1E030 (#x005)            (:depth :texture :shadow) (16 (d 16 unorm)))
  (r700-d24-s8              #x1E031 (#x011 #x111 #x811) (:depth :texture :shadow) (32 (s 8 uint) (d 24 unorm)))
  (r700-d32-float           #x1E032 (#x80E)            (:depth :texture :shadow) (32 (d 32 sfloat)))
  (r700-d32-float-s8        #x1E033 (#x81C)            (:depth :texture :shadow) (32 (d 32 sfloat)) (8 (s 8 uint))))

(defun r700-gx2-srgb-p (gx2-fmt)
  "1 if GX2SurfaceFormat GX2-FMT is sRGB (bits [11:8] == 4), else 0 [WUT]."
  (declare (type u32 gx2-fmt))
  (if (= (logand (ash gx2-fmt -8) #xF) 4) 1 0))

;;; ---- R600 / R700 / Latte surface tiling ([MESAADDR], R600AddrLib: 2 pipes, 4 banks, 256B interleave) ---

(defun r700-micro-tile-idx (bits x y)
  "Element index (0..63) inside an 8x8 thin micro-tile for element width BITS (8,16,32,64,128) [MESAADDR]."
  (declare (type u32 bits x y))
  (let ((x0 (logand x 1)) (x1 (logand (ash x -1) 1)) (x2 (logand (ash x -2) 1))
        (y0 (logand y 1)) (y1 (logand (ash y -1) 1)) (y2 (logand (ash y -2) 1)))
    (declare (type u32 x0 x1 x2 y0 y1 y2))
    (case bits
      (8   (logior x0 (ash x1 1) (ash x2 2) (ash y1 3) (ash y0 4) (ash y2 5)))
      (16  (logior x0 (ash x1 1) (ash x2 2) (ash y0 3) (ash y1 4) (ash y2 5)))
      (32  (logior x0 (ash x1 1) (ash y0 2) (ash x2 3) (ash y1 4) (ash y2 5)))
      (64  (logior x0 (ash y0 1) (ash x1 2) (ash x2 3) (ash y1 4) (ash y2 5)))
      (128 (logior y0 (ash x0 1) (ash x1 2) (ash x2 3) (ash y1 4) (ash y2 5)))
      (otherwise (logior x0 (ash x1 1) (ash y0 2) (ash x2 3) (ash y1 4) (ash y2 5))))))

(defun r700-tile-offset (tile-mode bits x y pitch swizzle)
  "Byte offset of element (X, Y) in an R700/Latte surface of TILE-MODE, BITS/elem, element PITCH and SWIZZLE [MESAADDR]."
  (declare (type u32 tile-mode bits x y pitch swizzle))
  (let ((ebytes (ash bits -3)))
    (declare (type u32 ebytes))
    (cond
      ((or (<= tile-mode 1) (= tile-mode 16)) ; LINEAR_GENERAL / LINEAR_ALIGNED / LINEAR_SPECIAL
       (wrap 32 (* (+ (* y pitch) x) ebytes)))
      ((or (= tile-mode 2) (= tile-mode 3)) ; 1D_TILED_THIN1 / THICK
       (let* ((micro-bytes (* 64 ebytes))
              (tiles-per-row (max 1 (ash pitch -3)))
              (tile-idx (+ (* (ash y -3) tiles-per-row) (ash x -3)))
              (elem-idx (r700-micro-tile-idx bits x y)))
         (declare (type u32 micro-bytes tiles-per-row tile-idx elem-idx))
         (wrap 32 (+ (* tile-idx micro-bytes) (* elem-idx ebytes)))))
      (t ; 2D macro-tiled (2D_THIN1/2/4, 2B_THIN1/2/4): 2 pipes, 4 banks, 256-byte pipe interleave
       (let* ((micro-bytes (* 64 ebytes))
              (elem-off (* (r700-micro-tile-idx bits x y) ebytes))
              (pipe-sw (logand (ash swizzle -8) 1))
              (bank-sw (logand (ash swizzle -9) 3))
              (pipe (logxor (logand (logxor (ash x -3) (ash y -3)) 1) pipe-sw))
              (b0 (logand (logxor (ash y -5) (ash x -3)) 1))
              (b1 (logand (logxor (ash y -4) (ash x -4)) 1))
              (bank (logxor (logior b0 (ash b1 1)) bank-sw))
              ;; Macro-tile dimensions: THIN1 = 32x16, THIN2 = 16x32, THIN4 = 8x64
              (x-sh (cond ((or (= tile-mode 5) (= tile-mode 9)) 4)
                          ((or (= tile-mode 6) (= tile-mode 10)) 3)
                          (t 5)))
              (y-sh (cond ((or (= tile-mode 5) (= tile-mode 9)) 5)
                          ((or (= tile-mode 6) (= tile-mode 10)) 6)
                          (t 4)))
              (mx (ash x (- x-sh)))
              (my (ash y (- y-sh)))
              (macro-pitch (max 1 (ash pitch (- x-sh))))
              (macro-idx (+ (* my macro-pitch) mx))
              (macro-off (* macro-idx micro-bytes))
              (off (+ macro-off elem-off))
              ;; 2B bank-swapped modes (8..11): rotate bank by {0, 1, 3, 2}[mx & 3]
              (bswap (if (and (>= tile-mode 8) (<= tile-mode 11))
                         (case (logand mx 3) (0 0) (1 1) (2 3) (otherwise 2))
                         0))
              (fbank (logxor bank bswap))
              ;; Insert pipe bit at bit 8 and 2-bit bank at bits 9..10 (256-byte interleave)
              (lo (logand off #xFF))
              (hi (ash off -8)))
         (declare (type u32 micro-bytes elem-off pipe-sw bank-sw pipe b0 b1 bank
                        x-sh y-sh mx my macro-pitch macro-idx macro-off off bswap fbank lo hi))
         (wrap 32 (logior lo (ash pipe 8) (ash fbank 9) (ash hi 11))))))))
