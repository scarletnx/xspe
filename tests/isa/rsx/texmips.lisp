;;;; texmips.lisp - RSX texture mip-level clamping for square/non-square DXT and 3D textures.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.rsx)

(defun tm-mip-check (what got want)
  (format t "~:[FAIL~;ok~] ~A~:[: got ~S, want ~S~;~]~%" (equal got want) what (equal got want) got want))

(defvar *mip-rsx* (new-rsx))

(defun tm-mip-levels (fmt dim w h d levels)
  (rsx-reset *mip-rsx*)
  (rsx-method *mip-rsx* #x1A00 #x1000)
  (rsx-method *mip-rsx* #x1A04 (logior 1 8 (ash dim 4) (ash fmt 8) (ash levels 16)))
  (rsx-method *mip-rsx* #x1A0C (ash 1 31))
  (rsx-method *mip-rsx* #x1A18 (logior (ash w 16) h))
  (rsx-method *mip-rsx* #x1840 (ash d 20))
  (gfx-ref (rsx-gfx *mip-rsx*) texture 0 levels))

;; Square DXT1/DXT45: full mip chain down to 1x1 (256x256 -> 9 mips, not truncated at 4x4)
(tm-mip-check "DXT1 256x256 req 12 -> 9" (tm-mip-levels #x86 2 256 256 1 12) 9)
(tm-mip-check "DXT45 256x256 req 12 -> 9" (tm-mip-levels #x88 2 256 256 1 12) 9)
;; Non-square DXT: 512x128 -> 10 mips (max side 512 down to 1x1)
(tm-mip-check "DXT1 512x128 req 12 -> 10" (tm-mip-levels #x86 2 512 128 1 12) 10)
(tm-mip-check "DXT45 128x512 req 12 -> 10" (tm-mip-levels #x88 2 128 512 1 12) 10)
;; Small DXT textures: 4x4 -> 3 mips (4, 2, 1), 2x2 -> 2 mips (2, 1), 1x1 -> 1 mip
(tm-mip-check "DXT1 4x4 req 8 -> 3" (tm-mip-levels #x86 2 4 4 1 8) 3)
(tm-mip-check "DXT1 2x2 req 8 -> 2" (tm-mip-levels #x86 2 2 2 1 8) 2)
(tm-mip-check "DXT1 1x1 req 8 -> 1" (tm-mip-levels #x86 2 1 1 1 8) 1)
;; 3D texture where depth dominates: 16x16x64 -> 7 mips
(tm-mip-check "3D A8R8G8B8 16x16x64 req 12 -> 7" (tm-mip-levels #x85 3 16 16 64 12) 7)
(tm-mip-check "3D DXT1 16x16x64 req 12 -> 7" (tm-mip-levels #x86 3 16 16 64 12) 7)
;; Requested levels smaller than full chain still respected; 0 clamped to 1
(tm-mip-check "DXT1 256x256 req 4 -> 4" (tm-mip-levels #x86 2 256 256 1 4) 4)
(tm-mip-check "A8R8G8B8 64x64 req 0 -> 1" (tm-mip-levels #x85 2 64 64 1 0) 1)
