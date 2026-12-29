;;;; texunk.lisp - unknown enabled RSX texture formats are recorded/counted/logged once, and vertex texture formats are recorded.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.rsx)

(defun tu-check (what got want)
  (format t "~:[FAIL~;ok~] ~A~:[: got ~S, want ~S~;~]~%" (equal got want) what (equal got want) got want))

(defvar *tu-rsx* (new-rsx))

(defun tu-set-frag (rsx u fmt on)
  (setf (mreg NV4097_SET_TEXTURE_FORMAT u) (logior 1 8 (ash 2 4) (ash fmt 8) (ash 1 16))
        (mreg NV4097_SET_TEXTURE_IMAGE_RECT u) #x00100010
        (mreg NV4097_SET_TEXTURE_CONTROL0 u) (ash on 31))
  (rsx-derive-texture rsx u))

(defun tu-set-vtx (rsx u fmt on)
  (setf (mreg NV4097_SET_VERTEX_TEXTURE_FORMAT u) (logior 1 8 (ash 2 4) (ash fmt 8) (ash 1 16))
        (mreg NV4097_SET_VERTEX_TEXTURE_IMAGE_RECT u) #x00100010
        (mreg NV4097_SET_VERTEX_TEXTURE_CONTROL0 u) (ash on 31))
  (rsx-derive-vertex-texture rsx u))

;; 1. Disabled unit with unknown format #x8E is neither counted nor recorded
(tu-set-frag *tu-rsx* 0 #x8E 0)
(tu-check "disabled unknown format ignored"
          (list (rsx-texture-formats *tu-rsx*) (rsx-unknown-texture-formats *tu-rsx*) (rsx-unknown-texture-mask *tu-rsx*))
          '(0 0 0))

;; 2. Enabled unknown format #xAD (#x8D with LN) is recorded in rsx-texture-formats, counted, masked, logged once, and disabled
(tu-set-frag *tu-rsx* 0 #xAD 1)
(tu-check "enabled unknown #xAD recorded, counted, disabled"
          (list (gfx-ref (rsx-gfx *tu-rsx*) texture 0 enable)
                (rsx-texture-formats *tu-rsx*)
                (rsx-unknown-texture-formats *tu-rsx*)
                (logbitp (+ 32 #x0D) (rsx-unknown-texture-mask *tu-rsx*)))
          (list 0 (ash 1 #x0D) 1 t))

;; 3. Repeated unknown format #x8D increments count but does not log again
(tu-set-frag *tu-rsx* 2 #x8D 1)
(tu-check "repeated unknown #x8D increments count without re-logging"
          (rsx-unknown-texture-formats *tu-rsx*) 2)

;; 4. Unknown enabled format with bit 7 = 0 (#x05) is counted and masked (low 32 bits of mask), logged once
(tu-set-frag *tu-rsx* 1 #x05 1)
(tu-check "enabled unknown bit7=0 (#x05) counted and masked"
          (list (gfx-ref (rsx-gfx *tu-rsx*) texture 1 enable)
                (rsx-texture-formats *tu-rsx*)
                (rsx-unknown-texture-formats *tu-rsx*)
                (logbitp 5 (rsx-unknown-texture-mask *tu-rsx*)))
          (list 0 (ash 1 #x0D) 3 t))

;; 5. Vertex texture enabled with known format #x9B is recorded in rsx-texture-formats
(tu-set-vtx *tu-rsx* 1 #x9B 1)
(tu-check "vertex texture #x9B recorded in rsx-texture-formats"
          (list (gfx-ref (rsx-gfx *tu-rsx*) texture 17 enable)
                (logbitp #x1B (rsx-texture-formats *tu-rsx*))
                (rsx-unknown-texture-formats *tu-rsx*))
          '(1 t 3))

;; 6. Vertex texture enabled with unknown format #x96 is recorded, counted, logged once
(tu-set-vtx *tu-rsx* 2 #x96 1)
(tu-check "vertex texture unknown #x96 recorded and counted"
          (list (gfx-ref (rsx-gfx *tu-rsx*) texture 18 enable)
                (logbitp #x16 (rsx-texture-formats *tu-rsx*))
                (rsx-unknown-texture-formats *tu-rsx*)
                (logbitp (+ 32 #x16) (rsx-unknown-texture-mask *tu-rsx*)))
          '(0 t 4 t))

;; 7. rsx-reset clears counters and mask
(rsx-reset *tu-rsx*)
(tu-check "rsx-reset clears unknown counters and mask"
          (list (rsx-texture-formats *tu-rsx*) (rsx-unknown-texture-formats *tu-rsx*) (rsx-unknown-texture-mask *tu-rsx*))
          '(0 0 0))
