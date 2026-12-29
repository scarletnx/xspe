;;;; texmod.lisp - RSX float/depth/16-bit texture modifier masking and bit-width / signed-remap lanes.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.rsx)

(defun tm-check (what got want)
  (format t "~:[FAIL~;ok~] ~A~:[: got ~S, want ~S~;~]~%" (equal got want) what (equal got want) got want))

(defvar *tm-rsx* (new-rsx))

(defun tm-set (fmt &key (gamma #xF) (unsigned-remap 1) (signed-remap 0) (signed #xF) (remap #xAAE4))
  (rsx-reset *tm-rsx*)
  (rsx-method *tm-rsx* #x1A00 #x1000)
  (rsx-method *tm-rsx* #x1A04 (logior 1 8 (ash 2 4) (ash fmt 8) (ash 1 16)))
  (rsx-method *tm-rsx* #x1A08 (logior #x00030303 (ash unsigned-remap 12) (ash gamma 20) (ash signed-remap 24)))
  (rsx-method *tm-rsx* #x1A0C (ash 1 31))
  (rsx-method *tm-rsx* #x1A10 remap)
  (rsx-method *tm-rsx* #x1A14 (logior (ash signed 28) (ash 1 16) (ash 1 24)))
  (rsx-method *tm-rsx* #x1A18 (logior (ash 16 16) 16))
  (rsx-gfx *tm-rsx*))

;; 1. Float (#x9A, #x9B, #x9C, #x9F) and depth (#x90..#x93) formats mask signed, gamma, and bx2 to 0
(dolist (f '(#x90 #x91 #x92 #x93 #x9A #x9B #x9C #x9F))
  (let* ((g (tm-set f))
         (ctl (gfx-ref g texture 0 control))
         (srgb (gfx-ref g texture 0 srgb)))
    (tm-check (format nil "fmt #x~2,'0X masks signed/gamma/bx2" f)
              (list srgb (ldb (byte 8 0) ctl) (rsx-texture-signed-spec *tm-rsx* 0))
              '(0 0 0))))

;; 2. 16-bit integer formats (#x94, #x95) mask gamma to 0 while keeping signed and bx2
(let* ((g (tm-set #x94 :signed #x0 :gamma #xF :unsigned-remap 1))
       (ctl (gfx-ref g texture 0 control))
       (srgb (gfx-ref g texture 0 srgb)))
  (tm-check "X16 masks gamma, keeps bx2" (list srgb (ldb (byte 4 0) ctl)) '(0 #xF)))

(let* ((g (tm-set #x95 :signed #xF :gamma #xF :unsigned-remap 1 :signed-remap 0))
       (ctl (gfx-ref g texture 0 control))
       (srgb (gfx-ref g texture 0 srgb)))
  (tm-check "Y16_X16 masks gamma, keeps signed + 16-bit spec"
            (list srgb (ldb (byte 4 4) ctl) (rsx-texture-signed-spec *tm-rsx* 0))
            (list 0 #xF (logior 1 (ash 1 3) (ash 1 6) (ash 1 9)))))

;; 3. R5G6B5 (#x84) per-channel width codes (5/6/5) and signed-remap CLAMPED (3)
(let* ((g (tm-set #x84 :signed #xE :gamma 0 :unsigned-remap 0 :signed-remap 3))
       (ctl (gfx-ref g texture 0 control)))
  (tm-check "R5G6B5 signed spec 5/6/5 + CLAMPED"
            (list (ldb (byte 4 4) ctl) (rsx-texture-signed-spec *tm-rsx* 0))
            (list #x7 (logior 3 (ash 4 3) (ash 3 6) (ash 1 12)))))

;; 4. fp-signed-tex-lane-n exhaustive on 4/5/6/8-bit and corner cases on 16-bit for NORMAL & CLAMPED
(defun tm-check-width (label wkind bits clamped samples)
  (let ((maxu (float (1- (ash 1 bits)) 1.0))
        (half (ash 1 (1- bits)))
        (bias (ash 1 bits))
        (posmax (float (1- (ash 1 (1- bits))) 1.0))
        (lo (if (= clamped 1) 0.0 -1.0))
        (miss 0))
    (dolist (u samples)
      (let* ((x (f32-bits (/ (float u 1.0) maxu)))
             (got (isa.rsx::fp-signed-tex-lane-n x wkind clamped))
             (s (if (>= u half) (- u bias) u))
             (want (f32-bits (max (/ (float s 1.0) posmax) lo))))
        (unless (= got want) (incf miss))))
    (tm-check label miss 0)))

(tm-check-width "snorm4 NORMAL (all 16)"   2 4  0 (loop for u below 16 collect u))
(tm-check-width "snorm4 CLAMPED (all 16)"  2 4  1 (loop for u below 16 collect u))
(tm-check-width "snorm5 NORMAL (all 32)"   3 5  0 (loop for u below 32 collect u))
(tm-check-width "snorm5 CLAMPED (all 32)"  3 5  1 (loop for u below 32 collect u))
(tm-check-width "snorm6 NORMAL (all 64)"   4 6  0 (loop for u below 64 collect u))
(tm-check-width "snorm6 CLAMPED (all 64)"  4 6  1 (loop for u below 64 collect u))
(tm-check-width "snorm8 NORMAL (all 256)"  0 8  0 (loop for u below 256 collect u))
(tm-check-width "snorm8 CLAMPED (all 256)" 0 8  1 (loop for u below 256 collect u))
(tm-check-width "snorm16 NORMAL (corners)" 1 16 0 '(0 1 127 16384 32766 32767 32768 32769 49152 65534 65535))
(tm-check-width "snorm16 CLAMPED (corners)" 1 16 1 '(0 1 127 16384 32766 32767 32768 32769 49152 65534 65535))
