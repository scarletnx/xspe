;;;; ubwc.lisp - the UBWC layout (src/isa/adreno/ubwc.lisp) against its facts: Mesa's fd6 layout test
;;;; ([MESAFD], src/freedreno/fdl/fd6_layout_test.c: its one single-level case, and the first level's pitches of the
;;;; others) and gralloc's UBWC buffers on the POCO F8 Pro (tests/isa/adreno/ahbprobe.c with VENDOR_0: the stride in
;;;; bytes and the dma-buf's size). Each line says ok or MISMATCH with the values.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.adreno)

(defun ubwc-say (what got want)
  (format t "~A: ~D~:[, not ~D: MISMATCH~;~*~]~%" what got (= got want) want))

;; Mesa: R8G8B8A8 16384 x 129, one level: the colour plane at 1024 * 48, its pitch 16384 * 4, the flags' pitch 1024
(ubwc-say "mesa 16384x129x4 flag pitch" (ubwc-flag-pitch 16384 4) 1024)
(ubwc-say "mesa 16384x129x4 colour offset" (ubwc-flag-size 16384 129 4) (* 1024 48))
(ubwc-say "mesa 16384x129x4 pitch" (ubwc-pitch 16384 4) (* 16384 4))
;; Mesa: the first level's pitches of its mipmapped cases (their flag planes are power-of-two sized, not ours)
(ubwc-say "mesa 1024x1x4 pitch" (ubwc-pitch 1024 4) 4096)
(ubwc-say "mesa 1024x1x4 flag pitch" (ubwc-flag-pitch 1024 4) 64)
(ubwc-say "mesa 2049x128x4 pitch" (ubwc-pitch 2049 4) 8448)
(ubwc-say "mesa 16384x1x2 pitch" (ubwc-pitch 16384 2) 32768)
(ubwc-say "mesa 16384x1x2 flag pitch" (ubwc-flag-pitch 16384 2) 1024)
;; the F8: gralloc's stride x 4 and the dma-buf's bytes, RGBA8 with VENDOR_0
(dolist (f '((1280 720 5120 3710976) (1920 1080 7680 8392704) (2400 1080 9728 10637312)
             (1080 2400 4352 10522624) (2712 1220 11008 13623296) (1220 2712 5120 14016512)
             (640 448 2560 1155072) (512 512 2048 1056768) (100 100 512 61440)
             (2049 129 8448 1228800) (4096 2160 16384 35528704)))
  (destructuring-bind (w h pitch size) f
    (ubwc-say (format nil "f8 ~Dx~D pitch" w h) (ubwc-pitch w 4) pitch)
    (ubwc-say (format nil "f8 ~Dx~D size" w h) (ubwc-size w h 4) size)))
;; 3 bytes a pixel is none of android_sc's formats: every value 0
(format t "3 bytes a pixel: flag pitch ~D, pitch ~D, size ~D~%" (ubwc-flag-pitch 640 3) (ubwc-pitch 640 3)
        (ubwc-size 640 448 3))
;; model-derived UBWC, GMEM, UCHE, and compute shared-memory facts (defmodel)
(format t "model ~A: ubwc-mode ~D, hbb ~D, channels ~D, swizzle ~D, shift ~D, nc-mode ~8,'0X~%"
        (adreno-model) +ubwc-mode+ +ubwc-highest-bank-bit+ (ubwc-macrotile-channels +ubwc-mode+)
        (ubwc-bank-swizzle-levels +ubwc-mode+) (ubwc-bank-shift +ubwc-highest-bank-bit+)
        (ubwc-tpl1-nc-mode-cntl +ubwc-mode+ +ubwc-highest-bank-bit+))
(format t "gmem ~D, uche ~X, tile 128x128x4 ~D (fits ~D), tile 1920x1080x4 (fits ~D), uche+4096 ~X, oob ~X~%"
        +adreno-gmem-size+ +adreno-uche-gmem-vaddr+ (adreno-gmem-tile-bytes 128 128 4)
        (adreno-tile-fits-gmem-p 128 128 4) (adreno-tile-fits-gmem-p 1920 1080 4)
        (adreno-uche-gmem-addr 4096) (adreno-uche-gmem-addr +adreno-gmem-size+))
(format t "cs-shared max ~D: 16384 valid ~D units ~D, over valid ~D units ~D~%"
        +acs-shared-mem-max+ (adreno-cs-shared-valid-p 16384) (adreno-cs-shared-size-units 16384)
        (adreno-cs-shared-valid-p (+ +acs-shared-mem-max+ 1024))
        (adreno-cs-shared-size-units (+ +acs-shared-mem-max+ 1024)))
