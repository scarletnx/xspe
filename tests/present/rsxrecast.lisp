;; Target format change and SPU-owned memory rules (src/isa/rsx/shared.lisp, src/core/gfx/replay.lisp,
;; src/sys/ps3/present.lisp):
;;   (a) SPU covers the whole surface between a notice and a format switch (4 bpp -> 8 bpp): zero write-back over guest
;;       memory, SPU bytes intact.
;;   (b) SPU covers half the surface between a notice and a format switch: new target is initialized on GPU directly
;;       from the old target's bytes (reinterpreting endianness on GPU) with SPU lines overlaid on top, so the untouched
;;       half holds the old drawing reinterpreted in the new format.
;;   (c) Nobody writes and an SPU reads after a notice (main RAM and SPU-read VRAM): surface is still written back
;;       before the notice; a late give-rect skips SPU-written lines while delivering the rest.
;;   (d) Packed different-stride format switch (4 bpp pitch 256 -> 8 bpp pitch 512) on GPU.
;;   (e) Round-trip 8 bpp -> 4 bpp on GPU.
;;   (f) An SPU writes one line of a surface that is read, before the notice: after the notice all other lines hold the
;;       RSX drawing and that line holds the SPU's bytes (including when the SPU wrote after RSX-SHARED-TAKE).
;;   (g) The last 128-byte line behind a surface's end, shared with an SPU variable, is written each frame: the surface
;;       is still given every frame and the variable is untouched.
;;   (h) Shrinking/partial-coverage recast (64x32 4 bpp -> 32x16 8 bpp) declines GPU recast so rsx-give-rect
;;       preserves the uncopied tail (rows 16..31) before PRESENT-TARGET-DRAWN clears old-img's dirty bit.
;;   (i) A newer dirty target at an offset address (address + 16*pitch) declines recast from an older target at
;;       address so rsx-give-rect orders both and the newer offset target is never clobbered.
;;   (j) A VRAM surface copied into main RAM which an SPU reads after a notice, whose VRAM source then changes
;;       format (4 bpp -> 8 bpp): the main-RAM copy still reaches memory with all lines intact.
;;   (k) Two SPU takes before the format switch (4 bpp -> 8 bpp): half of the SPU lines are consumed by an earlier
;;       take on the old 4 bpp target, the other half arrive before the switch; both halves survive intact.
;;   (l) Cross-bpp texture sampling of a ping-ponging 64x32 1 bpp B8 <-> 16x32 4 bpp A8R8G8B8 target across two
;;       frames with distinct values (proving same-frame freshness, 0 write-backs while GPU-only, and that an
;;       external reader after a notice receives the exact bytes in guest RAM).
;; Lowered with the vulkan resolute (tests/present/gpu.cmake), the pixels are the device's.
;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.ps3.present)

(defconstant +io+ #x10000000)
(defconstant +control+ #x0FFFF000)
(defconstant +labels+ #x0FF00000)
(defconstant +vram+ #xC0000000)
(defconstant +w+ 64)
(defconstant +h+ 32)
(defconstant +pitch4+ 256)              ; 64 * 4 bytes (packed 4 bpp)
(defconstant +pitch8+ 512)              ; 64 * 8 bytes (packed 8 bpp, also strided 4 bpp)
(defconstant +src4+ #x100000)           ; local 64x32 A8R8G8B8 source picture
(defconstant +surf-a+ #x200000)         ; Case (a): VRAM full SPU overwrite between notice and 4->8 switch
(defconstant +surf-b+ #x240000)         ; Case (b) & (e): VRAM half SPU overwrite (4->8) + round-trip (8->4)
(defconstant +surf-c1+ #x300000)        ; Case (c1): main RAM (+io+ + #x300000) unread SPU read after notice
(defconstant +surf-c2+ #x280000)        ; Case (c2): VRAM SPU read after notice
(defconstant +surf-c3+ #x2C0000)        ; Case (c3): VRAM SPU line preserved while rest given on give-rect
(defconstant +surf-d+ #x300000)         ; Case (d): VRAM packed 4 bpp pitch 256 -> 8 bpp pitch 512
(defconstant +surf-e+ #x320000)         ; Case (e): VRAM full-coverage round-trip 8 bpp 32x32 -> 4 bpp 64x32
(defconstant +surf-f+ #x340000)         ; Case (f): main RAM 1 SPU line before notice, rest holds RSX drawing
(defconstant +surf-f2+ #x360000)        ; Case (f2): main RAM concurrent SPU write (bit 1 set, *shared-line* drained)
(defconstant +surf-g+ #x380000)         ; Case (g): main RAM 48x31 (pitch 192, 5952 B) sharing last 128B line with var
(defconstant +surf-h+ #x340000)         ; Case (h): VRAM partial-coverage recast (64x32 4 bpp -> 32x16 8 bpp)
(defconstant +surf-i+ #x380000)         ; Case (i): VRAM older target at base + newer overlapping target at +16*256
(defconstant +surf-j-src+ #x3C0000)     ; Case (j): VRAM source copied to main RAM before switching 4->8 bpp
(defconstant +surf-j-main+ #x3C0000)    ; Case (j): main-RAM (+io+ + #x3C0000) copy read by SPU after notice
(defconstant +surf-k+ #x400000)         ; Case (k): VRAM 4->8 bpp switch with 2 SPU takes before switch
(defconstant +surf-l1+ #x440000)        ; Case (l): VRAM 64x32 1 bpp B8 <-> 16x32 4 bpp A8R8G8B8 cross-bpp target
(defconstant +surf-l2+ #x480000)        ; Case (l): VRAM 16x32 4 bpp intermediate target
(defconstant +surf-l-out+ #x400000)     ; Case (l): main-RAM (+io+ + #x400000) consumer sampling +surf-l1+ as B8
(defconstant +gw+ 48)
(defconstant +gh+ 31)
(defconstant +gpitch+ 192)              ; 48 * 4; 31 * 192 = 5952 = 46 * 128 + 64
(defconstant +gvar-off+ 5952)           ; variable right behind surf-g's end, sharing 128B line 46 [5888..6015]
(defconstant +bg-word+ #x34003000)      ; exact fp16 pair (0.25, 0.125)
(defconstant +spu-word+ #x44004200)     ; exact fp16 pair (4.0, 3.0)
(defconstant +spu-word-2+ #x46004500)   ; exact fp16 pair (6.0, 5.0)
(defconstant +spu-word-3+ #x48004700)   ; exact fp16 pair (8.0, 7.0)
(defconstant +var-word-1+ #x13572468)
(defconstant +var-word-2+ #x2468ACE0)

(defmacro define-words (name form)
  (let ((words (eval form)))
    `(progn
       (declaim (type (simple-array (unsigned-byte 32) (,(length words))) ,name))
       (defparameter ,name (make-array ,(length words) :element-type '(unsigned-byte 32)
                                                       :initial-contents ',words)))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun recast-vp-words ()
    "o[0] = v[0], o[1] = v[3]"
    (loop for i in (list (isa.rsx::vp-assemble :vec 'isa.rsx::vmov :vres t :dst 0 :isrc 0
                                               :src0 (isa.rsx::vp-src-bits :input 0))
                         (isa.rsx::vp-assemble :vec 'isa.rsx::vmov :vres t :dst 1 :isrc 3
                                               :src0 (isa.rsx::vp-src-bits :input 0) :end t))
          append (loop for k below 4 collect (ldb (byte 32 (* 32 (- 3 k))) i))))

  (defun recast-fp-words ()
    "local #x20000: R0 = TEX0(WPOS / (64, 32)); local #x20040: R0 = COL0"
    (append (isa.rsx::fp-memory-words
             (list (isa.rsx::fp-assemble 'isa.rsx::mul :dst 1 :attr 0 :src0 (isa.rsx::fp-src-bits :input 0)
                                         :src1 (isa.rsx::fp-src-bits :const 0))
                   (isa.rsx::fp-constant (/ 1.0 64) (/ 1.0 32) 0.0 0.0)
                   (isa.rsx::fp-assemble 'isa.rsx::tex :dst 0 :tex 0 :src0 (isa.rsx::fp-src-bits :temp 1) :end t)))
            (make-list 4 :initial-element 0)
            (isa.rsx::fp-memory-words
             (list (isa.rsx::fp-assemble 'isa.rsx::mov :dst 0 :attr 1 :src0 (isa.rsx::fp-src-bits :input 0) :end t)))))

  (defun surface-sz (place offset fmt w h pitch)
    `((NV4097_SET_CONTEXT_DMA_COLOR_A ,(ecase place (:local #xFEED0000) (:main #xFEED0001)))
      (NV4097_SET_SURFACE_CLIP_HORIZONTAL ,(ash w 16) ,(ash h 16) ,fmt ,pitch ,offset)
      (NV4097_SET_VIEWPORT_HORIZONTAL ,(ash w 16) ,(ash h 16))
      (NV4097_SET_VIEWPORT_OFFSET ,(* 0.5 w) ,(* 0.5 h) 0.5 0.0 ,(* 0.5 w) ,(* 0.5 h) 0.5 0.0)
      (NV4097_SET_SCISSOR_HORIZONTAL ,(ash w 16) ,(ash h 16))
      (NV4097_SET_CLEAR_RECT_HORIZONTAL ,(ash w 16) ,(ash h 16))))

  (defun surface (place offset fmt pitch)
    (surface-sz place offset fmt 64 32 pitch))

  (defun quad (program)
    `((NV4097_SET_SHADER_PROGRAM ,program)
      (NV4097_SET_BEGIN_END 8) (NV4097_DRAW_ARRAYS ,(ash 3 24)) (NV4097_SET_BEGIN_END 0)))

  (defun draw-tex (offset fmt w h pitch)
    `((NV4097_SET_TEXTURE_OFFSET ,offset
                                 ,(logior 1 8 (ash 2 4) (ash fmt 8) (ash 1 16))
                                 #x00030303 #x80000000 #xAAE4 ,(logior (ash 1 16) (ash 1 24))
                                 ,(logior (ash w 16) h))
      (NV4097_SET_TEXTURE_CONTROL3 ,pitch)
      ,@(quad #x20001)))

  (defun draw-src4 ()
    (draw-tex #x100000 #xA5 64 32 256))

  (defun draw-corner (place offset fmt pitch)
    `(,@(surface place offset fmt pitch)
      (NV4097_SET_SCISSOR_HORIZONTAL ,(ash 4 16) ,(ash 4 16))
      ,@(quad #x20041)
      (NV4097_SET_SCISSOR_HORIZONTAL ,(ash 64 16) ,(ash 32 16))))

  (defparameter *notice* '((NV406E_SET_REFERENCE 1)))

  (defparameter *recast-source*
    `((NV4097_SET_SURFACE_COLOR_TARGET 1)
      (NV4097_SET_COLOR_MASK #x01010101)
      (NV4097_SET_TRANSFORM_PROGRAM_LOAD 0)
      (NV4097_SET_TRANSFORM_PROGRAM ,@(recast-vp-words))
      (NV4097_SET_TRANSFORM_PROGRAM_START 0)
      (NV4097_SET_VERTEX_ATTRIB_OUTPUT_MASK 3)
      (NV4097_SET_SHADER_CONTROL #x40)
      (NV4097_SET_VERTEX_DATA_ARRAY_OFFSET #x80100000 0 0 #x80100100)
      (NV4097_SET_VERTEX_DATA_ARRAY_FORMAT #x1042 0 0 #x0444)
      ;; Case (a): draw 4 bpp into +surf-a+ + notice (not owed), then switch to 8 bpp + notice
      ,@(surface :local #x200000 #x108 512) ,@(draw-src4) ,@*notice*
      step-1
      ,@(draw-corner :local #x200000 #x10B 512)
      step-2
      ,@*notice*
      step-3
      ;; Case (b): draw 4 bpp into +surf-b+ + notice (not owed), then switch to 8 bpp + notice
      ,@(surface :local #x240000 #x108 512) ,@(draw-src4) ,@*notice*
      step-4
      ,@(draw-corner :local #x240000 #x10B 512)
      step-5
      ,@*notice*
      step-6
      ;; Case (c1) & (c2): main RAM + SPU-read VRAM, nobody wrote, notice writes both back
      ,@(surface :main #x300000 #x108 256) ,@(draw-src4)
      ,@(surface :local #x280000 #x108 256) ,@(draw-src4) ,@*notice*
      step-7
      ;; Case (c3): draw 4 bpp into +surf-c3+ + notice (not owed)
      ,@(surface :local #x2C0000 #x108 512) ,@(draw-src4) ,@*notice*
      step-8
      ;; Case (d): draw packed 4 bpp (pitch 256) into +surf-d+ + notice (not owed), then 8 bpp pitch 512 + notice
      ,@(surface :local #x300000 #x108 256) ,@(draw-src4) ,@*notice*
      step-9
      ,@(draw-corner :local #x300000 #x10B 512)
      step-10
      ,@*notice*
      step-11
      ;; Case (e): full-coverage round-trip 4 bpp 64x32 -> 8 bpp 32x32 -> 4 bpp 64x32 (pitch 256)
      ,@(surface :local #x320000 #x108 256) ,@(draw-src4) ,@*notice*
      ,@(surface-sz :local #x320000 #x10B 32 32 256)
      (NV4097_SET_SCISSOR_HORIZONTAL ,(ash 4 16) ,(ash 4 16))
      ,@(quad #x20041)
      (NV4097_SET_SCISSOR_HORIZONTAL ,(ash 32 16) ,(ash 32 16))
      step-12
      ,@(draw-corner :local #x320000 #x108 256)
      step-13
      ,@*notice*
      step-14
      ;; Case (f): draw main-RAM +surf-f+, SPU writes 1 line BEFORE notice, then notice
      ,@(surface :main #x340000 #x108 256) ,@(draw-src4)
      step-15
      ,@*notice*
      step-16
      ;; Case (f2): draw main-RAM +surf-f2+, SPU writes 1 line whose *shared-line* is drained, then notice
      ,@(surface :main #x360000 #x108 256) ,@(draw-src4)
      step-17
      ,@*notice*
      step-18
      ;; Case (g): 48x31 main-RAM +surf-g+ (5952 B) sharing last 128B line with variable, 2 frames
      ,@(surface-sz :main #x380000 #x108 48 31 192) ,@(draw-src4)
      step-19
      ,@*notice*
      step-20
      ,@(surface-sz :main #x380000 #x108 48 31 192)
      (NV4097_SET_COLOR_CLEAR_VALUE #xFF010203) (NV4097_CLEAR_SURFACE #xF0)
      step-21
      ,@*notice*
      step-22
      ;; Case (h): draw 64x32 4 bpp into +surf-h+ (no notice), switch to 32x16 8 bpp (partial coverage), then notice
      ,@(surface :local #x340000 #x108 256) ,@(draw-src4)
      step-23
      ,@(surface-sz :local #x340000 #x10B 32 16 256)
      (NV4097_SET_SCISSOR_HORIZONTAL ,(ash 4 16) ,(ash 4 16))
      ,@(quad #x20041)
      (NV4097_SET_SCISSOR_HORIZONTAL ,(ash 32 16) ,(ash 16 16))
      step-24
      ,@*notice*
      step-25
      ;; Case (i): Target A 64x32 4 bpp at +surf-i+, Target B 64x16 clear +spu-word-2+ at +surf-i+ + 16*256,
      ;; then Target C 32x32 8 bpp at +surf-i+ (must decline recast so Target B is not overwritten by stale A)
      ,@(surface :local #x380000 #x108 256) ,@(draw-src4)
      ,@(surface-sz :local (+ #x380000 (* 16 256)) #x108 64 16 256)
      (NV4097_SET_COLOR_CLEAR_VALUE #x46004500) (NV4097_CLEAR_SURFACE #xF0)
      step-26
      ,@(surface-sz :local #x380000 #x10B 32 32 256)
      (NV4097_SET_SCISSOR_HORIZONTAL ,(ash 4 16) ,(ash 4 16))
      ,@(quad #x20041)
      (NV4097_SET_SCISSOR_HORIZONTAL ,(ash 32 16) ,(ash 32 16))
      step-27
      ,@*notice*
      step-28
      ;; Case (j): draw VRAM +surf-j-src+ (4 bpp), copy to main RAM +surf-j-main+, notice, then switch src to 8 bpp
      ,@(surface :local #x3C0000 #x108 512) ,@(draw-src4)
      ,@(surface :main #x3C0000 #x108 256) ,@(draw-tex #x3C0000 #xA5 64 32 512)
      ,@*notice*
      step-29
      ,@(draw-corner :local #x3C0000 #x10B 512)
      step-30
      ;; Case (k): draw VRAM +surf-k+ (4 bpp) + notice, then SPU batch1 + take1 + SPU batch2 + switch to 8 bpp + notice
      ,@(surface :local #x400000 #x108 512) ,@(draw-src4) ,@*notice*
      step-31
      ,@(draw-corner :local #x400000 #x10B 512)
      step-32
      ,@*notice*
      step-33
      ;; Case (l) Frame 1: clear +surf-l1+ (64x32 B8) = #x40, sample as 16x32 A8R8G8B8 -> +surf-l2+,
      ;; draw +surf-l1+ (16x32 A8R8G8B8) from +surf-l2+, sample +surf-l1+ as 64x32 B8 -> main RAM +surf-l-out+, notice
      ,@(surface-sz :local #x440000 #x109 64 32 64)
      (NV4097_SET_COLOR_CLEAR_VALUE #x40404040) (NV4097_CLEAR_SURFACE #xF0)
      ,@(surface-sz :local #x480000 #x108 16 32 64) ,@(draw-tex #x440000 #xA5 16 32 64)
      ,@(surface-sz :local #x440000 #x108 16 32 64) ,@(draw-tex #x480000 #xA5 16 32 64)
      ,@(surface :main #x400000 #x108 256) ,@(draw-tex #x440000 #xA1 64 32 64)
      ,@*notice*
      step-34
      ;; Case (l) Frame 2: same cycle with #xC0 (proves same-frame freshness, not cached Frame 1 #x40)
      ,@(surface-sz :local #x440000 #x109 64 32 64)
      (NV4097_SET_COLOR_CLEAR_VALUE #xC0C0C0C0) (NV4097_CLEAR_SURFACE #xF0)
      ,@(surface-sz :local #x480000 #x108 16 32 64) ,@(draw-tex #x440000 #xA5 16 32 64)
      ,@(surface-sz :local #x440000 #x108 16 32 64) ,@(draw-tex #x480000 #xA5 16 32 64)
      ,@(surface :main #x400000 #x108 256) ,@(draw-tex #x440000 #xA1 64 32 64)
      ,@*notice*
      step-35
      ;; Case (l) external reader notice after SPU marks +surf-l1+ as read
      ,@*notice*
      step-36
      (:jump step-36))))

(define-words *stream* (rsx-assemble #x1000 *recast-source*))
(define-words *fragment-programs* (recast-fp-words))
(define-words *positions* (mapcar #'f32-bits '(-1.0 -1.0 0.5 1.0  1.0 -1.0 0.5 1.0  1.0 1.0 0.5 1.0  -1.0 1.0 0.5 1.0)))
(define-words *recast-steps* (let ((labels (rsx-assemble-labels #x1000 *recast-source*)))
                        (loop for k from 1 to 36
                              collect (cdr (assoc (format nil "STEP-~D" k) labels
                                                  :key #'symbol-name :test #'string=)))))

(declaim (type rsx *rsx*))
(defvar *rsx* (make-rsx))

(defmacro put-words (ea words)
  `(dotimes (i (length ,words)) (mem-write 32 (+ ,ea (* 4 i)) (aref ,words i))))

(defun recast-run (k)
  (declare (type (unsigned-byte 32) k))
  (let ((r *rsx*))
    (mem-write 32 +control+ (aref *recast-steps* (- k 1)))
    (rsx-run r 2000)
    (unless (= (rsx-status r) +rsx-idle+)
      (host-write-string "status ") (host-write-udec (rsx-status r)) (host-newline)))
  nil)

(defun texel4 (x y)
  "distinct exact fp16 pair per 4-byte texel (X, Y) in A8R8G8B8: A/R = hi16, G/B = lo16"
  (declare (type (unsigned-byte 32) x y))
  (let ((hi (logior #x3800 (ash (logand (+ x y) 7) 8)))
        (lo (logior #x4000 (ash (logand (+ (* x 3) y) 7) 8))))
    (declare (type (unsigned-byte 32) hi lo))
    (logior (ash hi 16) lo)))

(defun fill-bg (base pitch &optional (rows +h+))
  (declare (type (unsigned-byte 32) base pitch rows))
  (let ((words (ash pitch -2)))
    (declare (type (unsigned-byte 32) words))
    (dotimes (y rows)
      (dotimes (w words)
        (mem-write 32 (+ base (* y pitch) (* 4 w)) +bg-word+))))
  nil)

(defun spu-line (base row word &optional (pitch +pitch8+))
  (declare (type (unsigned-byte 32) base row word pitch))
  (let ((ea (+ base (* row pitch))))
    (declare (type (unsigned-byte 32) ea))
    (dotimes (i 32) (mem-write 32 (+ ea (* 4 i)) word))
    (rsx-shared-moved nil ea 128))
  nil)

(defun spu-rows (base y0 y1 word)
  "SPU writes every 128-byte line of rows [Y0, Y1) (full pitch 512) with WORD"
  (declare (type (unsigned-byte 32) base y0 y1 word))
  (loop for y from y0 below y1 do
    (let ((ea (+ base (* y +pitch8+))))
      (declare (type (unsigned-byte 32) ea))
      (dotimes (i 128) (mem-write 32 (+ ea (* 4 i)) word))
      (rsx-shared-moved nil ea +pitch8+)))
  nil)

(defun count-line (base row word &optional (pitch +pitch8+))
  (declare (type (unsigned-byte 32) base row word pitch))
  (let ((ea (+ base (* row pitch))) (right 0))
    (declare (type (unsigned-byte 32) ea right))
    (dotimes (i 32 right)
      (when (= (mem-read 32 (+ ea (* 4 i))) word) (setq right (+ right 1))))))

(defun count-rows-word (base y0 y1 word)
  (declare (type (unsigned-byte 32) base y0 y1 word))
  (let ((right 0))
    (declare (type (unsigned-byte 32) right))
    (loop for y from y0 below y1 do
      (dotimes (i 128)
        (when (= (mem-read 32 (+ base (* y +pitch8+) (* 4 i))) word) (setq right (+ right 1)))))
    right))

(defun say-frac (label got want)
  (declare (type (unsigned-byte 32) got want))
  (host-write-string label) (host-write-string ": ")
  (host-write-udec got) (host-write-string " of ") (host-write-udec want) (host-newline)
  nil)

(defun say-num (label got)
  (declare (type (unsigned-byte 32) got))
  (host-write-string label) (host-write-string ": ") (host-write-udec got) (host-newline)
  nil)

(define-entry main "main" ()
  (let ((r *rsx*)
        (surf-a (+ +vram+ +surf-a+))
        (surf-b (+ +vram+ +surf-b+))
        (surf-c1 (+ +io+ +surf-c1+))
        (surf-c2 (+ +vram+ +surf-c2+))
        (surf-c3 (+ +vram+ +surf-c3+))
        (surf-d (+ +vram+ +surf-d+))
        (surf-e (+ +vram+ +surf-e+))
        (surf-f (+ +io+ +surf-f+))
        (surf-f2 (+ +io+ +surf-f2+))
        (surf-g (+ +io+ +surf-g+))
        (surf-h (+ +vram+ +surf-h+))
        (surf-i (+ +vram+ +surf-i+))
        (surf-j-src (+ +vram+ +surf-j-src+))
        (surf-j-main (+ +io+ +surf-j-main+))
        (surf-k (+ +vram+ +surf-k+))
        (surf-l1 (+ +vram+ +surf-l1+))
        (surf-l2 (+ +vram+ +surf-l2+))
        (surf-l-out (+ +io+ +surf-l-out+)))
    (declare (type (unsigned-byte 32) surf-a surf-b surf-c1 surf-c2 surf-c3 surf-d surf-e surf-f surf-f2 surf-g
                                      surf-h surf-i surf-j-src surf-j-main surf-k surf-l1 surf-l2 surf-l-out))
    (setf (rsx-io-base r) +io+ (rsx-io-size r) #x1000000 (rsx-control r) +control+ (rsx-label-base r) +labels+
          (aref (rsx-display-width r) 0) 16 (aref (rsx-display-height r) 0) 16
          (aref (rsx-display-pitch r) 0) 64 (rsx-display-count r) 1)
    (rsx-map-io r +io+ 0 #x1000000)
    (put-words (+ +io+ #x100000) *positions*)
    (dotimes (i 4) (mem-write 32 (+ +io+ #x100100 (* 4 i)) #x3C003C00))
    (put-words #xC0020000 *fragment-programs*)
    (put-words (+ +io+ #x1000) *stream*)
    (mem-write 32 (+ +control+ 4) #x1000)
    (when (/= (present-open 16 16 2) 0)
      (host-write-string "SKIP: no Vulkan device") (host-newline)
      (return-from main nil))
    (dotimes (y +h+)
      (dotimes (x +w+)
        (mem-write 32 (+ +vram+ +src4+ (* y +pitch4+) (* 4 x)) (texel4 x y))))
    (fill-bg surf-a +pitch8+)
    (fill-bg surf-b +pitch8+)
    (fill-bg surf-c1 +pitch4+)
    (fill-bg surf-c2 +pitch4+)
    (fill-bg surf-c3 +pitch8+)
    (fill-bg surf-d +pitch8+)
    (fill-bg surf-e +pitch4+)
    (fill-bg surf-f +pitch4+)
    (fill-bg surf-f2 +pitch4+)
    (fill-bg surf-g +gpitch+ +gh+)
    (fill-bg surf-h +pitch4+)
    (fill-bg surf-i +pitch4+)
    (fill-bg surf-j-src +pitch8+)
    (fill-bg surf-j-main +pitch4+)
    (fill-bg surf-k +pitch8+)
    (fill-bg surf-l1 64)
    (fill-bg surf-l2 64)
    (fill-bg surf-l-out +pitch4+)

    ;; ---- Case (a): SPU covers ALL of surf-a between notice and 4->8 format switch ----
    (recast-run 1)
    (spu-rows surf-a 0 +h+ +spu-word+)
    (let ((gives0 *rsx-gives*))
      (declare (type (unsigned-byte 32) gives0))
      (recast-run 2)
      (say-num "case_a write-backs during switch" (- *rsx-gives* gives0))
      (say-frac "case_a guest all rows intact before notice" (count-rows-word surf-a 0 +h+ +spu-word+) (* +h+ 128)))
    (rsx-shared-moved t surf-a 128)
    (recast-run 3)
    (say-frac "case_a final non-corner rows equal SPU" (count-rows-word surf-a 4 +h+ +spu-word+) (* 28 128))

    ;; ---- Case (b): SPU covers HALF (top 16 rows) of surf-b between notice and 4->8 switch ----
    (recast-run 4)
    (spu-rows surf-b 0 16 +spu-word-2+)
    (let ((gives1 *rsx-gives*))
      (declare (type (unsigned-byte 32) gives1))
      (recast-run 5)
      (say-num "case_b write-backs during switch" (- *rsx-gives* gives1))
      (say-frac "case_b guest SPU top half intact before notice" (count-rows-word surf-b 0 16 +spu-word-2+) (* 16 128))
      (say-frac "case_b guest bottom half untouched before notice" (count-rows-word surf-b 16 +h+ +bg-word+) (* 16 128)))
    (rsx-shared-moved t surf-b 128)
    (recast-run 6)
    (let ((bot-left 0) (bot-right 0))
      (declare (type (unsigned-byte 32) bot-left bot-right))
      (loop for y from 16 below +h+ do
        (dotimes (x +w+)
          (when (= (mem-read 32 (+ surf-b (* y +pitch8+) (* 4 x))) (texel4 x y))
            (setq bot-left (+ bot-left 1))))
        (loop for w from 64 below 128 do
          (when (= (mem-read 32 (+ surf-b (* y +pitch8+) (* 4 w))) +bg-word+)
            (setq bot-right (+ bot-right 1)))))
      (say-frac "case_b top half SPU preserved" (count-rows-word surf-b 4 16 +spu-word-2+) (* 12 128))
      (say-frac "case_b bottom-left recasted from 4 bpp" bot-left (* 16 +w+))
      (say-frac "case_b bottom-right guest background" bot-right (* 16 64)))

    ;; ---- Case (c): nobody wrote & SPU reads after notice; give-rect skips SPU line, delivers rest ----
    (rsx-shared-note surf-c2 (* +h+ +pitch4+))
    (rsx-shared-moved t surf-c2 128)
    (recast-run 7)
    (let ((c1-ok 0) (c2-ok 0))
      (declare (type (unsigned-byte 32) c1-ok c2-ok))
      (dotimes (y +h+)
        (dotimes (x +w+)
          (when (= (mem-read 32 (+ surf-c1 (* y +pitch4+) (* 4 x))) (texel4 x y))
            (setq c1-ok (+ c1-ok 1)))
          (when (= (mem-read 32 (+ surf-c2 (* y +pitch4+) (* 4 x))) (texel4 x y))
            (setq c2-ok (+ c2-ok 1)))))
      (say-frac "case_c1 main-RAM read after notice" c1-ok (* +w+ +h+))
      (say-frac "case_c2 VRAM read after notice" c2-ok (* +w+ +h+)))
    (recast-run 8)
    (spu-line surf-c3 10 +spu-word-3+)
    (rsx-give-rect *present* r surf-c3 +pitch8+ +pitch4+ +h+ 0)
    (let ((c3-rest 0))
      (declare (type (unsigned-byte 32) c3-rest))
      (dotimes (y +h+)
        (dotimes (x +w+)
          (unless (and (= y 10) (< x 32))
            (when (= (mem-read 32 (+ surf-c3 (* y +pitch8+) (* 4 x))) (texel4 x y))
              (setq c3-rest (+ c3-rest 1))))))
      (say-frac "case_c3 non-SPU lines delivered by give-rect" c3-rest (- (* +w+ +h+) 32))
      (say-frac "case_c3 guest SPU line intact after give-rect" (count-line surf-c3 10 +spu-word-3+) 32))

    ;; ---- Case (d): packed different stride (4 bpp pitch 256 -> 8 bpp pitch 512) + SPU line ----
    (recast-run 9)
    (spu-line surf-d 5 +spu-word+)
    (let ((gives3 *rsx-gives*))
      (declare (type (unsigned-byte 32) gives3))
      (recast-run 10)
      (say-num "case_d write-backs during switch" (- *rsx-gives* gives3))
      (say-frac "case_d guest SPU line intact before notice" (count-line surf-d 5 +spu-word+) 32))
    (rsx-shared-moved t surf-d 128)
    (recast-run 11)
    (let ((top-ok 0) (bot-ok 0))
      (declare (type (unsigned-byte 32) top-ok bot-ok))
      (loop for y from 4 below 16 do
        (dotimes (w 128)
          (unless (and (= y 5) (< w 32))
            (let* ((ox (logand w 63)) (oy (+ (* y 2) (ash w -6))))
              (declare (type (unsigned-byte 32) ox oy))
              (when (= (mem-read 32 (+ surf-d (* y +pitch8+) (* 4 w))) (texel4 ox oy))
                (setq top-ok (+ top-ok 1)))))))
      (loop for y from 16 below +h+ do
        (dotimes (w 128)
          (when (= (mem-read 32 (+ surf-d (* y +pitch8+) (* 4 w))) +bg-word+)
            (setq bot-ok (+ bot-ok 1)))))
      (say-frac "case_d recasted top half from packed 4 bpp" top-ok (- (* 12 128) 32))
      (say-frac "case_d row5 SPU line preserved" (count-line surf-d 5 +spu-word+) 32)
      (say-frac "case_d bottom half guest background" bot-ok (* 16 128)))

    ;; ---- Case (e): full-coverage round-trip 8 bpp 32x32 -> 4 bpp 64x32 on surf-e + SPU line ----
    (recast-run 12)
    (spu-line surf-e 12 +spu-word-3+ +pitch4+)
    (let ((gives4 *rsx-gives*))
      (declare (type (unsigned-byte 32) gives4))
      (recast-run 13)
      (say-num "case_e write-backs during switch" (- *rsx-gives* gives4))
      (say-frac "case_e guest SPU line intact before notice" (count-line surf-e 12 +spu-word-3+ +pitch4+) 32))
    (rsx-shared-moved t surf-e 128)
    (recast-run 14)
    (let ((rt-ok 0))
      (declare (type (unsigned-byte 32) rt-ok))
      (loop for y from 16 below +h+ do
        (dotimes (x +w+)
          (when (= (mem-read 32 (+ surf-e (* y +pitch4+) (* 4 x))) (texel4 x y))
            (setq rt-ok (+ rt-ok 1)))))
      (say-frac "case_e bottom half round-trip to 4 bpp" rt-ok (* 16 +w+))
      (say-frac "case_e row12 SPU line preserved" (count-line surf-e 12 +spu-word-3+ +pitch4+) 32))

    ;; ---- Case (f): SPU writes one line of a read surface BEFORE the notice ----
    (recast-run 15)
    (spu-line surf-f 10 +spu-word-3+ +pitch4+)
    (recast-run 16)
    (let ((f-rest 0))
      (declare (type (unsigned-byte 32) f-rest))
      (dotimes (y +h+)
        (dotimes (x +w+)
          (unless (and (= y 10) (< x 32))
            (when (= (mem-read 32 (+ surf-f (* y +pitch4+) (* 4 x))) (texel4 x y))
              (setq f-rest (+ f-rest 1))))))
      (say-frac "case_f other lines hold RSX drawing" f-rest (- (* +w+ +h+) 32))
      (say-frac "case_f SPU line holds SPU bytes" (count-line surf-f 10 +spu-word-3+ +pitch4+) 32))

    ;; ---- Case (f2): SPU line whose *shared-line* is already drained (concurrent SPU write during readback) ----
    (recast-run 17)
    (spu-line surf-f2 10 +spu-word-2+ +pitch4+)
    ;; Drain *shared-line* (bit 1 of *shared-drawn* stays set), then simulate a newer SPU write during readback
    (let ((n (rsx-shared-take (+ surf-f2 (* 10 +pitch4+)) 128)))
      (declare (type (unsigned-byte 32) n))
      (when (> n 0)
        (dotimes (i 32) (mem-write 32 (+ surf-f2 (* 10 +pitch4+) (* 4 i)) +spu-word-3+))))
    (recast-run 18)
    (let ((f2-rest 0))
      (declare (type (unsigned-byte 32) f2-rest))
      (dotimes (y +h+)
        (dotimes (x +w+)
          (unless (and (= y 10) (< x 32))
            (when (= (mem-read 32 (+ surf-f2 (* y +pitch4+) (* 4 x))) (texel4 x y))
              (setq f2-rest (+ f2-rest 1))))))
      (say-frac "case_f2 other lines hold RSX drawing" f2-rest (- (* +w+ +h+) 32))
      (say-frac "case_f2 skipped SPU line keeps newer SPU bytes" (count-line surf-f2 10 +spu-word-3+ +pitch4+) 32))

    ;; ---- Case (g): last 128B line behind surf-g's end shared with SPU variable written each frame ----
    (recast-run 19)
    (mem-write 32 (+ surf-g +gvar-off+) +var-word-1+)
    (rsx-shared-moved nil (+ surf-g +gvar-off+) 4)
    (let ((owed0 *rsx-owed-given*))
      (declare (type (unsigned-byte 32) owed0))
      (recast-run 20)
      (let ((g1-ok 0))
        (declare (type (unsigned-byte 32) g1-ok))
        (dotimes (y +gh+)
          (dotimes (x +gw+)
            (when (< (+ (* y +gpitch+) (* 4 x)) 5888)
              (when (= (mem-read 32 (+ surf-g (* y +gpitch+) (* 4 x))) (texel4 x y))
                (setq g1-ok (+ g1-ok 1))))))
        (say-num "case_g frame1 given" (- *rsx-owed-given* owed0))
        (say-frac "case_g frame1 surface lines delivered" g1-ok 1472)
        (say-num "case_g frame1 shared var intact" (if (= (mem-read 32 (+ surf-g +gvar-off+)) +var-word-1+) 1 0))))
    (recast-run 21)
    (mem-write 32 (+ surf-g +gvar-off+) +var-word-2+)
    (rsx-shared-moved nil (+ surf-g +gvar-off+) 4)
    (let ((owed1 *rsx-owed-given*))
      (declare (type (unsigned-byte 32) owed1))
      (recast-run 22)
      (let ((g2-ok 0))
        (declare (type (unsigned-byte 32) g2-ok))
        (dotimes (y +gh+)
          (dotimes (x +gw+)
            (when (< (+ (* y +gpitch+) (* 4 x)) 5888)
              (when (= (mem-read 32 (+ surf-g (* y +gpitch+) (* 4 x))) #xFF010203)
                (setq g2-ok (+ g2-ok 1))))))
        (say-num "case_g frame2 given" (- *rsx-owed-given* owed1))
        (say-frac "case_g frame2 surface lines delivered" g2-ok 1472)
        (say-num "case_g frame2 shared var intact" (if (= (mem-read 32 (+ surf-g +gvar-off+)) +var-word-2+) 1 0))))

    ;; ---- Case (h): shrinking partial-coverage switch (64x32 4 bpp -> 32x16 8 bpp) declines recast & preserves tail ----
    (recast-run 23)
    (let ((recast0 *rsx-recast*))
      (declare (type (unsigned-byte 32) recast0))
      (recast-run 24)
      (say-num "case_h recast declined for partial coverage" (- *rsx-recast* recast0)))
    (rsx-shared-moved t surf-h 128)
    (recast-run 25)
    (let ((h-top 0) (h-tail 0))
      (declare (type (unsigned-byte 32) h-top h-tail))
      (loop for y from 4 below 16 do
        (dotimes (x +w+)
          (when (= (mem-read 32 (+ surf-h (* y +pitch4+) (* 4 x))) (texel4 x y))
            (setq h-top (+ h-top 1)))))
      (loop for y from 16 below +h+ do
        (dotimes (x +w+)
          (when (= (mem-read 32 (+ surf-h (* y +pitch4+) (* 4 x))) (texel4 x y))
            (setq h-tail (+ h-tail 1)))))
      (say-frac "case_h top half recasted to 8 bpp" h-top (* 12 +w+))
      (say-frac "case_h uncopied bottom tail preserved" h-tail (* 16 +w+)))

    ;; ---- Case (i): newer overlapping target at offset address declines recast and is not clobbered ----
    (recast-run 26)
    (let ((recast1 *rsx-recast*))
      (declare (type (unsigned-byte 32) recast1))
      (recast-run 27)
      (say-num "case_i recast declined for newer offset overlap" (- *rsx-recast* recast1)))
    (rsx-shared-moved t surf-i 128)
    (recast-run 28)
    (let ((i-top 0) (i-bot 0))
      (declare (type (unsigned-byte 32) i-top i-bot))
      (loop for y from 4 below 16 do
        (dotimes (x +w+)
          (when (= (mem-read 32 (+ surf-i (* y +pitch4+) (* 4 x))) (texel4 x y))
            (setq i-top (+ i-top 1)))))
      (loop for y from 16 below +h+ do
        (dotimes (x +w+)
          (when (= (mem-read 32 (+ surf-i (* y +pitch4+) (* 4 x))) +spu-word-2+)
            (setq i-bot (+ i-bot 1)))))
      (say-frac "case_i top half from older target A" i-top (* 12 +w+))
      (say-frac "case_i bottom half preserved from newer offset target B" i-bot (* 16 +w+)))

    ;; ---- Case (j): VRAM source copied to main RAM before source switches 4 bpp -> 8 bpp ----
    (recast-run 29)
    (let ((gives6 *rsx-gives*) (j-ok 0))
      (declare (type (unsigned-byte 32) gives6 j-ok))
      (recast-run 30)
      (dotimes (y +h+)
        (dotimes (x +w+)
          (when (= (mem-read 32 (+ surf-j-main (* y +pitch4+) (* 4 x))) (texel4 x y))
            (setq j-ok (+ j-ok 1)))))
      (say-num "case_j write-backs during source switch" (- *rsx-gives* gives6))
      (say-frac "case_j main-RAM copy intact after notice" j-ok (* +w+ +h+)))

    ;; ---- Case (k): two SPU takes before 4 bpp -> 8 bpp switch (earlier take consumed batch 1) ----
    (recast-run 31)
    (spu-rows surf-k 0 8 +spu-word+)
    ;; First take on the old 4 bpp target consumes batch 1's left-half *shared-line* entries (bit 1 stays set)
    (let ((kslot (present-color-target-at *present* surf-k)))
      (declare (type (unsigned-byte 32) kslot))
      (rsx-take-slot-lines *present* r kslot))
    (spu-rows surf-k 8 16 +spu-word-2+)
    (let ((gives7 *rsx-gives*))
      (declare (type (unsigned-byte 32) gives7))
      (recast-run 32)
      (say-num "case_k write-backs during switch" (- *rsx-gives* gives7)))
    (rsx-shared-moved t surf-k 128)
    (recast-run 33)
    (let ((k-b1 (count-rows-word surf-k 4 8 +spu-word+))
          (k-b2 (count-rows-word surf-k 8 16 +spu-word-2+))
          (k-old 0))
      (declare (type (unsigned-byte 32) k-b1 k-b2 k-old))
      (loop for y from 16 below +h+ do
        (dotimes (x +w+)
          (when (= (mem-read 32 (+ surf-k (* y +pitch8+) (* 4 x))) (texel4 x y))
            (setq k-old (+ k-old 1)))))
      (say-frac "case_k batch1 SPU rows preserved" k-b1 (* 4 128))
      (say-frac "case_k batch2 SPU rows preserved" k-b2 (* 8 128))
      (say-frac "case_k bottom-left recasted from 4 bpp" k-old (* 16 +w+)))

    ;; ---- Case (l): cross-bpp 64x32 B8 <-> 16x32 A8R8G8B8 texture recast across 2 frames + external reader ----
    (let ((texr0 (present-replay-tex-recasts)))
      (declare (type (unsigned-byte 32) texr0))
      (recast-run 34)
      (let ((l1-ok 0) (l1-vram-bg 0))
        (declare (type (unsigned-byte 32) l1-ok l1-vram-bg))
        (dotimes (y +h+)
          (dotimes (x +w+)
            (when (= (mem-read 32 (+ surf-l-out (* y +pitch4+) (* 4 x))) #xFF404040)
              (setq l1-ok (+ l1-ok 1)))))
        (dotimes (i 512)
          (when (= (mem-read 32 (+ surf-l1 (* 4 i))) +bg-word+)
            (setq l1-vram-bg (+ l1-vram-bg 1))))
        (say-frac "case_l frame1 sampled B8 from 4 bpp RT" l1-ok (* +w+ +h+))
        (say-frac "case_l frame1 guest VRAM untouched (GPU-only)" l1-vram-bg 512))
      (recast-run 35)
      (let ((l2-ok 0))
        (declare (type (unsigned-byte 32) l2-ok))
        (dotimes (y +h+)
          (dotimes (x +w+)
            (when (= (mem-read 32 (+ surf-l-out (* y +pitch4+) (* 4 x))) #xFFC0C0C0)
              (setq l2-ok (+ l2-ok 1)))))
        (say-frac "case_l frame2 fresh B8 (not stale frame1)" l2-ok (* +w+ +h+))
        (say-num "case_l cross-bpp texture recasts on GPU" (- (present-replay-tex-recasts) texr0)))
      ;; External reader (SPU read + notice) on +surf-l1+ must receive exact bytes in guest VRAM
      (rsx-shared-moved t surf-l1 128)
      (recast-run 36)
      (let ((l-ext 0))
        (declare (type (unsigned-byte 32) l-ext))
        (dotimes (i 512)
          (when (= (mem-read 32 (+ surf-l1 (* 4 i))) #xC0C0C0C0)
            (setq l-ext (+ l-ext 1))))
        (say-frac "case_l external reader after notice" l-ext 512)))

    (say-num "recasts on GPU" *rsx-recast*)
    (say-num "tex recasts on GPU" (present-replay-tex-recasts))
    (present-close))
  nil)
