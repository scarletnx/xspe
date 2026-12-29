;;;; dx12_replay_api.lisp - shared core/gfx/replay.lisp + pairtab.lisp delegation, dx12hook/dx12frame helpers & progs-async-* coexistence on DX12.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

;; 24-bit big-endian texture format so present-dx12-repack-be exercises its (= bytes 3) branch.
(deftexfmt dx12-test-rgb24 (:code #x1F901 :usage (:texture))
  (24 (r 8 unorm) (g 8 unorm) (b 8 unorm)))

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defun unit-gfx (code srgb &optional swizzle)
  "a state whose texture unit 0 has CODE, gamma mask SRGB and, given one, SWIZZLE for its outputs R G B A"
  (let ((g (make-gfx)))
    (setf (gfx-ref g texture 0 enable) 1 (gfx-ref g texture 0 address) #x1000 (gfx-ref g texture 0 format) code
          (gfx-ref g texture 0 width) 64 (gfx-ref g texture 0 height) 64 (gfx-ref g texture 0 srgb) srgb)
    (when swizzle
      (setf (gfx-ref g texture 0 swizzle-r) (first swizzle) (gfx-ref g texture 0 swizzle-g) (second swizzle)
            (gfx-ref g texture 0 swizzle-b) (third swizzle) (gfx-ref g texture 0 swizzle-a) (fourth swizzle)))
    g))

(defun upload-u8 (off)
  (aref *present-dx12-upload* off))

(defun upload-u32 (off)
  (logior (aref *present-dx12-upload* off)
          (ash (aref *present-dx12-upload* (+ off 1)) 8)
          (ash (aref *present-dx12-upload* (+ off 2)) 16)
          (ash (aref *present-dx12-upload* (+ off 3)) 24)))

(defun dx12-replay-api-test-hook-helpers ()
  (let ((p *present*) (dx *dx12gfx*))
    (present-dx12-trace-reset t)
    ;; put-guest: swap <= 1, swap = 2, swap = 4 with trailing (< swap) bytes
    (let ((src #x20000) (bytes '(#x11 #x22 #x33 #x44 #x55 #x66)))
      (loop for b in bytes for i from 0 do (mem-write 8 (+ src i) b :be))
      (present-dx12-put-guest 0 src 6 1)
      (check "put-guest swap=1"
             (loop for i below 6 collect (upload-u8 i))
             '(#x11 #x22 #x33 #x44 #x55 #x66))
      (present-dx12-put-guest 16 src 6 2)
      (check "put-guest swap=2"
             (loop for i below 6 collect (upload-u8 (+ 16 i)))
             '(#x22 #x11 #x44 #x33 #x66 #x55))
      (present-dx12-put-guest 32 src 6 4)
      (check "put-guest swap=4 with 2 trailing bytes"
             (loop for i below 6 collect (upload-u8 (+ 32 i)))
             '(#x44 #x33 #x22 #x11 #x55 #x66)))
    ;; put-guest-strided: normal + count=0 + source overflow + dest u32 span overflow
    (let ((src #x20100))
      (mem-write 8 src #xAA :be) (mem-write 8 (+ src 1) #xBB :be)
      (mem-write 8 (+ src 8) #xCC :be) (mem-write 8 (+ src 9) #xDD :be)
      (present-dx12-put-guest-strided 64 src 2 8 2 4 2)
      (check "put-guest-strided normal"
             (list (upload-u8 64) (upload-u8 65) (upload-u8 68) (upload-u8 69))
             '(#xBB #xAA #xDD #xCC))
      (host-dx12p-put8 80 #x7E)
      (present-dx12-put-guest-strided 80 src 0 8 2 4 2)
      (check "put-guest-strided count=0 no-op" (upload-u8 80) #x7E)
      (present-dx12-put-guest-strided 80 #xFFFFFFF8 2 8 4 4 1)
      (check "put-guest-strided src overflow no-op" (upload-u8 80) #x7E)
      (present-dx12-put-guest-strided 80 src #x10000 4 4 #x10001 1)
      (check "put-guest-strided dst span u32 overflow no-op" (upload-u8 80) #x7E))
    ;; put-constants: normal + zero-fill past 1872 words
    (let ((words (make-array 1872 :element-type '(unsigned-byte 32) :initial-element 0)))
      (setf (aref words 0) #x12345678
            (aref words 1) #x9ABCDEF0
            (aref words 1871) #xDEADBEEF)
      (host-dx12p-put32 (+ 256 (* 1872 4)) #x55555555)
      (present-dx12-put-constants 128 words 8)
      (check "put-constants first 2 words"
             (list (upload-u32 128) (upload-u32 132))
             '(#x12345678 #x9ABCDEF0))
      (present-dx12-put-constants 256 words (* 1873 4))
      (check "put-constants last word and zero-fill past 1872"
             (list (upload-u32 (+ 256 (* 1871 4))) (upload-u32 (+ 256 (* 1872 4))))
             '(#xDEADBEEF 0)))
    ;; put-indices: 16-bit BE, 32-bit BE, restart, overflow
    (let ((src16 #x20200) (src32 #x20220))
      (mem-write 16 src16 3 :be)
      (mem-write 16 (+ src16 2) #xFFFF :be)
      (mem-write 16 (+ src16 4) 7 :be)
      (check "put-indices 16-bit smallest and largest"
             (present-dx12-put-indices 8000 src16 3 0 1 #xFFFF) #x300000007)
      (check "put-indices 16-bit words"
             (list (upload-u32 8000) (upload-u32 8004) (upload-u32 8008))
             '(3 #xFFFFFFFF 7))
      (mem-write 32 src32 #x10 :be)
      (mem-write 32 (+ src32 4) #x20 :be)
      (mem-write 32 (+ src32 8) #x12345678 :be)
      (check "put-indices 32-bit smallest and largest"
             (present-dx12-put-indices 8064 src32 3 1 1 #x12345678) #x1000000020)
      (check "put-indices 32-bit words"
             (list (upload-u32 8064) (upload-u32 8068) (upload-u32 8072))
             '(#x10 #x20 #xFFFFFFFF))
      (check "put-indices count overflow"
             (present-dx12-put-indices 8064 src32 #x40000000 1 0 0) #xFFFFFFFFFFFFFFFF)
      (check "put-indices src overflow"
             (present-dx12-put-indices 8064 #xFFFFFFFC 2 1 0 0) #xFFFFFFFFFFFFFFFF))
    ;; put-quad-indices: expansion + overflow
    (check "put-quad-indices ok" (present-dx12-put-quad-indices 8128 2 10) 0)
    (check "put-quad-indices words"
           (loop for i below 12 collect (upload-u32 (+ 8128 (* i 4))))
           '(10 11 12 10 12 13 14 15 16 14 16 17))
    (check "put-quad-indices overflow" (present-dx12-put-quad-indices 8128 #x10000000 0) -1)
    ;; convert-be: equal-size copy, widened zero-pad, and 24-bit repack (bytes = 3)
    (let ((src #x20300) (src24 #x20320))
      (mem-write 8 src #x51 :be) (mem-write 8 (+ src 1) #x52 :be)
      (mem-write 8 (+ src 2) #x53 :be) (mem-write 8 (+ src 3) #x54 :be)
      (host-dx12p-put32 8352 #xFFFFFFFF)
      (host-dx12p-put32 8356 #xFFFFFFFF)
      (present-dx12-convert-be 0 0 src 8320 2 2 2)
      (check "convert-be gbytes=hbytes copy"
             (loop for i below 4 collect (upload-u8 (+ 8320 i)))
             '(#x51 #x52 #x53 #x54))
      (present-dx12-convert-be 0 0 src 8352 2 2 4)
      (check "convert-be gbytes<hbytes zero-pad"
             (loop for i below 8 collect (upload-u8 (+ 8352 i)))
             '(#x51 #x52 0 0 #x53 #x54 0 0))
      (mem-write 8 src24 #xA1 :be)
      (mem-write 8 (+ src24 1) #xB2 :be)
      (mem-write 8 (+ src24 2) #xC3 :be)
      (host-dx12p-put32 8384 #xFFFFFFFF)
      (let ((fmt24 (dx12-format-of #x1F901 :texture))
            (xfm24 (dx12-format-transform #x1F901 :texture)))
        (check "24-bit format transform is repack" xfm24 1)
        (present-dx12-repack-be :texture #x1F901 src24 8384 4)
        (let ((got (loop for i below 4 collect (upload-u8 (+ 8384 i)))))
          (flet ((chan-byte (swz)
                   (cond ((= fmt24 (dx12-value "DXGI_FORMAT_R8G8B8A8_UNORM"))
                          (cond ((= swz (gfx-code component-swizzle r)) (nth 0 got))
                                ((= swz (gfx-code component-swizzle g)) (nth 1 got))
                                ((= swz (gfx-code component-swizzle b)) (nth 2 got))
                                ((= swz (gfx-code component-swizzle a)) (nth 3 got))
                                (t -1)))
                         ((= fmt24 (dx12-value "DXGI_FORMAT_B8G8R8X8_UNORM"))
                          (cond ((= swz (gfx-code component-swizzle b)) (nth 0 got))
                                ((= swz (gfx-code component-swizzle g)) (nth 1 got))
                                ((= swz (gfx-code component-swizzle r)) (nth 2 got))
                                ((= swz (gfx-code component-swizzle a)) (nth 3 got))
                                (t -1)))
                         (t (error "unexpected DXGI format for 24-bit rgb: ~D" fmt24)))))
            (check "24-bit repack bytes"
                   (list (chan-byte (dx12-texture-channel #x1F901 0))
                         (chan-byte (dx12-texture-channel #x1F901 1))
                         (chan-byte (dx12-texture-channel #x1F901 2)))
                   '(#xA1 #xB2 #xC3))))))
    ;; texture flags translation: 2D, 2D/sRGB, 3D, cube, 2D-array/sRGB
    (present-dx12-trace-reset t)
    (let ((fmt (dx12-value "DXGI_FORMAT_R8G8B8A8_UNORM")))
      (present-dx12-texture 16 16 1 1 1 fmt 0)
      (check "texture flags 2D -> 0" (nth 8 (first *present-dx12-trace*)) 0)
      (present-dx12-texture 16 16 1 1 1 fmt 4)
      (check "texture flags 2D/sRGB -> 0" (nth 8 (first *present-dx12-trace*)) 0)
      (present-dx12-texture 16 16 8 1 1 fmt 2)
      (check "texture flags 3D -> 2" (nth 8 (first *present-dx12-trace*)) 2)
      (present-dx12-texture 16 16 8 1 1 fmt 6)
      (check "texture flags 3D/sRGB -> 2" (nth 8 (first *present-dx12-trace*)) 2)
      (present-dx12-texture 16 16 1 6 1 fmt 1)
      (check "texture flags cube -> 4" (nth 8 (first *present-dx12-trace*)) 4)
      (present-dx12-texture 16 16 1 6 1 fmt 5)
      (check "texture flags cube/sRGB -> 4" (nth 8 (first *present-dx12-trace*)) 4)
      (present-dx12-texture 32 16 1 6 1 fmt 4)
      (check "texture flags 2D-array/sRGB -> 0" (nth 8 (first *present-dx12-trace*)) 0))
    ;; image-copy: routes through host-dx12p-copy-image-mip for level >= 0 and checks bounds
    (present-dx12-trace-reset t)
    (check "image-copy mip level 2 layer 5" (present-dx12-image-copy 3 4 2 5 16 16) 1)
    (check "image-copy trace uses copy-image-mip"
           (first *present-dx12-trace*) '("copy-image-mip" 4 #x0502 3 16 16))
    (check "image-copy level 0 layer 0" (present-dx12-image-copy 3 4 0 0 32 32) 1)
    (check "image-copy rejects src=0/dst=0/oob"
           (list (present-dx12-image-copy 0 4 0 0 16 16)
                 (present-dx12-image-copy 3 0 0 0 16 16)
                 (present-dx12-image-copy 3 4 256 0 16 16)
                 (present-dx12-image-copy 3 4 0 256 16 16))
           '(0 0 0 0))
    ;; image-gen bumps across target and texture allocate/free paths
    (present-dx12-trace-reset t)
    (let* ((t1 (present-target 32 32 (dx12-value "DXGI_FORMAT_R8G8B8A8_UNORM")))
           (g1 (present-dx12-image-gen t1))
           (t2 (present-target-shared 32 32 (dx12-value "DXGI_FORMAT_R8G8B8A8_UNORM")))
           (g2 (present-dx12-image-gen t2))
           (t3 (present-target-import-handle #x77 32 32 (dx12-value "DXGI_FORMAT_R8G8B8A8_UNORM")))
           (g3 (present-dx12-image-gen t3)))
      (check "target allocs bump image-gen" (list (> g1 0) (> g2 0) (> g3 0)) '(t t t))
      (present-target-free t1)
      (check "present-target-free bumps image-gen" (present-dx12-image-gen t1) (+ g1 1))
      (let* ((tex (present-dx12-texture 16 16 1 1 1 (dx12-value "DXGI_FORMAT_R8G8B8A8_UNORM") 0))
             (gt (present-dx12-image-gen tex)))
        (check "present-dx12-texture bumps image-gen" (> gt 0) t)
        (present-dx12-image-free tex)
        (check "present-dx12-image-free bumps image-gen" (present-dx12-image-gen tex) (+ gt 1))))
    ;; view-make: swizzle mapping + color/depth/stencil aspect
    (present-dx12-trace-reset t)
    (let* ((swz (logior (gfx-code component-swizzle b)
                        (ash (gfx-code component-swizzle g) 8)
                        (ash (gfx-code component-swizzle r) 16)
                        (ash (gfx-code component-swizzle one) 24)))
           (want-map (dx12-shader-component-mapping (gfx-code component-swizzle b)
                                                    (gfx-code component-swizzle g)
                                                    (gfx-code component-swizzle r)
                                                    (gfx-code component-swizzle one)))
           (d24s8 (dx12-value "DXGI_FORMAT_D24_UNORM_S8_UINT"))
           (s-fmt (present-stencil-srv-format d24s8)))
      (present-dx12-view-make 5 (dx12-value "DXGI_FORMAT_R8G8B8A8_UNORM") 0 swz 0 1 1)
      (let ((tr (first *present-dx12-trace*)))
        (check "view-make color format & mapping"
               (list (first tr) (third tr) (fourth tr) (sixth tr))
               (list "srv-make" 5 (dx12-value "DXGI_FORMAT_R8G8B8A8_UNORM") want-map)))
      (present-dx12-view-make 5 d24s8 0 swz 2 1 1)
      (let ((tr (first *present-dx12-trace*)))
        (check "view-make stencil aspect uses stencil SRV format" (fourth tr) s-fmt)))
    ;; rh-srgb-format & rh-clip-y
    (check "rh-srgb-format returns 0" (rh-srgb-format (dx12-value "DXGI_FORMAT_R8G8B8A8_UNORM")) 0)
    (check "present-replay-srgb-by-view returns 0" (present-replay-srgb-by-view (unit-gfx #x1F901 7) 0) 0)
    (check "rh-clip-y negates" (list (rh-clip-y 1.5) (rh-clip-y -2.0)) '(-1.5 2.0))
    ;; present-reset-upload & present-upload-block
    (let ((slice (present-upload-slice))
          (prev-up (pr-uploads p)))
      (setf (pr-slot p) 1)
      (present-reset-upload p)
      (check "present-reset-upload slice bounds"
             (list (pr-upload p) (pr-upload-size p) (pr-uploads p))
             (list slice (* 2 slice) (+ prev-up 1)))
      (let ((a (present-upload-block p 100))
            (b (present-upload-block p 16))
            (c (present-upload-block p (+ slice 1))))
        (check "present-upload-block 256-byte align & overflow"
               (list a b c)
               (list slice (+ slice 256) #xFFFFFFFF))))
    ;; pair-view-of & pair-sampler-key evict victim BEFORE making new handle + DX12 view cap
    (check "pair-view-limit + present-srvs <= DX12P_MAX_SRV_VIEWS"
           (<= (+ (pair-view-limit) (+present-srvs+)) 2048) t)
    (let ((pc (make-pair-cache)) (g (make-gfx)) (lim (pair-view-limit)))
      (pair-cache-open pc)
      (present-dx12-trace-reset t)
      (dotimes (i lim)
        (pair-view-of pc p (+ 1 (mod i 64)) (+ 30 (floor i 64)) 0 #x06050403 0 1 1))
      (check "pair-view-of filled to limit" (pc-view-count pc) lim)
      (present-dx12-trace-reset t)
      (pair-view-of pc p 200 28 0 #x06050403 0 1 1)
      (check "pair-view-of frees victim BEFORE srv-make"
             (list (first (second *present-dx12-trace*)) (first (first *present-dx12-trace*)))
             '("srv-free" "srv-make"))
      (dotimes (i (pair-samplers))
        (pair-sampler-key pc p g 0 (+ #x1000 i)))
      (check "pair-sampler-key filled to cap" (pc-smp-count pc) (pair-samplers))
      (present-dx12-trace-reset t)
      (pair-sampler-key pc p g 0 #x9999)
      (check "pair-sampler-key frees victim BEFORE sampler-make"
             (list (first (second *present-dx12-trace*)) (first (first *present-dx12-trace*)))
             '("sampler-free" "sampler-make"))
      (pair-cache-close pc p))
    ;; present-dx12gfx-close-root-sig calls present-wait BEFORE freeing views/samplers/images
    (present-dx12gfx-reset dx)
    (let ((g (make-gfx)))
      (pair-view-of (dgx-pc dx) p 7 28 0 #x06050403 0 1 1)
      (pair-sampler-key (dgx-pc dx) p g 0 #x1234)
      (present-dx12gfx-rt-snapshot-slot 7 16 16 1 1 28 dx)
      (present-dx12-trace-reset t)
      (present-dx12gfx-close-root-sig p dx)
      (let* ((events (mapcar #'first (reverse (butlast *present-dx12-trace*))))
             (w-pos (position "wait" events :test #'string=))
             (f-pos (position-if (lambda (n) (member n '("srv-free" "sampler-free" "image-free") :test #'string=))
                                 events)))
        (check "close-root-sig waits before freeing resources"
               (and w-pos f-pos (< w-pos f-pos)) t)))))

(defun dx12-replay-api-main ()
  (let ((dx *dx12gfx*) (p *present*))
    (progs-reset)
    (progs-async-reset)
    (present-dx12gfx-reset dx)
    (check "pc delegates to dgx-pc" (eq (present-replay-pc) (dgx-pc dx)) t)
    (check "stage-cache 0 delegates to dgx-vs-cache"
           (eq (present-replay-stage-cache 0) (dgx-vs-cache dx)) t)
    (check "stage-cache 1 delegates to dgx-fs-cache"
           (eq (present-replay-stage-cache 1) (dgx-fs-cache dx)) t)
    (setf (aref (sc-inputs (dgx-vs-cache dx)) 0) #x5A
          (aref (sc-samplers (dgx-vs-cache dx)) 0) #x0F
          (aref (sc-samplers (dgx-fs-cache dx)) 0) #xF0
          (aref (sc-aux (dgx-fs-cache dx)) 0) 7)
    (check "stage-inputs 0 0" (present-replay-stage-inputs 0 0) #x5A)
    (check "stage-samplers 0 0" (present-replay-stage-samplers 0 0) #x0F)
    (check "stage-samplers 1 0" (present-replay-stage-samplers 1 0) #xF0)
    (check "stage-aux 1 0" (present-replay-stage-aux 1 0) 7)
    (setf (dgx-made dx) 3 (dgx-failed dx) 1 (dgx-untranslated dx) 2
          (texrefusal-count (dgx-refusal dx)) 4 (dgx-tex-decoded dx) 5)
    (check "counters read from dx12gfx"
           (list (present-replay-made)
                 (present-replay-failed)
                 (present-replay-untranslated)
                 (present-replay-no-format)
                 (present-replay-tex-decoded))
           '(3 1 2 4 5))
    (present-replay-add-untranslated 6)
    (present-replay-inc-failed)
    (check "add-untranslated and inc-failed mutate dx12gfx"
           (list (dgx-untranslated dx) (dgx-failed dx))
           '(8 2))
    (present-replay-set-vp-cache 11 #x100)
    (present-replay-set-fp-cache 22 #x200)
    (check "vp/fp cache accessors"
           (list (present-replay-vp-up) (present-replay-vp-off)
                 (present-replay-fp-up) (present-replay-fp-off))
           '(11 #x100 22 #x200))
    (present-replay-set-vb-count 4)
    (check "set-vb-count updates pc-vb-count" (pc-vb-count (dgx-pc dx)) 4)
    (setf (aref (pc-tex-image (dgx-pc dx)) 0) 99)
    (check "tex-image delegates to pc-tex-image" (present-replay-tex-image 0) 99)
    (check "srgb-by-view delegates"
           (list (present-replay-srgb-by-view (unit-gfx 0 7) 0) (present-replay-srgb-by-view (unit-gfx 0 0) 0))
           '(0 0))
    (check "shade-debug defaults to 0" (present-replay-shade-debug) 0)
    (check "topology matches triangle-list"
           (present-replay-topology (gfx-code topology triangle-list))
           (gfx-rewrite-topology (gfx-code topology triangle-list)))
    (check "vertex-format-ok-p returns bool"
           (not (not (present-replay-vertex-format-ok-p 0)))
           (/= (dx12-format-of 0 :vertex) 0))
    (check "target-at-for defaults to 0" (present-replay-target-at-for p #x1000 0 64 64) 0)
    (check "depth-target-at-p defaults to nil" (present-replay-depth-target-at-p p (unit-gfx 0 0) 0 0) nil)
    (check "target-current-p: 1 while the machine notes no target" (present-replay-target-current-p #x1000) 1)
    (check "overwritten delegates" (present-replay-overwritten) (dgx-overwritten dx))
    (check "record-readback defaults to 0" (present-replay-record-readback p 0 4 0) 0)
    ;; progs-async-* coexistence with present-dx12gfx-reset
    (let ((*progs-async-enabled* 1))
      (let ((slot (progs-async-enqueue #x1111 #x2222 0)))
        (check "progs-async enqueues slot" (< slot (+progs-async-cap+)) t)
        (check "progs-async pending count" (progs-async-pending-count) 1)
        (check "progs-async poll queued" (progs-async-poll #x1111 #x2222 0) (+progs-async-state-queued+))
        (let ((taken (progs-async-take-next)))
          (check "progs-async take-next matches slot" taken slot)
          (progs-async-complete taken #xABCD)
          (check "progs-async ready handle" (progs-async-handle taken) #xABCD)
          (check "progs-async poll ready" (progs-async-poll #x1111 #x2222 0) (+progs-async-state-ready+)))))
    (dx12-replay-api-test-hook-helpers)
    (present-dx12gfx-reset dx)
    (check "reset clears replay counters"
           (list (present-replay-made) (present-replay-failed) (present-replay-untranslated)
                 (present-replay-vp-up) (present-replay-fp-up) (pc-vb-count (dgx-pc dx)))
           '(0 0 0 0 0 0))
    (progs-async-reset))
  nil)

(dx12-replay-api-main)
