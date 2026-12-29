;;;; gxtev_rsx.lisp - verify core:gx-tev-*-graph, 16-unit RSX textures, and VRAM surface copy on RSX host presenter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(defvar *g* (isa.gx:make-flipper))
(defparameter *ok* 0)
(defvar *test-verts* (make-array 48 :element-type 'single-float :initial-element 0.0))

(defun present-grv-fp-hash () (present-gx-grv-fp-hash))
(defun present-grv-fp-graph () (core:gx-tev-fp-graph *gxgrv-gfx* 1 1))
(defun present-grv-fp-constants (banks)
  (declare (type (simple-array u32 (4096)) banks))
  (present-gx-grv-fp-constants banks 1))
(defun present-grv-fp-input (input back)
  (declare (type u32 input back))
  (present-gx-grv-fp-input input back))
(defun present-grv-fp-writes-depth () (present-gx-grv-fp-writes-depth))
(defun present-grv-fp-refusal () (present-gx-grv-fp-refusal))

(defun present-sw-program-begin (gfx)
  (declare (type gfx gfx) (ignore gfx))
  (setq *sw-varying-mask* 1 *sw-fs-kills* 1 *sw-fs-writes-depth* 0 *sw-vp-pass-clip* 0)
  (setf (aref *sw-varying-interp* 0) (gfx-code shade-interp smooth))
  (present-sw-programs-ready)
  1)

(defun present-sw-vertex (gfx w v)
  (declare (type gfx gfx) (type u32 w v) (ignore gfx))
  (let ((at (* 8 (min v 5))))
    (dotimes (c 4)
      (setf (sw-vs-out w 0 c) (aref *test-verts* (+ at c))
            (sw-vs-out w 1 c) (aref *test-verts* (+ at 4 c)))))
  nil)

(defun set-test-vtx (idx x y r g b a)
  (let ((at (* 8 idx)))
    (setf (aref *test-verts* at)       (- (/ (* 2.0 (float x 1.0)) 16.0) 1.0)
          (aref *test-verts* (+ at 1)) (- (/ (* 2.0 (float y 1.0)) 16.0) 1.0)
          (aref *test-verts* (+ at 2)) 0.5
          (aref *test-verts* (+ at 3)) 1.0
          (aref *test-verts* (+ at 4)) r
          (aref *test-verts* (+ at 5)) g
          (aref *test-verts* (+ at 6)) b
          (aref *test-verts* (+ at 7)) a)))

(defun setup-rsx-draw-gfx (cg addr count)
  (setf (gfx-ref cg pass x) 0 (gfx-ref cg pass y) 0
        (gfx-ref cg pass width) 16 (gfx-ref cg pass height) 16
        (gfx-ref cg color-target count) 1
        (gfx-ref cg attachment 0 address) addr
        (gfx-ref cg color-target 0 format) #x18100
        (gfx-ref cg depth-target format) 0
        (gfx-ref cg viewport count) 1
        (gfx-ref cg viewport 0 x) 0.0 (gfx-ref cg viewport 0 y) 0.0
        (gfx-ref cg viewport 0 width) 16.0 (gfx-ref cg viewport 0 height) 16.0
        (gfx-ref cg viewport 0 min-depth) 0.0 (gfx-ref cg viewport 0 max-depth) 1.0
        (gfx-ref cg scissor count) 1
        (gfx-ref cg scissor 0 x) 0 (gfx-ref cg scissor 0 y) 0
        (gfx-ref cg scissor 0 width) 16 (gfx-ref cg scissor 0 height) 16
        (gfx-ref cg raster cull-mode) (gfx-code cull-mode none)
        (gfx-ref cg raster depth-negative-one) 0
        (gfx-ref cg depth test) 0 (gfx-ref cg depth write) 0
        (gfx-ref cg stencil test) 0 (gfx-ref cg alpha-test enable) 0 (gfx-ref cg logic-op enable) 0
        (gfx-ref cg blend count) 1
        (gfx-ref cg blend 0 enable) 0 (gfx-ref cg blend 0 write-enable) 1 (gfx-ref cg blend 0 write-mask) 15
        (gfx-ref cg primitive topology) (gfx-code topology triangle-list)
        (gfx-ref cg draw kind) (gfx-code draw-kind direct)
        (gfx-ref cg draw first) 0 (gfx-ref cg draw count) count (gfx-ref cg draw instances) 1)
  (dotimes (u 20) (setf (gfx-ref cg texture u enable) 0)))

(defun read-sw-px (slot x y)
  (let* ((base (aref *sw-sf-base* slot))
         (w (aref *sw-sf-width* slot))
         (at (+ base (* 4 (+ (* y w) x)))))
    (values (sw-unorm-int (aref *sw-color* at) 8)
            (sw-unorm-int (aref *sw-color* (+ at 1)) 8)
            (sw-unorm-int (aref *sw-color* (+ at 2)) 8)
            (sw-unorm-int (aref *sw-color* (+ at 3)) 8))))

(defun check (cond msg)
  (unless cond (error "present_gxtev_rsx FAIL: ~A" msg))
  (setq *ok* (+ *ok* 1)))

(defun bp-set (reg val)
  (isa.gx:gx-fifo-push *g* 1 #x61)
  (isa.gx:gx-fifo-push *g* 4 (logior (ash reg 24) (logand val #xFFFFFF))))

(defun run-compiled-fp (ns r0 g0 b0 a0)
  "Run the just-compiled RSX FP (NS slots in ISEL:*GRX-CODE*) on input attr 0 = (R0 G0 B0 A0) -> (values killed r g b a)."
  (let ((words (make-array 16384 :element-type 'u32 :initial-element 0))
        (sh (make-shade))
        (nw (* 4 ns)))
    (dotimes (i nw)
      (setf (aref words i) (isel::grvrsx-fp-memory-word i)))
    ;; Patch bank-1 constant references from *gxgrv-words* (unpacked float mode)
    (let ((banks (make-array 4096 :element-type 'u32 :initial-element 0)))
      (present-grv-fp-constants banks)
      (dotimes (k isel::*grx-npatches*)
        (let* ((at (aref isel::*grx-patch-at* k))
               (from (aref isel::*grx-patch-from* k))
               (w (aref banks (+ 2048 from)))
               (swapped (logior (ash (ldb (byte 16 0) w) 16) (ldb (byte 16 16) w))))
          (setf (aref words at) swapped))))
    ;; RSX FP attr 0 = input 0 (before rsxr-remap-fp-inputs)
    (setf (aref (sh-in sh) 0) (f32-bits (/ (float r0 1.0) 255.0))
          (aref (sh-in sh) 1) (f32-bits (/ (float g0 1.0) 255.0))
          (aref (sh-in sh) 2) (f32-bits (/ (float b0 1.0) 255.0))
          (aref (sh-in sh) 3) (f32-bits (/ (float a0 1.0) 255.0)))
    (isa.rsx:fp-run-words sh words nw 4096)
    (values (sh-killed sh)
            (sw-unorm-int (bits-f32 (aref (sh-temp sh) 0)) 8)
            (sw-unorm-int (bits-f32 (aref (sh-temp sh) 1)) 8)
            (sw-unorm-int (bits-f32 (aref (sh-temp sh) 2)) 8)
            (sw-unorm-int (bits-f32 (aref (sh-temp sh) 3)) 8))))

(defun run-test ()
  (let ((gfx (isa.gx:fl-gfx *g*)))
    (isa.gx:gx-reset *g*)
    (bp-set #x00 0)
    (bp-set #x28 0)
    (bp-set #xF3 (logior (ash 7 16) (ash 7 19)))
    (bp-set #xF6 (logior 0 (ash 1 2)))
    (bp-set #xF7 (logior 2 (ash 3 2)))
    ;; Stage 0: D = RASC (10), C=B=A=ZERO (15), clamp=1 (TEV_COLOR bits: d:0..3 c:4..7 b:8..11 a:12..15)
    (bp-set #xC0 (logior 10 (ash 15 4) (ash 15 8) (ash 15 12) (ash 1 19)))
    (bp-set #xC1 (logior (ash 5 4) (ash 7 7) (ash 7 10) (ash 7 13) (ash 1 19)))
    (isa.gx:gx-derive *g* gfx)
    (present-gx-grv-set gfx)
    (dotimes (k (core:gx-draw-count (isa.gx:fl-gfx *g*))) (present-gx-grv-set-word k (isa.gx:gx-draw-word *g* k)))
    (check (/= (present-gx-grv-fp-hash) 0) "gx-grv fp hash non-zero")
    (check (= (present-gx-grv-fp-graph) 1) "gx-grv fp graph builds")
    (let ((nvp (present-rsxr-gx-tev-vp)))
      (check (> nvp 0) "rsxraster compiles gx-tev-vs-graph to RSX VP instructions"))
    ;; Compile and execute float-domain GX TEV passthrough on RSX FP
    (let ((nfp (present-rsxr-gx-tev-fp gfx)))
      (check (> nfp 0) "rsxraster compiles gx-tev-fp-graph (float-domain) to RSX FP slots")
      (multiple-value-bind (killed r g b a) (run-compiled-fp nfp 200 120 40 250)
        (check (and (= killed 0) (= r 200) (= g 120) (= b 40) (= a 250))
               (format nil "float TEV passthrough matches exact RGBA (~D,~D,~D,~D k=~D)" r g b a killed))))
    ;; Combine + bias + scale + alpha test parity against isa.gx:tev-combine
    ;; D = C0 (2), A = ZERO (15), B = RASC (10), C = HALF (13 -> 128), bias = -0.5 (2), scale = 2x (1), clamp = 1
    ;; Alpha test: A >= 100 AND A <= 200
    (bp-set #xE2 (logior 160 (ash 180 12)))     ; C0: R=160, A=180
    (bp-set #xE3 (logior 110 (ash 140 12)))     ; C0: B=110, G=140
    (bp-set #xF3 (logior 100 (ash 200 8) (ash 6 16) (ash 3 19) (ash 0 22)))
    (bp-set #xC0 (logior 2 (ash 13 4) (ash 10 8) (ash 15 12) (ash 2 16) (ash 1 19) (ash 1 20)))
    (bp-set #xC1 (logior (ash 5 4) (ash 7 7) (ash 7 10) (ash 7 13) (ash 1 19)))
    (isa.gx:gx-derive *g* gfx)
    (present-gx-grv-set gfx)
    (dotimes (k (core:gx-draw-count (isa.gx:fl-gfx *g*))) (present-gx-grv-set-word k (isa.gx:gx-draw-word *g* k)))
    (let ((nfp-c (present-rsxr-gx-tev-fp gfx)))
      (check (> nfp-c 0) "rsxraster compiles TEV combine + alpha test to RSX FP slots")
      (let* ((env (isa.gx:gx-reg *g* TEV_COLOR 0))
             (er (min 255 (max 0 (isa.gx::tev-combine 0 100 128 160 env))))
             (eg (min 255 (max 0 (isa.gx::tev-combine 0 60 128 140 env))))
             (eb (min 255 (max 0 (isa.gx::tev-combine 0 10 128 110 env)))))
        (multiple-value-bind (killed r g b a) (run-compiled-fp nfp-c 100 60 10 150)
          (check (and (= killed 0) (= r er) (= g eg) (= b eb) (= a 150))
                 (format nil "float TEV combine matches isa.gx:tev-combine got (~D,~D,~D,~D) want (~D,~D,~D,150)"
                         r g b a er eg eb))))
      (multiple-value-bind (killed r g b a) (run-compiled-fp nfp-c 100 60 10 50)
        (declare (ignore r g b a))
        (check (= killed 1) "float TEV alpha test kills fragment outside [100, 200]")))
    ;; Verify present-gx-grv-set forwards indirect texture fields and updates fp-hash/graph
    (let ((h0 (present-gx-grv-fp-hash)))
      (bp-set #x28 (ash 1 6))
      (bp-set #x30 31) (bp-set #x31 3)
      (bp-set #x32 3)  (bp-set #x33 3)
      (bp-set #x88 #x100C1F) (bp-set #x89 #x300C03)
      (bp-set #x00 #x10002) (bp-set #x27 (logior 1 (ash 1 3)))
      (bp-set #x06 (logior 512 (ash 2 22))) (bp-set #x07 0) (bp-set #x08 (ash 1 22))
      (bp-set #x10 (logior (ash 7 4) (ash 1 9)))
      (isa.gx:gx-derive *g* gfx)
      (present-gx-grv-set gfx)
      (dotimes (k (core:gx-draw-count gfx))
        (present-gx-grv-set-word k (isa.gx:gx-draw-word *g* k)))
      (let ((banks (make-array 4096 :element-type 'u32 :initial-element 0)))
        (present-grv-fp-constants banks)
        (check (= (aref banks (+ 2048 34 2)) (f32-bits 0.03125)) "float matrix follows alpha refs"))
      (check (= (gfx-ref *gxgrv-gfx* tev-stage 0 indirect) 2)
             "present-gx-grv-set copies indirect map")
      (check (/= (present-gx-grv-fp-hash) h0) "gx-grv fp hash reflects indirect state")
      (check (= (present-gx-grv-fp-graph) 1) "gx-grv fp graph builds with indirect state")
      (let ((nfp2 (present-rsxr-gx-tev-fp gfx)))
        (check (> nfp2 0) "rsxraster compiles indirect-textured gx-tev-fp-graph to RSX FP slots")))
    ;; Verify 16-unit RSX texture support (unit 7 > old 4-unit cap) & VRAM->VRAM surface copy
    (rsxr-ensure-ready)
    (let ((u 7))
      (setf (aref *sw-tx-on* u) 1 (aref *sw-tx-kind* u) (gfx-code texture-kind d2)
            (aref *sw-tx-unnorm* u) 0 (aref *sw-tx-width* u) 4 (aref *sw-tx-height* u) 4
            (aref *sw-tx-address* u) #x4000 (aref *sw-tx-hash* u) #x12345678
            (aref *sw-tx-format* u) (texfmt-code a8b8g8r8) (aref *sw-tx-layout* u) (gfx-code texture-layout linear)
            (aref *sw-tx-pitch* u) 16 (aref *sw-tx-bytes* u) 4 (aref *sw-tx-swizzle* u) #o3210
            (aref *sw-tx-addr-u* u) (gfx-code address-mode clamp-to-edge)
            (aref *sw-tx-addr-v* u) (gfx-code address-mode clamp-to-edge))
      (check (= (rsxr-upload-textures) 1) "rsxr-upload-textures accepts unit 7 (16-unit RSX)")
      (check (= (aref isa.rsx::*rsx-hd-tex-u-en* 7) 1) "rsx-hd enables texture unit 7")
      (setf (aref *sw-tx-on* u) 0))
    ;; Verify present-sw-copy-surface dispatches NV0039 VRAM->VRAM copy on RSX
    (let ((cg (make-gfx)))
      (setf (gfx-ref cg pass x) 0 (gfx-ref cg pass y) 0
            (gfx-ref cg pass width) 16 (gfx-ref cg pass height) 16
            (gfx-ref cg color-target count) 1
            (gfx-ref cg attachment 0 address) #xF0000000
            (gfx-ref cg color-target 0 format) #x18100)
      (gfx-clear-masked cg 1 0 15 (/ 204.0 255.0) (/ 64.0 255.0) (/ 32.0 255.0) 1.0 0.0 0 0 0 16 16)
      (present-sw-clear cg)
      (check (= (present-sw-copy-surface #xF0000000 16 16 #x18100 #xF2000000 4 4 8 8) 1)
             "present-sw-copy-surface succeeds on RSX")
      (let ((dslot (sw-surface-find #xF2000000 8 8 #x18100 0)))
        (check (< dslot +sw-surfaces+) "destination surface allocated")
        (check (= (aref *rsxr-sf-gpu* dslot) 1) "destination surface stays GPU-resident after VRAM copy")
        (present-sw-gpu-sync-slot dslot 0)
        (let* ((base (aref *sw-sf-base* dslot))
               (r (sw-unorm-int (aref *sw-color* base) 8))
               (g (sw-unorm-int (aref *sw-color* (+ base 1)) 8))
               (b (sw-unorm-int (aref *sw-color* (+ base 2)) 8))
               (a (sw-unorm-int (aref *sw-color* (+ base 3)) 8)))
          (check (and (= r 204) (= g 64) (= b 32) (= a 255))
                 (format nil "VRAM->VRAM copied pixel matches clear color (~D,~D,~D,~D)" r g b a))))
      ;; Shared base-0 slot tests on reference RSX (items 3-5):
      ;; Simulate tight LV2 colour pool fitting only EFB so kept XFB and new targets share CPU base 0.
      (isa.gx:gx-reset *g*)
      (bp-set #x00 0)
      (bp-set #x28 0)
      (bp-set #xF3 (logior (ash 7 16) (ash 7 19)))
      (bp-set #xF6 (logior 0 (ash 1 2)))
      (bp-set #xF7 (logior 2 (ash 3 2)))
      (bp-set #xC0 (logior 10 (ash 15 4) (ash 15 8) (ash 15 12) (ash 1 19)))
      (bp-set #xC1 (logior (ash 5 4) (ash 7 7) (ash 7 10) (ash 7 13) (ash 1 19)))
      (isa.gx:gx-derive *g* gfx)
      (present-gx-grv-set gfx)
      (dotimes (k (core:gx-draw-count (isa.gx:fl-gfx *g*))) (present-gx-grv-set-word k (isa.gx:gx-draw-word *g* k)))
      (sw-surfaces-forget)
      ;; 1. Clear EFB to red, then clamp *sw-color-next* to +sw-color-words+ so subsequent surfaces share base 0
      (setup-rsx-draw-gfx cg #xF0000000 6)
      (gfx-clear-masked cg 1 0 15 1.0 0.0 0.0 1.0 0.0 0 0 0 16 16)
      (present-sw-clear cg)
      (setq *sw-color-next* +sw-color-words+)
      ;; 2. Draw green left half (x=0..8) onto EFB on reference RSX
      (set-test-vtx 0 0 0  0.0 1.0 0.0 1.0)
      (set-test-vtx 1 8 0  0.0 1.0 0.0 1.0)
      (set-test-vtx 2 8 16 0.0 1.0 0.0 1.0)
      (set-test-vtx 3 0 0  0.0 1.0 0.0 1.0)
      (set-test-vtx 4 8 16 0.0 1.0 0.0 1.0)
      (set-test-vtx 5 0 16 0.0 1.0 0.0 1.0)
      (setup-rsx-draw-gfx cg #xF0000000 6)
      (check (= (present-sw-draw cg) 1) "RSX draw green left half of EFB")
      ;; 3. Copy EFB -> kept XFB (#xF2000000, must become shared base 0 slot with cap=0)
      (check (= (present-sw-copy-surface #xF0000000 16 16 #x18100 #xF2000000 0 0 16 16) 1)
             "RSX copy EFB to shared-base-0 kept XFB")
      (let ((efb (sw-surface-find #xF0000000 16 16 #x18100 0))
            (xfb (sw-surface-find #xF2000000 16 16 #x18100 0)))
        (check (and (< efb +sw-surfaces+) (< xfb +sw-surfaces+) (/= efb xfb))
               "EFB and kept XFB occupy distinct slots")
        (check (and (= (aref *sw-sf-base* xfb) 0) (= (aref *sw-sf-cap* xfb) 0))
               "kept XFB uses shared CPU base 0 (cap = 0)")
        ;; 4. Draw blue right half (x=8..16) onto EFB so EFB (green/blue) differs from XFB (green/red)
        (set-test-vtx 0 8 0   0.0 0.0 1.0 1.0)
        (set-test-vtx 1 16 0  0.0 0.0 1.0 1.0)
        (set-test-vtx 2 16 16 0.0 0.0 1.0 1.0)
        (set-test-vtx 3 8 0   0.0 0.0 1.0 1.0)
        (set-test-vtx 4 16 16 0.0 0.0 1.0 1.0)
        (set-test-vtx 5 8 16  0.0 0.0 1.0 1.0)
        (setup-rsx-draw-gfx cg #xF0000000 6)
        (check (= (present-sw-draw cg) 1) "RSX draw blue right half of EFB")
        ;; 5. Sync EFB (read-only download must keep EFB valid in VRAM)
        (present-sw-gpu-sync-slot efb 0)
        (check (= (aref *rsxr-sf-gpu* efb) 1) "EFB stays valid in VRAM after read-only sync")
        (multiple-value-bind (r g b a) (read-sw-px efb 12 12)
          (check (and (= r 0) (= g 0) (= b 255) (= a 255))
                 (format nil "EFB synced right half is blue (~D,~D,~D,~D)" r g b a)))
        ;; 6. Write back kept XFB (downloads green/red into shared *sw-color* base 0)
        (present-sw-gpu-sync-slot xfb 0)
        (multiple-value-bind (r g b a) (read-sw-px xfb 12 12)
          (check (and (= r 255) (= g 0) (= b 0) (= a 255))
                 (format nil "kept XFB write-back right half is red (~D,~D,~D,~D)" r g b a)))
        ;; 7. Draw ONE small yellow triangle onto EFB (x=1..6, y=1..6) and compare full EFB
        (set-test-vtx 0 1 1 1.0 1.0 0.0 1.0)
        (set-test-vtx 1 6 1 1.0 1.0 0.0 1.0)
        (set-test-vtx 2 1 6 1.0 1.0 0.0 1.0)
        (setup-rsx-draw-gfx cg #xF0000000 3)
        (check (= (present-sw-draw cg) 1) "RSX draw small yellow triangle onto EFB after XFB write-back")
        (present-sw-gpu-sync-slot efb 0)
        (multiple-value-bind (r g b a) (read-sw-px efb 2 2)
          (check (and (= r 255) (= g 255) (= b 0) (= a 255))
                 (format nil "EFB pixel inside small triangle is yellow (~D,~D,~D,~D)" r g b a)))
        (multiple-value-bind (r g b a) (read-sw-px efb 5 12)
          (check (and (= r 0) (= g 255) (= b 0) (= a 255))
                 (format nil "EFB pixel on left half outside triangle stays green (~D,~D,~D,~D)" r g b a)))
        (multiple-value-bind (r g b a) (read-sw-px efb 12 12)
          (check (and (= r 0) (= g 0) (= b 255) (= a 255))
                 (format nil "EFB pixel on right half stays blue, not XFB red (~D,~D,~D,~D)" r g b a)))
        ;; 8. Item 5: brand-new shared base-0 slot starts at 0 on VRAM; partial first draw never uploads stale CPU pixels
        (set-test-vtx 0 1 1 0.0 1.0 1.0 1.0)
        (set-test-vtx 1 6 1 0.0 1.0 1.0 1.0)
        (set-test-vtx 2 1 6 0.0 1.0 1.0 1.0)
        (setup-rsx-draw-gfx cg #xF3000000 3)
        (check (= (present-sw-draw cg) 1) "RSX partial first draw onto new shared-base-0 slot")
        (let ((fresh (sw-surface-find #xF3000000 16 16 #x18100 0)))
          (check (and (< fresh +sw-surfaces+) (= (aref *sw-sf-base* fresh) 0) (= (aref *sw-sf-cap* fresh) 0))
                 "new slot allocated as shared base 0")
          (present-sw-gpu-sync-slot fresh 0)
          (multiple-value-bind (r g b a) (read-sw-px fresh 2 2)
            (check (and (= r 0) (= g 255) (= b 255) (= a 255))
                   (format nil "new shared slot pixel inside triangle is cyan (~D,~D,~D,~D)" r g b a)))
          (multiple-value-bind (r g b a) (read-sw-px fresh 12 12)
            (check (and (= r 0) (= g 0) (= b 0) (= a 0))
                   (format nil "new shared slot pixel outside triangle is zero, not stale CPU (~D,~D,~D,~D)"
                           r g b a))))
        ;; 9. Item 4: failed GPU copy with shared base-0 slot returns 0 instead of self-copy
        (let ((saved-init *rsxr-inited*))
          (setq *rsxr-inited* 0)
          (check (= (present-sw-copy-surface #xF0000000 16 16 #x18100 #xF2000000 0 0 16 16) 0)
                 "present-sw-copy-surface returns 0 when GPU copy fails on shared dst")
          (check (= (present-sw-copy-surface #xF2000000 16 16 #x18100 #xF0000000 0 0 16 16) 0)
                 "present-sw-copy-surface returns 0 when GPU copy fails on shared src")
          (setq *rsxr-inited* saved-init)))))
  (format t "present_gxtev_rsx: all checks passed (~D checks)~%" *ok*))

(run-test)
