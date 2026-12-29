;;;; gxtev.lisp - host-neutral core:grv GameCube TEV tests via grvrun against isa.gx reference (no GPU needed).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Builds core:gx-tev-vs-graph and core:gx-tev-fp-graph (src/core/gfx/gxtev.lisp), executes them on
;;;; the CPU grv interpreter (src/isel/grvrun.lisp), and checks every output channel and alpha-test
;;;; kill mask bit-for-bit against src/isa/gx/raster.lisp across:
;;;;   1. vertex shader passthrough (11 vec4 inputs -> 11 vec4 outputs)
;;;;   2. vertex colour passthrough (RASC / RASA)
;;;;   3. register combine with bias (+0.5 / -0.5), sub, scale (1x/2x/4x/0.5x), clamp on/off
;;;;   4. 16 chained TEV stages exercising K0-K3 fractions and register selections
;;;;   5. tex-swap and ras-swap channel permutations
;;;;   6. projective texture sampling (s/q, t/q) including q == 0 guard
;;;;   7. all 8 TEV compare modes (R8, GR16, BGR24, RGB8/A8; > and ==)
;;;;   8. alpha test across all 4 logic ops (AND, OR, XOR, XNOR) and compare funcs
;;;;   9. gx-tev-key hash sensitivity

(in-package :isel)

(defvar *g* (isa.gx:make-flipper))
(defvar *frame* (make-array +gf-size+ :element-type 'u32 :initial-element 0))
(defvar *banks* (make-array 4096 :element-type 'u32 :initial-element 0))
(defparameter *gxt-checks* 0)
(defparameter *gxt-sample-u* 0.0)
(defparameter *gxt-sample-v* 0.0)
(defparameter *gxt-tex-rgba* (make-array 8 :element-type 'u32 :initial-element #xFFFFFFFF))

(defun gxt-assert (ok msg)
  (unless ok (error "present_gxtev FAIL: ~A" msg))
  (setq *gxt-checks* (+ *gxt-checks* 1)))

(defun bp-set (reg val)
  (isa.gx:gx-fifo-push *g* 1 #x61)
  (isa.gx:gx-fifo-push *g* 4 (logior (ash reg 24) (logand val #xFFFFFF))))

(defun grvrun-sample (frame imm n mask)
  (declare (type (simple-array u32 (8192)) frame) (type u32 imm n mask) (ignore n))
  (let* ((unit (logand imm 7))
         (tex (aref *gxt-tex-rgba* unit)))
    (setq *gxt-sample-u* (bits-f32 (aref frame (+ +gf-sarg+ 0)))
          *gxt-sample-v* (bits-f32 (aref frame (+ +gf-sarg+ 8))))
    (dotimes (l 8)
      (when (logbitp l mask)
        (dotimes (c 4)
          (let ((ch (ldb (byte 8 (- 24 (* 8 c))) tex)))
            (setf (aref frame (+ +gf-sres+ (* 8 c) l)) (f32-bits (/ (float ch 1.0) 255.0))))))))
  nil)

(defun load-gx-banks ()
  (dotimes (i 4096) (setf (aref *banks* i) 0))
  (dotimes (k (core:gx-draw-count (isa.gx:fl-gfx *g*)))
    (setf (aref *banks* (+ +gf-bank+ k)) (isa.gx:gx-draw-word *g* k))))

(defun set-lane-vec4 (slot x y z w)
  (let ((vals (list x y z w)))
    (dotimes (c 4)
      (setf (aref *frame* (+ +gf-in+ (* 8 (+ (* 4 slot) c)) 0)) (f32-bits (nth c vals))))))

(defun set-lane-rgba (slot rgba)
  (set-lane-vec4 slot
                 (/ (float (ldb (byte 8 24) rgba) 1.0) 255.0)
                 (/ (float (ldb (byte 8 16) rgba) 1.0) 255.0)
                 (/ (float (ldb (byte 8 8) rgba) 1.0) 255.0)
                 (/ (float (ldb (byte 8 0) rgba) 1.0) 255.0)))

(defun run-gx-fp (ras0 ras1 tex-rgba &key (s 0.5) (tt 0.25) (q 1.0))
  "Run both core:gx-tev-fp-graph (via grvrun) and isa.gx reference; return (values grv-rgba ref-rgba grv-kill ref-kill)."
  (let ((gfx (isa.gx:fl-gfx *g*)))
    (isa.gx:gx-derive *g* gfx)
    (gxt-assert (= (gx-tev-fp-graph gfx 1) 1) "gx-tev-fp-graph builds cleanly")
    (grv-dead)
    (dotimes (i +gf-size+) (setf (aref *frame* i) 0))
    (setf (aref *frame* +gf-ctl+) 1
          (aref *frame* (+ +gf-ctl+ 1)) 1)
    (set-lane-rgba 0 ras0)
    (set-lane-rgba 1 ras1)
    (dotimes (u 8)
      (set-lane-vec4 (+ 2 u) s tt q 0.0)
      (setf (aref *gxt-tex-rgba* u) tex-rgba))
    (load-gx-banks)
    (gxt-assert (= (grvrun *frame* *banks*) 0) "grvrun executes gx-tev-fp-graph")
    (let ((grv-rgba 0)
          (grv-kill (logand (aref *frame* (+ +gf-ctl+ 2)) 1)))
      (dotimes (c 4)
        (let* ((f (bits-f32 (aref *frame* (+ +gf-out+ (* 8 c) 0))))
               (b (min 255 (max 0 (floor (+ (* f 255.0) 0.5))))))
          (setq grv-rgba (logior grv-rgba (ash b (- 24 (* 8 c)))))))
      ;; Run isa.gx reference TEV stages
      (dotimes (k 16)
        (let ((w (isa.gx:gx-draw-word *g* k)))
          (setf (aref (isa.gx::fl-tr *g*) k) (sext 11 (logand w #x7FF)))))
      (let ((nstages (max 1 (min 16 (gfx-ref gfx tev-stage count)))))
        (dotimes (st nstages)
          (let ((stage-tex (if (= (gfx-ref gfx tev-stage st texture-enable) 1) tex-rgba #xFFFFFFFF)))
            (isa.gx::tev-stage *g* st ras0 ras1 stage-tex)))
        (let* ((cd (* 4 (logand (gfx-ref gfx tev-stage (- nstages 1) color-dest) 3)))
               (ad (* 4 (logand (gfx-ref gfx tev-stage (- nstages 1) alpha-dest) 3)))
               (tr (isa.gx::fl-tr *g*))
               (rr (logand (aref tr cd) 255))
               (rg (logand (aref tr (+ cd 1)) 255))
               (rb (logand (aref tr (+ cd 2)) 255))
               (ra (logand (aref tr (+ ad 3)) 255))
               (ref-rgba (logior (ash rr 24) (ash rg 16) (ash rb 8) ra))
               (ref-kill (if (and (= (gfx-ref gfx tev-alpha enable) 1)
                                  (not (isa.gx::alpha-test-passes *g* ra)))
                             1 0)))
          (values grv-rgba ref-rgba grv-kill ref-kill))))))

(defun check-fp (label ras0 ras1 tex-rgba &key (s 0.5) (tt 0.25) (q 1.0))
  (multiple-value-bind (g-rgba r-rgba g-kill r-kill)
      (run-gx-fp ras0 ras1 tex-rgba :s s :tt tt :q q)
    (gxt-assert (= g-rgba r-rgba)
                (format nil "~A rgba mismatch: grv=~8,'0X ref=~8,'0X" label g-rgba r-rgba))
    (gxt-assert (= g-kill r-kill)
                (format nil "~A kill mismatch: grv=~D ref=~D" label g-kill r-kill))))

(defun reset-gx ()
  (isa.gx:gx-reset *g*)
  ;; 1 stage, swap table 0 identity (r=0, g=1, b=2, a=3), alpha test always pass
  (bp-set #x00 0)
  (bp-set #x28 0)
  (bp-set #xF3 (logior (ash 7 16) (ash 7 19)))
  (bp-set #xF6 (logior (ash 0 0) (ash 1 2)))
  (bp-set #xF7 (logior (ash 2 0) (ash 3 2))))

(defun set-tev-reg (idx r g b a)
  ;; low reg: R (bits 0..10), A (bits 12..22), bit 23 = 0 (register, not konst)
  ;; high reg: B (bits 0..10), G (bits 12..22), bit 23 = 0
  (let ((base (+ #xE0 (* 2 idx))))
    (bp-set base (logior (logand r #x7FF) (ash (logand a #x7FF) 12)))
    (bp-set (+ base 1) (logior (logand b #x7FF) (ash (logand g #x7FF) 12)))))

(defun set-tev-konst (idx r g b a)
  (let ((base (+ #xE0 (* 2 idx))))
    (bp-set base (logior (logand r #xFF) (ash (logand a #xFF) 12) (ash 1 23)))
    (bp-set (+ base 1) (logior (logand b #xFF) (ash (logand g #xFF) 12) (ash 1 23)))))

(defun set-stage-color (s a b c d &key (bias 0) (sub 0) (clamp 1) (scale 0) (dest 0))
  (bp-set (+ #xC0 (* 2 s))
          (logior (logand d 15) (ash (logand c 15) 4) (ash (logand b 15) 8) (ash (logand a 15) 12)
                  (ash (logand bias 3) 16) (ash (logand sub 1) 18) (ash (logand clamp 1) 19)
                  (ash (logand scale 3) 20) (ash (logand dest 3) 22))))

(defun set-stage-alpha (s a b c d &key (bias 0) (sub 0) (clamp 1) (scale 0) (dest 0) (rswap 0) (tswap 0))
  (bp-set (+ #xC1 (* 2 s))
          (logior (logand rswap 3) (ash (logand tswap 3) 2)
                  (ash (logand d 7) 4) (ash (logand c 7) 7) (ash (logand b 7) 10) (ash (logand a 7) 13)
                  (ash (logand bias 3) 16) (ash (logand sub 1) 18) (ash (logand clamp 1) 19)
                  (ash (logand scale 3) 20) (ash (logand dest 3) 22))))

;;; 1. Vertex shader passthrough
(defun test-vs ()
  (gxt-assert (= (gx-tev-vs-graph) 1) "gx-tev-vs-graph builds cleanly")
  (grv-dead)
  (dotimes (i +gf-size+) (setf (aref *frame* i) 0))
  (setf (aref *frame* +gf-ctl+) 1
        (aref *frame* (+ +gf-ctl+ 1)) 1)
  (dotimes (s 11)
    (set-lane-vec4 s (+ 1.0 s) (+ 2.5 s) (- 0.5 s) (+ 0.25 s)))
  (gxt-assert (= (grvrun *frame* *banks*) 0) "grvrun executes gx-tev-vs-graph")
  (dotimes (s 11)
    (dotimes (c 4)
      (let ((in-b (aref *frame* (+ +gf-in+ (* 8 (+ (* 4 s) c)) 0)))
            (out-b (aref *frame* (+ +gf-out+ (* 8 (+ (* 4 s) c)) 0))))
        (gxt-assert (= in-b out-b) (format nil "vs slot ~D comp ~D passthrough" s c))))))

;;; 2. Vertex colour passthrough
(defun test-ras-pass ()
  (reset-gx)
  (set-stage-color 0 15 15 15 10) ; D = RASC
  (set-stage-alpha 0 7 7 7 5)     ; D = RASA
  (check-fp "ras-pass" #x4284C6E8 #x11223344 #xFFFFFFFF))

;;; 3. Combine modes: bias, sub, scale, clamp, signed registers
(defun test-combine-modes ()
  (reset-gx)
  (set-tev-reg 1 60 120 180 200)   ; C0
  (set-tev-reg 2 -40 300 50 90)    ; C1 (negative R, >255 G)
  (dolist (bias '(0 1 2))
    (dolist (sub '(0 1))
      (dolist (scale '(0 1 2 3))
        (dolist (clamp '(0 1))
          (set-stage-color 0 2 4 10 2 :bias bias :sub sub :scale scale :clamp clamp)
          (set-stage-alpha 0 1 2 5 1 :bias bias :sub sub :scale scale :clamp clamp)
          (check-fp (format nil "combine-b~D-s~D-sc~D-cl~D" bias sub scale clamp)
                    #x8040C0A0 #x336699CC #xFFFFFFFF))))))

;;; 4. 16 chained stages with K0-K3 fractions and konst register selections
(defun test-16-stages-konst ()
  (reset-gx)
  (bp-set #x00 (ash 15 10)) ; 16 stages (count = field + 1)
  (set-tev-konst 0 10 20 30 40)
  (set-tev-konst 1 5 15 25 35)
  (set-tev-konst 2 12 8 4 16)
  (set-tev-konst 3 20 10 5 15)
  (set-tev-reg 0 0 0 0 0)
  (dotimes (s 16)
    (let* ((pair (ash s -1))
           (kc (if (< s 8) s (+ 12 (mod s 4))))
           (ka (if (< s 8) s (+ 16 (mod s 16)))))
      (when (= (logand s 1) 0)
        (let* ((kc1 (if (< (+ s 1) 8) (+ s 1) (+ 12 (mod (+ s 1) 4))))
               (ka1 (if (< (+ s 1) 8) (+ s 1) (+ 16 (mod (+ s 1) 16)))))
          (bp-set (+ #xF6 (* 2 pair))
                  (logior (ash (logand kc 31) 4) (ash (logand ka 31) 9)
                          (ash (logand kc1 31) 14) (ash (logand ka1 31) 19)))))
      ;; PREV = PREV + KONST (clamped)
      (set-stage-color s 14 15 15 0 :clamp 1 :dest 0)
      (set-stage-alpha s 6 7 7 0 :clamp 1 :dest 0)))
  (check-fp "16-stages-konst" #x11223344 #x55667788 #xFFFFFFFF))

;;; 5. Swap tables
(defun test-swaps ()
  (reset-gx)
  ;; swap table 1: B, G, R, A (2, 1, 0, 3) -> bp F8 (r=2,g=1), F9 (b=0,a=3)
  (bp-set #xF8 (logior 2 (ash 1 2)))
  (bp-set #xF9 (logior 0 (ash 3 2)))
  ;; enable texture 0 with coord 0
  (bp-set #x28 (logior (ash 1 6)))
  (set-stage-color 0 8 10 13 15) ; lerp(TEX, RAS, 0.5) with both swapped (swap bits live in alpha reg)
  (set-stage-alpha 0 4 5 7 7 :rswap 1 :tswap 1)
  (check-fp "swaps" #x204080C0 #x00000000 #x10305070))

;;; 6. Projective texture sampling and q == 0 guard
(defun test-projective-tex ()
  (reset-gx)
  (bp-set #x28 (logior (ash 1 6)))
  (set-stage-color 0 15 15 15 8) ; D = TEXC
  (set-stage-alpha 0 7 7 7 4)    ; D = TEXA
  (check-fp "tex-proj" #xFFFFFFFF #xFFFFFFFF #x336699CC :s 1.5 :tt 0.75 :q 2.0)
  (gxt-assert (< (abs (- *gxt-sample-u* 0.75)) 1e-5) "s/q == 0.75")
  (gxt-assert (< (abs (- *gxt-sample-v* 0.375)) 1e-5) "t/q == 0.375")
  (check-fp "tex-q0" #xFFFFFFFF #xFFFFFFFF #xAABBCCDD :s 0.4 :tt 0.6 :q 0.0)
  (gxt-assert (< (abs (- *gxt-sample-u* 0.4)) 1e-5) "q==0 uses s")
  (gxt-assert (< (abs (- *gxt-sample-v* 0.6)) 1e-5) "q==0 uses t"))

;;; 7. All 8 TEV compare modes (bias = 3)
(defun test-compare-modes ()
  (reset-gx)
  (set-tev-reg 1 100 50 200 120) ; C0
  (set-tev-reg 2 100 50 180 120) ; C1 (same R,G,A; smaller B)
  (dotimes (mode 8)
    (let ((scale (ash mode -1)) (sub (logand mode 1)))
      (set-stage-color 0 2 4 10 15 :bias 3 :sub sub :scale scale :clamp 1)
      (set-stage-alpha 0 1 2 5 7 :bias 3 :sub sub :scale scale :clamp 1)
      (check-fp (format nil "compare-m~D" mode) #x406080A0 #x00000000 #xFFFFFFFF))))

;;; 8. Alpha test (all 4 logic ops and compare functions)
(defun test-alpha-test ()
  (reset-gx)
  (set-stage-color 0 15 15 15 10)
  (set-stage-alpha 0 7 7 7 5)
  (dolist (logic '(0 1 2 3))
    (dolist (f0 '(0 1 2 3 4 5 6 7))
      (let ((f1 (mod (+ f0 3) 8)))
        (bp-set #xF3 (logior #x40 (ash #xC0 8) (ash f0 16) (ash f1 19) (ash logic 22)))
        (dolist (a '(#x20 #x40 #x80 #xC0 #xE0))
          (check-fp (format nil "alpha-l~D-f~D-~D-a~2,'0X" logic f0 f1 a)
                    (logior #x11223300 a) 0 #xFFFFFFFF))))))

;;; 9. Indirect texture coordinate offsets (grvrun + gx-tev-key)
(defun indirect-loads (base)
  (let ((count 0))
    (dotimes (x core::*grv-n* count)
      (when (and (= (aref core::*grv-kind* x) (core:grv-kind "cbank"))
                 (= (aref core::*grv-imm* x) 1)
                 (>= (aref core::*grv-imm* (core::grv-arg-of x 0)) base))
        (setq count (+ count 1))))))

(defun test-indirect ()
  (reset-gx)
  ;; Texture 0 (main, 32x4), texture 1 (indirect, 4x4), coords 0 and 1
  (bp-set #x28 (logior (ash 1 6)))
  (bp-set #x30 31) (bp-set #x31 3)
  (bp-set #x32 3)  (bp-set #x33 3)
  (bp-set #x88 #x100C1F)
  (bp-set #x89 #x300C03)
  (set-stage-color 0 15 15 15 8)
  (set-stage-alpha 0 7 7 7 4)
  (let ((gfx (isa.gx:fl-gfx *g*)))
    (isa.gx:gx-derive *g* gfx)
    (let ((k-dir (gx-tev-key gfx)))
      (gx-tev-fp-graph gfx 1)
      (gxt-assert (= (indirect-loads 21) 0) "direct stages emit no indirect loads")
      (gxt-assert (= (core:gx-draw-count gfx) 21) "direct draw keeps the packed block")
      ;; Enable 1 indirect stage: map=1, coord=1; matrix 1 with ma=+512, mb=0, mc=0, md=-512, me=+256, mf=+256, scale=18
      ;; scale = 18 = 0b010010 -> sA=2, sB=0, sC=1 (expn=18 => factor = 2^(18-27) = 2^-9)
      ;; ds = 2^-9 / 32 = 2^-14; dt = 2^-9 / 4 = 2^-11
      ;; ma = +512 => ind-sa = 512 * 2^-14 = 1/32
      ;; md = -512 (11-bit 0x600) => ind-tb = -512 * 2^-11 = -1/4
      ;; me = +256 => ind-sg = 256 * 2^-14 = 1/64
      ;; mf = +256 => ind-tg = 256 * 2^-11 = 1/8
      (bp-set #x00 #x10002)
      (bp-set #x27 (logior 1 (ash 1 3))) ; stage 0: map=1, coord=1
      (bp-set #x25 0)
      (bp-set #x06 (logior 512 (ash 0 11) (ash 2 22)))
      (bp-set #x07 (logior 0 (ash #x600 11) (ash 0 22)))
      (bp-set #x08 (logior 256 (ash 256 11) (ash 1 22)))
      ;; TEV_INDIRECT 0: stage=0, fmt=0, bias=7 (A,B,G all biased by -128), matrix=1
      (bp-set #x10 (logior (ash 7 4) (ash 1 9)))
      (isa.gx:gx-derive *g* gfx)
      (let ((k-ind (gx-tev-key gfx)))
        (gxt-assert (/= k-dir k-ind) "gx-tev-key changes when indirect texturing enabled")
        (gxt-assert (= (gfx-ref gfx tev-stage 0 indirect) 2) "indirect map u+1 == 2")
        (gxt-assert (= (gx-tev-fp-graph gfx 1) 1) "gx-tev-fp-graph builds with indirect stage")
        (gxt-assert (= (indirect-loads 21) 8) "one stage reads two scales and two matrix rows")
        (grv-dead)
        (dotimes (i +gf-size+) (setf (aref *frame* i) 0))
        (setf (aref *frame* +gf-ctl+) 1
              (aref *frame* (+ +gf-ctl+ 1)) 1)
        (set-lane-rgba 0 #xFFFFFFFF)
        (set-lane-rgba 1 #xFFFFFFFF)
        (set-lane-vec4 2 0.25 0.5 1.0 0.0) ; coord 0 (s=0.25, t=0.5)
        (set-lane-vec4 3 0.5  0.25 1.0 0.0) ; coord 1 (indirect)
        ;; Unit 0 = main texel output; Unit 1 = indirect sample: R=0, G=132 (+4), B=126 (-2), A=130 (+2)
        (setf (aref *gxt-tex-rgba* 0) #x55667788
              (aref *gxt-tex-rgba* 1) #x00847E82)
        (load-gx-banks)
        (gxt-assert (= (grvrun *frame* *banks*) 0) "grvrun executes indirect gx-tev-fp-graph")
        ;; Expected main sample coords:
        ;; du = (+2)*(1/32) + (-2)*0 + (+4)*(1/64) = 1/16 + 1/16 = 0.125 => u = 0.25 + 0.125 = 0.375
        ;; dv = (+2)*0 + (-2)*(-1/4) + (+4)*(1/8) = 0.5 + 0.5 = 1.0 => v = 0.5 + 1.0 = 1.5
        (gxt-assert (< (abs (- *gxt-sample-u* 0.375)) 1e-5) "indirect u offset matches A+G")
        (gxt-assert (< (abs (- *gxt-sample-v* 1.5)) 1e-5) "indirect v offset matches negative B+G")
        (dotimes (c 4)
          (let ((f (bits-f32 (aref *frame* (+ +gf-out+ (* 8 c))))))
            (gxt-assert (= (floor (+ (* f 255.0) 0.5)) (ldb (byte 8 (- 24 (* c 8))) #x55667788))
                        "indirect stage preserves sampled pixel")))
        ;; Reuse the same graph after a BP write, including a formerly zero coefficient.
        (bp-set #x06 (logior 256 (ash 128 11) (ash 2 22)))
        (isa.gx:gx-derive *g* gfx)
        (gxt-assert (= k-ind (gx-tev-key gfx)) "indirect matrix is draw data")
        (load-gx-banks)
        (gxt-assert (= (grvrun *frame* *banks*) 0) "replay the cached graph")
        (gxt-assert (< (abs (- *gxt-sample-u* 0.34375)) 1e-5) "changed S row")
        (gxt-assert (< (abs (- *gxt-sample-v* 1.625)) 1e-5) "new nonzero T term")
        (macrolet ((change (field index)
                     `(let ((old (gfx-ref gfx tev-stage 0 ,field)))
                        (setf (gfx-ref gfx tev-stage 0 ,field) (logxor old 1))
                        (gxt-assert (= k-ind (gx-tev-key gfx)) "coefficient leaves key stable")
                        (gxt-assert (= (isa.gx:gx-draw-word *g* (+ 21 ,index)) (logxor old 1))
                                    "changed coefficient in its own draw word")
                        (setf (gfx-ref gfx tev-stage 0 ,field) old))))
          (change ind-s 0) (change ind-t 1)
          (change ind-sa 2) (change ind-sb 3) (change ind-sg 4)
          (change ind-ta 5) (change ind-tb 6) (change ind-tg 7))
        (setf (gfx-ref gfx tev-stage 0 ind-bias) 0)
        (gxt-assert (/= k-ind (gx-tev-key gfx)) "bias remains shader state")
        (setf (gfx-ref gfx tev-stage 0 ind-bias) 7 (gfx-ref gfx tev-stage 0 ind-coord) 0)
        (gxt-assert (/= k-ind (gx-tev-key gfx)) "coordinate remains shader state")
        (setf (gfx-ref gfx tev-stage 0 ind-coord) 1 (gfx-ref gfx tev-stage 0 indirect) 1)
        (gxt-assert (/= k-ind (gx-tev-key gfx)) "map remains shader state")
        (setf (gfx-ref gfx tev-stage count) 0)
        (gxt-assert (= (core:gx-draw-count gfx) 29) "zero count still draws stage zero")
        (setf (gfx-ref gfx tev-stage count) 16 (gfx-ref gfx tev-stage 15 indirect) 1
              (gfx-ref gfx tev-stage 15 ind-tg) #x3F000000)
        (gxt-assert (= (core:gx-draw-count gfx) 149) "last stage fits the draw block")
        (gxt-assert (= (isa.gx:gx-draw-word *g* 148) #x3F000000) "stage 15 final T coefficient")))))

;;; 10. Key hash sensitivity
(defun test-key-hash ()
  (reset-gx)
  (let ((gfx (isa.gx:fl-gfx *g*)))
    (isa.gx:gx-derive *g* gfx)
    (let ((k0 (gx-tev-key gfx)))
      (set-stage-color 0 10 15 15 15 :sub 1)
      (isa.gx:gx-derive *g* gfx)
      (let ((k1 (gx-tev-key gfx)))
        (gxt-assert (/= k0 k1) "gx-tev-key changes when TEV stage changes")))))

(test-vs)
(test-ras-pass)
(test-combine-modes)
(test-16-stages-konst)
(test-swaps)
(test-projective-tex)
(test-compare-modes)
(test-alpha-test)
(test-indirect)
(test-key-hash)
(format t "present_gxtev: all checks passed (~D checks)~%" *gxt-checks*)
