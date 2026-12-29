;;;; passplan.lisp - verify PS1-GPU (:pass-op :gfx-raster :pass-item :pixel) routes through LV2 :cell
;;;; passplan (CELL-RT-PICK-DOMAIN), ignores ring :ITEMS capacity, picks startup from declared static
;;;; k & launch, prices real frame pixels and GDDR3->XDR readback bytes at frame boundaries, logs
;;;; decisions honestly, honors CLI --raster overrides, and falls back to :ppu when RSX is unavailable.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :test.ps1.passplan
  (:use :cl :core :sys.ps1))

(in-package :test.ps1.passplan)

(defun ps1-gpu-ring64-step (a b)
  (declare (type u64 a b) (ignore a b))
  nil)

;; Identical :pass-op / :pass-item unit with 64x smaller :items ring (64 vs ps1-gpu's 4096)
;; to prove ring capacity has zero effect on planner costs or domain selection.
(defunit ps1-gpu-ring64
  :body ps1-gpu-ring64-step :items 64 :batch 16 :arity 2
  :role :compute :switches 1
  :pass-op :gfx-raster :pass-item :pixel)

(defun ps1-gpu-ring64-thread-rest () nil)

(define-unit-passplan :units (ps1-gpu-ring64))

(in-package :sys.ps1)

(declaim (type u64 *test-last-pix* *test-last-rb*)
         (type u32 *test-last-dom*))
(defparameter *test-last-pix* 0)
(defparameter *test-last-rb* 0)
(defparameter *test-last-dom* #xFFFFFFFF)

(defun ps1-pass-frame (pixels readback-bytes)
  (declare (type u64 pixels readback-bytes))
  (setq *test-last-pix* pixels
        *test-last-rb* readback-bytes
        *test-last-dom* (ps1-gpu-pass-pick pixels readback-bytes +unit-pass-host-mem+))
  nil)

(defun pp-chk (name ok)
  (declare (type string name))
  (unless ok
    (host-write-string "FAIL: ")
    (host-write-string name)
    (host-newline))
  nil)

(defun test-ps1-passplan ()
  ;; 1. Frame 0 / startup: pick strictly from declared static k and launch (zero invented pixel count)
  (ps1-gpu-pass-set-gpu-avail 1)
  (test.ps1.passplan::ps1-gpu-ring64-pass-set-gpu-avail 1)
  (let ((dom0 (ps1-gpu-pass-pick-static +unit-pass-host-mem+))
        (dom0-r64 (test.ps1.passplan::ps1-gpu-ring64-pass-pick-static test.ps1.passplan::+unit-pass-host-mem+))
        (k-ppu (ps1-gpu-pass-domain-slope os.lv2.cellplan:+cell-dom-ppu+))
        (k-rsx (ps1-gpu-pass-domain-slope os.lv2.cellplan:+cell-dom-rsx+))
        (l-ppu (ps1-gpu-pass-domain-launch os.lv2.cellplan:+cell-dom-ppu+ +unit-pass-host-mem+))
        (l-rsx (ps1-gpu-pass-domain-launch os.lv2.cellplan:+cell-dom-rsx+ +unit-pass-host-mem+)))
    (declare (type u32 dom0 dom0-r64) (type u64 k-ppu k-rsx l-ppu l-rsx))
    (pp-chk "startup-rsx-picked" (= dom0 os.lv2.cellplan:+cell-dom-rsx+))
    (pp-chk "startup-gpu-p" (= (ps1-gpu-pass-gpu-p) 1))
    (pp-chk "startup-rsx-lower-slope" (< k-rsx k-ppu))
    (pp-chk "startup-ring-size-invariant-dom" (= dom0 dom0-r64))
    (pp-chk "startup-ring-size-invariant-slope"
            (= k-ppu (test.ps1.passplan::ps1-gpu-ring64-pass-domain-slope os.lv2.cellplan:+cell-dom-ppu+)))
    (pp-chk "startup-ring-size-invariant-launch"
            (= l-rsx (test.ps1.passplan::ps1-gpu-ring64-pass-domain-launch os.lv2.cellplan:+cell-dom-rsx+ test.ps1.passplan::+unit-pass-host-mem+)))
    (pp-chk "startup-ppu-launch-positive" (> l-ppu 0))
    (ps1-gpu-pass-say +unit-pass-host-mem+ #xFFFFFFFF)
    ;; Explicit CLI --raster 0 override at startup: logs override + planner choice
    (ps1-gpu-pass-say +unit-pass-host-mem+ +unit-pass-cpu-dom+))

  ;; 2. Real low-readback frame (87,000 pixels, 0 B readback): RSX wins clearly; ring :items invariant
  (let ((dom (ps1-gpu-pass-pick 87000 0 +unit-pass-host-mem+))
        (dom-r64 (test.ps1.passplan::ps1-gpu-ring64-pass-pick 87000 0 test.ps1.passplan::+unit-pass-host-mem+))
        (c-ppu (ps1-gpu-pass-domain-cost os.lv2.cellplan:+cell-dom-ppu+ 87000 0 +unit-pass-host-mem+))
        (c-rsx (ps1-gpu-pass-domain-cost os.lv2.cellplan:+cell-dom-rsx+ 87000 0 +unit-pass-host-mem+))
        (c-ppu-r64 (test.ps1.passplan::ps1-gpu-ring64-pass-domain-cost os.lv2.cellplan:+cell-dom-ppu+ 87000 0 test.ps1.passplan::+unit-pass-host-mem+))
        (c-rsx-r64 (test.ps1.passplan::ps1-gpu-ring64-pass-domain-cost os.lv2.cellplan:+cell-dom-rsx+ 87000 0 test.ps1.passplan::+unit-pass-host-mem+)))
    (declare (type u32 dom dom-r64) (type u64 c-ppu c-rsx c-ppu-r64 c-rsx-r64))
    (pp-chk "low-rb-rsx-picked" (= dom os.lv2.cellplan:+cell-dom-rsx+))
    (pp-chk "low-rb-gpu-p" (= (ps1-gpu-pass-gpu-p) 1))
    (pp-chk "low-rb-rsx-cheaper" (< c-rsx c-ppu))
    (pp-chk "low-rb-ring-invariant-dom" (= dom dom-r64))
    (pp-chk "low-rb-ring-invariant-ppu" (= c-ppu c-ppu-r64))
    (pp-chk "low-rb-ring-invariant-rsx" (= c-rsx c-rsx-r64))
    (ps1-gpu-pass-say +unit-pass-host-mem+ #xFFFFFFFF))

  ;; 3. Heavy VRAM readback frame (87,000 pixels, 100 KiB = 102,400 B readback at 8 MB/s GDDR3):
  ;;    RSX draw + :gddr3->:xdr transfer edge exceeds PPU draw -> flips cleanly to :ppu
  (let ((dom (ps1-gpu-pass-pick 87000 102400 +unit-pass-host-mem+))
        (dom-r64 (test.ps1.passplan::ps1-gpu-ring64-pass-pick 87000 102400 test.ps1.passplan::+unit-pass-host-mem+))
        (c-ppu (ps1-gpu-pass-domain-cost os.lv2.cellplan:+cell-dom-ppu+ 87000 102400 +unit-pass-host-mem+))
        (c-rsx (ps1-gpu-pass-domain-cost os.lv2.cellplan:+cell-dom-rsx+ 87000 102400 +unit-pass-host-mem+))
        (c-rsx-r64 (test.ps1.passplan::ps1-gpu-ring64-pass-domain-cost os.lv2.cellplan:+cell-dom-rsx+ 87000 102400 test.ps1.passplan::+unit-pass-host-mem+)))
    (declare (type u32 dom dom-r64) (type u64 c-ppu c-rsx c-rsx-r64))
    (pp-chk "heavy-rb-ppu-picked" (= dom os.lv2.cellplan:+cell-dom-ppu+))
    (pp-chk "heavy-rb-gpu-p-zero" (= (ps1-gpu-pass-gpu-p) 0))
    (pp-chk "heavy-rb-ppu-cheaper" (< c-ppu c-rsx))
    (pp-chk "heavy-rb-ring-invariant-dom" (= dom dom-r64))
    (pp-chk "heavy-rb-ring-invariant-rsx" (= c-rsx c-rsx-r64))
    (ps1-gpu-pass-say +unit-pass-host-mem+ #xFFFFFFFF)
    ;; Explicit CLI --raster 1 override on heavy-readback frame still wins cleanly
    (ps1-gpu-pass-say +unit-pass-host-mem+ +unit-pass-first-gpu-dom+))

  ;; 4. Tiny frame (500 pixels, 0 B readback): below RSX FIFO submit latency -> stays on :ppu
  (let ((dom (ps1-gpu-pass-pick 500 0 +unit-pass-host-mem+)))
    (declare (type u32 dom))
    (pp-chk "tiny-frame-ppu-picked" (= dom os.lv2.cellplan:+cell-dom-ppu+)))

  ;; 5. Real PS1 GP0 fill + GP0(C0h) StoreImage + DMA2 / GPUREAD + ps1-vblank frame counters
  (ps1-reset)
  ;; Frame 1: 320x240 GP0(02h) Quick Fill = 76,800 pixels, 0 B readback -> RSX
  (ps1-gp0-write-direct #x02112233)
  (ps1-gp0-write-direct #x00000000)
  (ps1-gp0-write-direct #x00F00140)
  (ps1-vblank)
  (pp-chk "vblank-frame1-pixels" (= *test-last-pix* 76800))
  (pp-chk "vblank-frame1-rb-zero" (= *test-last-rb* 0))
  (pp-chk "vblank-frame1-picks-rsx" (= *test-last-dom* os.lv2.cellplan:+cell-dom-rsx+))
  ;; Frame 2: 320x240 GP0(02h) Quick Fill + 256x200 GP0(C0h) StoreImage (102,400 B = 25,600 words)
  ;;          drained by DMA2 (25,599 words) + ps1-gpu-read (1 word) -> flips to PPU
  (ps1-gp0-write-direct #x02445566)
  (ps1-gp0-write-direct #x00000000)
  (ps1-gp0-write-direct #x00F00140)
  (ps1-gp0-write-direct #xC0000000)
  (ps1-gp0-write-direct #x00000000)
  (ps1-gp0-write-direct #x00C80100)
  (dma-run-to-ram 2 #x00010000 4 25599)
  (ps1-gpu-read)
  (ps1-vblank)
  (pp-chk "vblank-frame2-pixels" (= *test-last-pix* 76800))
  (pp-chk "vblank-frame2-rb-100k" (= *test-last-rb* 102400))
  (pp-chk "vblank-frame2-flips-ppu" (= *test-last-dom* os.lv2.cellplan:+cell-dom-ppu+))

  ;; 6. Hysteresis (ps1-pass-roundtrip-cost + ps1-pass-hysteresis-step) and drb-actual accounting
  (ps1-gpu-pass-set-gpu-avail 1)
  (let ((rt (ps1-pass-roundtrip-cost)))
    (declare (type u64 rt))
    (pp-chk "roundtrip-cost-positive" (> rt 0))
    ;; Seed on RSX: one noisy heavy-readback frame accumulates credit < threshold and does NOT flip
    (ps1-pass-hysteresis-reset os.lv2.cellplan:+cell-dom-rsx+)
    (pp-chk "hyst-single-heavy-no-flip" (= (ps1-pass-hysteresis-step 87000 102400) 0))
    (pp-chk "hyst-single-heavy-target-ppu" (= *ps1-pass-switch-target* os.lv2.cellplan:+cell-dom-ppu+))
    (let ((c1 *ps1-pass-switch-credit*))
      (declare (type u64 c1))
      (pp-chk "hyst-single-heavy-credit-in-range" (and (> c1 0) (< c1 rt)))
      ;; A subsequent RSX-winning frame decays credit
      (pp-chk "hyst-rsx-frame-no-flip" (= (ps1-pass-hysteresis-step 87000 0) 0))
      (pp-chk "hyst-rsx-frame-decays-credit" (< *ps1-pass-switch-credit* c1)))
    ;; Sustained heavy-readback frames accumulate >= roundtrip cost and commit the switch to PPU
    (let ((flipped 0) (steps 0))
      (declare (type u32 flipped steps))
      (loop while (and (= flipped 0) (< steps 64)) do
        (setq flipped (ps1-pass-hysteresis-step 87000 102400)
              steps (+ steps 1)))
      (pp-chk "hyst-sustained-flips-ppu" (= flipped 1))
      (pp-chk "hyst-sustained-multiple-frames" (> steps 1))
      (pp-chk "hyst-last-dom-ppu" (= *ps1-pass-last-dom* os.lv2.cellplan:+cell-dom-ppu+))
      (pp-chk "hyst-credit-reset" (= *ps1-pass-switch-credit* 0))
      (pp-chk "hyst-target-reset" (= *ps1-pass-switch-target* #xFFFFFFFF))))

  ;; 7. drb-actual accounting in ps1-vblank: actual readback bytes drive ps1-pass-frame even when guest rb=0
  (ps1-reset)
  (setq *ps1-actual-rb-bytes* 102400)
  (ps1-vblank)
  (pp-chk "vblank-drb-actual-seen" (= *test-last-rb* 102400))
  (pp-chk "vblank-drb-actual-picks-ppu" (= *test-last-dom* os.lv2.cellplan:+cell-dom-ppu+))
  (ps1-vblank)
  (pp-chk "vblank-drb-actual-resets-next" (= *test-last-rb* 0))

  ;; 8. RSX unavailable (--no-gpu or XSPE_GPU=sw): picks :ppu (0), GPU=0, logs unavailable
  (ps1-gpu-pass-set-gpu-avail 0)
  (let ((dom-s (ps1-gpu-pass-pick-static +unit-pass-host-mem+))
        (dom-m (ps1-gpu-pass-pick 87000 0 +unit-pass-host-mem+)))
    (declare (type u32 dom-s dom-m))
    (pp-chk "no-gpu-static-ppu" (= dom-s os.lv2.cellplan:+cell-dom-ppu+))
    (pp-chk "no-gpu-measured-ppu" (= dom-m os.lv2.cellplan:+cell-dom-ppu+))
    (pp-chk "no-gpu-gpu-p-zero" (= (ps1-gpu-pass-gpu-p) 0))
    (ps1-gpu-pass-say +unit-pass-host-mem+ #xFFFFFFFF))

  (host-write-string "ps1_passplan: ok")
  (host-newline)
  nil)

(define-entry main "main" ()
  (test-ps1-passplan))

(main)
