;;;; cellplan.lisp - verify non-PS3 LV2-host configuration (XSPE_PPC + XSPE_RSX + XSPE_LV2_CELLPLAN,
;;;; without src/sys/ps3/ or XSPE_SPU) loads :cell and runs CELL-RT-PICK-DOMAIN / CELL-RT-SOLVE-DAG.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :os.lv2.cellplan)

(defvar *test-dag* (make-pp-rt-dag))
(declaim (type pp-rt-dag *test-dag*))

(defun chk (name ok)
  (declare (type string name))
  (unless ok
    (host-write-string "FAIL: ")
    (host-write-string name)
    (host-newline))
  nil)

(defun test-lv2-cellplan ()
  (let ((tbl (cell-rt-ensure-init)))
    (declare (type pp-rt-table tbl))
    ;; 1. Frame-sized :draw (4096 items, 16 KiB, XDR -> GPU scanout) picks :rsx over :ppu
    (let ((d-frame (cell-rt-pick-domain tbl +cell-op-draw+ 4096 16384 +cell-mem-xdr+ #xFFFFFFFF))
          (c-ppu (cell-rt-domain-cost tbl +cell-dom-ppu+ +cell-op-draw+ 4096 16384 +cell-mem-xdr+ #xFFFFFFFF))
          (c-rsx (cell-rt-domain-cost tbl +cell-dom-rsx+ +cell-op-draw+ 4096 16384 +cell-mem-xdr+ #xFFFFFFFF)))
      (declare (type u32 d-frame) (type u64 c-ppu c-rsx))
      (chk "frame-draw-picks-rsx" (= d-frame +cell-dom-rsx+))
      (chk "rsx-cheaper-than-ppu" (< c-rsx c-ppu)))

    ;; 2. Tiny :draw (64 items, 256 B) stays on :ppu (below RSX FIFO submit latency)
    (chk "tiny-draw-picks-ppu"
         (= (cell-rt-pick-domain tbl +cell-op-draw+ 64 256 +cell-mem-xdr+ #xFFFFFFFF) +cell-dom-ppu+))

    ;; 3. 64 KiB SIMD :dispatch picks :spu even without XSPE_SPU loaded
    (chk "simd-64k-picks-spu"
         (= (cell-rt-pick-domain tbl +cell-op-dispatch+ 4096 65536 +cell-mem-xdr+ +cell-mem-xdr+) +cell-dom-spu+))

    ;; 4. Disabling RSX availability falls back cleanly to :ppu software raster
    (cell-rt-set-rsx-avail 0)
    (chk "no-rsx-draw-picks-ppu"
         (= (cell-rt-pick-domain tbl +cell-op-draw+ 4096 16384 +cell-mem-xdr+ #xFFFFFFFF) +cell-dom-ppu+))
    (chk "no-rsx-cost-unavailable"
         (= (cell-rt-domain-cost tbl +cell-dom-rsx+ +cell-op-draw+ 4096 16384 +cell-mem-xdr+ #xFFFFFFFF)
            #xFFFFFFFFFFFFFFFF))
    (cell-rt-set-rsx-avail 1)

    ;; 5. Runtime DAG solve across :spu + :rsx on LV2 host
    (pp-rt-dag-reset *test-dag*)
    (pp-rt-dag-add-op *test-dag* +cell-op-dispatch+ 4096 65536 0 1 +cell-mem-xdr+ #xFFFFFFFF 1 0)
    (pp-rt-dag-add-op *test-dag* +cell-op-draw+ 65536 65536 1 2 #xFFFFFFFF +cell-mem-gddr3+ 0 0)
    (let ((cost (cell-rt-solve-dag *test-dag* tbl)))
      (declare (type u64 cost))
      (chk "dag-cost-nonzero" (> cost 0))
      (chk "dag-op0-spu" (= (aref (ppd-op-domain *test-dag*) 0) +cell-dom-spu+))
      (chk "dag-op1-rsx" (= (aref (ppd-op-domain *test-dag*) 1) +cell-dom-rsx+))))

  (host-write-string "lv2_cellplan: ok")
  (host-newline)
  nil)

(define-entry main "main" ()
  (test-lv2-cellplan))

(main)
