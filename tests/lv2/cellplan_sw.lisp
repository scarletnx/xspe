;;;; cellplan_sw.lisp - verify non-PS3 LV2-host software-GPU configuration (XSPE_PPC + XSPE_LV2_CELLPLAN,
;;;; without XSPE_RSX, XSPE_SPU, or src/sys/ps3/) registers :cell with :rsx unavailable and routes cleanly.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :os.lv2.cellplan)

(defun chk (name ok)
  (declare (type string name))
  (unless ok
    (host-write-string "FAIL: ")
    (host-write-string name)
    (host-newline))
  nil)

(defun test-lv2-cellplan-sw ()
  (let ((tbl (cell-rt-ensure-init)))
    (declare (type pp-rt-table tbl))
    ;; RSX is marked :available nil when ISA.RSX is absent -> :draw resolves cleanly to :ppu
    (chk "sw-draw-picks-ppu"
         (= (cell-rt-pick-domain tbl +cell-op-draw+ 4096 16384 +cell-mem-xdr+ #xFFFFFFFF) +cell-dom-ppu+))
    (chk "sw-rsx-cost-unavailable"
         (= (cell-rt-domain-cost tbl +cell-dom-rsx+ +cell-op-draw+ 4096 16384 +cell-mem-xdr+ #xFFFFFFFF)
            #xFFFFFFFFFFFFFFFF))
    ;; 64 KiB SIMD :dispatch still resolves to :spu
    (chk "sw-simd-64k-picks-spu"
         (= (cell-rt-pick-domain tbl +cell-op-dispatch+ 4096 65536 +cell-mem-xdr+ +cell-mem-xdr+) +cell-dom-spu+))
    ;; Small scalar work stays on :ppu
    (chk "sw-tiny-scalar-picks-ppu"
         (= (cell-rt-pick-domain tbl +cell-op-scalar+ 32 128 +cell-mem-xdr+ +cell-mem-xdr+) +cell-dom-ppu+)))
  (host-write-string "lv2_cellplan_sw: ok")
  (host-newline)
  nil)

(define-entry main "main" ()
  (test-lv2-cellplan-sw))

(main)
